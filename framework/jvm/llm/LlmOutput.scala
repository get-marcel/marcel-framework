package marcel.llm

import cats.data.NonEmptyList
import io.circe.Decoder
import io.circe.generic.semiauto
import sttp.tapir.{Schema, Validator}

import scala.annotation.{implicitNotFound, publicInBinary}
import scala.compiletime.{summonAll, summonInline}
import scala.deriving.Mirror
import scala.util.NotGiven

/** The type of a structured answer from `LlmClient.generate`.
  *
  * Derive it for a case class: `case class Summary(title: String, tags: List[String]) derives
  * LlmOutput`. Fields may be strings, numbers, booleans, `Option`s, `List`s, case classes,
  * parameterless enums (sent as their case names) and types closed by `LlmChoices`; any other field
  * type fails compilation. Every `List` field is required. A field that names something the app
  * stores, such as a topic or a product, is an enum or a type closed by `LlmChoices`, never a
  * `String`.
  */
final class LlmOutput[T] @publicInBinary private[llm] (
    private[llm] val schema: Schema[T],
    private[llm] val decoder: Decoder[T]
)

object LlmOutput:

  /** Derives the output for the case class `T`, nested case classes included. Call it where the
    * givens of each `LlmChoices` that closes a field of `T` are imported.
    */
  inline def derived[T](using Mirror.ProductOf[T]): LlmOutput[T] =
    val _ = summonInline[LlmField[T]]
    import sttp.tapir.generic.auto.*
    import io.circe.generic.auto.*
    import LlmOutputGivens.given
    LlmOutput(Schema.derived[T], semiauto.deriveDecoder[T])

/** Evidence that every provider can constrain an answer field of type `F` and that the client reads
  * it back as written.
  */
@implicitNotFound(
  "LlmOutput cannot derive ${F}: each answer field must be a String, Int, Long, Double, Float, " +
    "BigDecimal, Boolean, Option, List, case class, parameterless enum or LlmChoices type"
)
sealed trait LlmField[F]

object LlmField:

  private object Evidence extends LlmField[Any]

  private[llm] def evidence[F]: LlmField[F] = Evidence.asInstanceOf[LlmField[F]]

  given LlmField[String] = evidence
  given LlmField[Int] = evidence
  given LlmField[Long] = evidence
  given LlmField[Double] = evidence
  given LlmField[Float] = evidence
  given LlmField[BigDecimal] = evidence
  given LlmField[Boolean] = evidence
  given option[A](using LlmField[A]): LlmField[Option[A]] = evidence
  given list[A](using LlmField[A]): LlmField[List[A]] = evidence

  inline given parameterlessEnum[E <: scala.reflect.Enum](using
      mirror: Mirror.SumOf[E]
  ): LlmField[E] =
    val _ = summonAll[Tuple.Map[mirror.MirroredElemTypes, ValueOf]]
    evidence

  given caseClass[P](using
      mirror: Mirror.ProductOf[P],
      fields: Fields[mirror.MirroredElemTypes]
  ): LlmField[P] = evidence

  sealed trait Fields[T <: Tuple]

  object Fields:
    given none: Fields[EmptyTuple] = new Fields[EmptyTuple] {}
    given field[H, T <: Tuple](using LlmField[H], Fields[T]): Fields[H *: T] =
      new Fields[H *: T] {}

/** Closes every answer field of type `A`, such as a stored topic or product, over the values this
  * call may answer, never a whole growing table: providers cap the set's size. The model may answer
  * only one of `allowed`, written as its `label`, and the decoder turns the label back into that
  * value. `A` must be a type of the app's own, such as an entity or an opaque type, because every
  * `A` field of the answer is closed over the set; a `String` or another type with a schema of its
  * own fails compilation. Values that share a label are told apart by a numbered suffix, such as
  * `Fractions (2)`.
  *
  * {{{
  * val topics = LlmChoices(session.topics)(_.name)
  * import topics.given
  * given LlmOutput[Exercises] = LlmOutput.derived
  * }}}
  */
final class LlmChoices[A](allowed: NonEmptyList[A])(label: A => String)(using
    LlmChoices.OwnType[A]
):

  private val labelled: List[(A, String)] =
    val values = allowed.toList.distinct
    val labels = values.map(label)
    values
      .zip(labels)
      .foldLeft((Vector.empty[(A, String)], labels.toSet)) { case ((named, taken), (value, base)) =>
        val name =
          if named.exists(_._2 == base) then
            Iterator.from(2).map(number => s"$base ($number)").filterNot(taken).next()
          else base
        (named :+ (value -> name), taken + name)
      }
      ._1
      .toList

  private val labelOf: Map[A, String] = labelled.toMap

  given schema: Schema[A] =
    Schema.string[A].validate(Validator.enumeration(labelled.map(_._1), labelOf.get))

  given decoder: Decoder[A] = Decoder.decodeString.emap(answer =>
    labelled
      .collectFirst { case (value, name) if name == answer => value }
      .toRight(s"'$answer' is not one of ${labelled.map(_._2).mkString(", ")}")
  )

  given field: LlmField[A] = LlmField.evidence

object LlmChoices:

  /** Evidence that `A` has no JSON schema besides the one an `LlmChoices` gives it. */
  @implicitNotFound(
    "LlmChoices needs a type of the app's own, such as an entity or an opaque type: ${A} has a " +
      "schema already, so the choices would close every ${A} field of the answer"
  )
  sealed trait OwnType[A]

  object OwnType:
    given unshared[A](using NotGiven[Schema[A]]): OwnType[A] = new OwnType[A] {}

/** Every `List` field is required, and a parameterless enum is answered as one of its case names.
  */
object LlmOutputGivens:

  given requiredList[A](using Schema[A]): Schema[List[A]] =
    Schema.schemaForIterable[A, List].copy(isOptional = false)

  inline given enumSchema[E <: scala.reflect.Enum](using mirror: Mirror.SumOf[E]): Schema[E] =
    val cases = enumCases[E]
    Schema.string[E].validate(Validator.enumeration(cases, value => Some(value.toString)))

  inline given enumDecoder[E <: scala.reflect.Enum](using mirror: Mirror.SumOf[E]): Decoder[E] =
    val cases = enumCases[E]
    Decoder.decodeString.emap(answer =>
      cases
        .find(_.toString == answer)
        .toRight(s"'$answer' is not one of ${cases.mkString(", ")}")
    )

  private inline def enumCases[E](using mirror: Mirror.SumOf[E]): List[E] =
    summonAll[Tuple.Map[mirror.MirroredElemTypes, ValueOf]].toList
      .map(_.asInstanceOf[ValueOf[E]].value)
