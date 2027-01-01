package marcel.entity

import marcel.codec.{EnumCodec, EpochMillis, MarcelCodec}
import marcel.core.{EventId, FrameworkErrors, OperationError}
import marcel.forms.FormPath
import marcel.i18n.Message

import io.circe.{Decoder, Json}

import scala.annotation.publicInBinary
import scala.compiletime.summonInline

/** What a person's save met: fields of the command `A` that someone else changed, to another value
  * than the person sent, since the person saw them. Select a field as in a form: `_.limit`, or
  * `FormPath.within[A](_.task)(_.title)` for a field of a [[Patch]] argument.
  *
  * `seen` and `current` answer `None` when there is no such value: the field is not in conflict,
  * the row was created or removed meanwhile, the person may not read what the row held, or the
  * field is empty now and the argument cannot be.
  *
  * {{{
  * conflict.current(_.limit).fold(Reject(Copy.limitRemoved))(limit =>
  *   Reject(Message(Copy.limitNow, "limit" -> limit))
  * )
  * }}}
  */
final class Conflict[A] private[marcel] (readFacts: => ConflictFacts):
  private[marcel] lazy val facts: ConflictFacts = readFacts

  def kind: Conflict.Kind = facts.kind

  def changed[B](field: FormPath[A, B]): Boolean = changeOf(field.name).isDefined

  inline def changed[B](inline field: A => B): Boolean = changed(FormPath.select(field))

  /** The value the person saw. */
  inline def seen[B](field: FormPath[A, B]): Option[B] = seenAs(field, Conflict.decoderOf[B])

  inline def seen[B](inline field: A => B): Option[B] = seen(FormPath.select(field))

  /** The value stored now. */
  inline def current[B](field: FormPath[A, B]): Option[B] =
    currentAs(field, Conflict.decoderOf[B])

  inline def current[B](inline field: A => B): Option[B] = current(FormPath.select(field))

  @publicInBinary private[marcel] def seenAs[B](
      field: FormPath[A, B],
      decoder: Decoder[B]
  ): Option[B] =
    changeOf(field.name).flatMap(_.seen).flatMap(decoder.decodeJson(_).toOption)

  @publicInBinary private[marcel] def currentAs[B](
      field: FormPath[A, B],
      decoder: Decoder[B]
  ): Option[B] =
    changeOf(field.name).flatMap(change => decoder.decodeJson(change.current).toOption)

  private def changeOf(field: String): Option[ConflictFacts.Change] =
    facts.changes.find(_.field == field)

  override def equals(other: Any): Boolean = other match
    case that: Conflict[?] => that.facts == facts
    case _ => false

  override def hashCode: Int = facts.hashCode

  override def toString: String = s"Conflict($facts)"

object Conflict:
  /** What happened to the rows of one save, taken together. */
  enum Kind derives EnumCodec:
    /** A row the person saw holds other values now. */
    case Changed

    /** Every change is in a row the person did not see, such as one created meanwhile. */
    case Created

    /** No field changed, but a row the person saw was deleted, and saving would create another. */
    case Removed

  private[marcel] inline def decoderOf[B]: Decoder[B] =
    import EpochMillis.given
    summonInline[Decoder[B]]

/** A [[Conflict]] as it travels, read at the log position `at`. */
private[marcel] final case class ConflictFacts(
    kind: Conflict.Kind,
    changes: List[ConflictFacts.Change],
    // The newer value of each argument the person left as they saw it.
    untouched: List[ConflictFacts.Untouched],
    // The plain arguments checked against a row, in conflict or not.
    compared: List[String],
    at: EventId
) derives MarcelCodec:
  /** One error per changed field; the first alone carries these facts. */
  def refusal(message: Message): List[OperationError] =
    def errorAt(field: Option[String], facts: Option[ConflictFacts]) =
      OperationError.Conflict(field, FrameworkErrors.EditConflict, message, facts = facts)
    errorAt(changes.headOption.map(_.field), Some(this)) ::
      changes.drop(1).map(change => errorAt(Some(change.field), None))

private[marcel] object ConflictFacts:
  /** `seen` is `None` when the person saw no such row. */
  final case class Change(field: String, seen: Option[Json], current: Json)

  object Change:
    given MarcelCodec[Change] = MarcelCodec.derived

  final case class Untouched(field: String, current: Json) derives MarcelCodec
