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
  * the row was created or removed meanwhile, or the field is empty now and the argument cannot be.
  *
  * {{{
  * conflict.current(_.limit).fold(Reject(Copy.limitRemoved))(limit =>
  *   Reject(Message(Copy.limitNow, "limit" -> limit))
  * )
  * }}}
  */
final class Conflict[A] private[marcel] (private[marcel] val facts: ConflictFacts):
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
  enum Kind derives EnumCodec:
    /** The row held other values when the person saw it. */
    case Changed

    /** The row did not exist when the person opened the form. */
    case Created

    /** The row the person saw was deleted, and saving would create another. */
    case Removed

  private[marcel] inline def decoderOf[B]: Decoder[B] =
    import EpochMillis.given
    summonInline[Decoder[B]]

/** A [[Conflict]] as it travels. `untouched` holds the newer value of each argument the person left
  * as they saw it, and `at` is the log position `current` was read at.
  */
private[marcel] final case class ConflictFacts(
    kind: Conflict.Kind,
    changes: List[ConflictFacts.Change],
    untouched: List[ConflictFacts.Untouched],
    at: EventId
) derives MarcelCodec:
  def refusal(message: Message): List[OperationError] =
    def errorAt(field: Option[String]) =
      OperationError.Conflict(
        field,
        FrameworkErrors.EditConflict,
        message,
        facts = Some(this)
      )
    if changes.isEmpty then List(errorAt(None))
    else changes.map(change => errorAt(Some(change.field)))

private[marcel] object ConflictFacts:
  /** `seen` is `None` when the person saw no such row, or what they saw is unknown. */
  final case class Change(field: String, seen: Option[Json], current: Json)

  object Change:
    given MarcelCodec[Change] = MarcelCodec.derived

  final case class Untouched(field: String, current: Json) derives MarcelCodec
