package marcel.sync

import java.time.Instant

import cats.data.NonEmptyList
import cats.syntax.all.*
import io.circe.{Decoder, Encoder}
import marcel.codec.*
import marcel.core.*
import marcel.read.*
import marcel.codec.EpochMillis.given

private[marcel] final case class HistoryEntryRow(
    event: EventId,
    txn: TxnId,
    at: Instant,
    origin: ChangeOrigin,
    change: EntityChange[EntityInstance],
    transitions: List[String]
):

  def decode[E](entityDef: EntityDef[E]): Either[EntityHistoryError, HistoryEntry[E]] =
    def version(row: EntityInstance): Either[EntityHistoryError, E] =
      decodeInstance(row)(using entityDef.decoder).leftMap(
        EntityHistoryError.UndecodableVersion(event, _)
      )
    val decoded = change match
      case EntityChange.Created(after) => version(after).map(EntityChange.Created(_))
      case EntityChange.Updated(before, after) =>
        (version(before), version(after)).mapN(EntityChange.Updated(_, _))
      case EntityChange.Deleted(before) => version(before).map(EntityChange.Deleted(_))
    decoded.map(
      HistoryEntry(
        event,
        txn,
        at,
        origin,
        _,
        transitions.map(RecordedTransition.named(entityDef, _))
      )
    )

private[marcel] object HistoryEntryRow:

  def of[E](entityDef: EntityDef[E], entry: HistoryEntry[E]): HistoryEntryRow =
    def row(version: E): EntityInstance = encodeAsMap(version)(using entityDef.encoder)
    val change = entry.change match
      case EntityChange.Created(after) => EntityChange.Created(row(after))
      case EntityChange.Updated(before, after) => EntityChange.Updated(row(before), row(after))
      case EntityChange.Deleted(before) => EntityChange.Deleted(row(before))
    val transitions = entry.transitions.map {
      case RecordedTransition.Declared(transition) => transition.name
      case RecordedTransition.Undeclared(name) => name
    }
    HistoryEntryRow(entry.event, entry.txn, entry.at, entry.origin, change, transitions)

  private given Encoder.AsObject[ChangeOrigin] = Encoder.AsObject.derived
  private given Decoder[ChangeOrigin] = Decoder.derived
  private given Encoder.AsObject[EntityChange[EntityInstance]] = Encoder.AsObject.derived
  private given Decoder[EntityChange[EntityInstance]] = Decoder.derived
  given Encoder.AsObject[HistoryEntryRow] = Encoder.AsObject.derived
  given Decoder[HistoryEntryRow] = Decoder.derived

/** One record's history as the server answers one reader: `Entries` is empty when the reader sees
  * none; `Failed` when the server could not answer it and recorded an incident.
  */
private[marcel] enum HistoryOutcome derives MarcelCodec:
  case Entries(rows: List[HistoryEntryRow])
  case Failed

  /** Never returns Pending. */
  def read[E](
      entityDef: EntityDef[E]
  ): Either[UnavailableHistory, SliceOne[NonEmptyList[HistoryEntry[E]]]] = this match
    case Entries(rows) =>
      rows
        .traverse(_.decode(entityDef))
        .bimap(
          UnavailableHistory.Undecodable(_),
          entries => NonEmptyList.fromList(entries).fold(SliceOne.Absent)(SliceOne.Found(_))
        )
    case Failed => Left(UnavailableHistory.ServerFailed)

private[marcel] enum UnavailableHistory:
  case ServerFailed
  case Undecodable(error: EntityHistoryError)

  override def toString: String = this match
    case ServerFailed => "the server could not answer it and recorded an incident"
    case Undecodable(error) => s"an entry does not decode: $error"

private[marcel] final case class RecordHistory(
    entity: EntityName,
    ref: Ref,
    outcome: HistoryOutcome
) derives MarcelCodec:
  def key: CoveringKey.History = CoveringKey.History(entity, ref)
