package marcel.runtime.store

import marcel.core.*
import marcel.evolution.MigrationRegistry
import marcel.handlers.PastRows
import marcel.policy.RowKey
import marcel.read.{EntityChange, HistoryReadException}
import marcel.transport.SeenPosition
import marcel.write.Projection

import cats.effect.IO
import cats.effect.std.Dispatcher

/** Past rows read from the store's log. A committed past never changes, so reading it does not make
  * a command run again. Blocks the calling thread.
  */
private[marcel] final class LoggedPastRows(
    store: EventStore,
    migrations: MigrationRegistry,
    dispatcher: Dispatcher[IO]
) extends PastRows:
  private val log = EventStoreLog(store, migrations, dispatcher)

  def rowAt(entityDef: EntityDef[?], ref: Ref, position: SeenPosition): Option[EntityInstance] =
    seqOf(position).flatMap { seq =>
      val rows: RawDb =
        Map(entityDef.name -> committedAt(entityDef, ref, position.at).map(ref -> _).toMap)
      val defs: Map[EntityName, EntityDef[?]] = Map(entityDef.name -> entityDef)
      position.own
        .flatMap(id => dispatcher.unsafeRunSync(store.readCommand(id)).getOrElse(Nil))
        .filter(Projection.changedRows(_).contains(RowKey(entityDef.name, ref)))
        .flatMap(event => seqOf(event.envelope.id).map(_ -> event))
        .filter((eventSeq, _) => eventSeq > seq)
        .sortBy(_._1)
        .foldLeft(rows) { case (state, (_, event)) =>
          Projection.applyEvent(state, event, defs, migrations)
        }
        .get(entityDef.name)
        .flatMap(_.get(ref))
    }

  def deletedSince(entity: EntityName, position: SeenPosition): List[Ref] =
    seqOf(position).fold(Nil)(seq => dispatcher.unsafeRunSync(store.deletedAfter(entity, seq)))

  // None for a position of another log, such as one a recreated app lost.
  private def seqOf(position: SeenPosition): Option[Long] = seqOf(position.at)

  private def seqOf(id: EventId): Option[Long] = dispatcher.unsafeRunSync(store.positionOf(id))

  private def committedAt[E](
      entityDef: EntityDef[E],
      ref: Ref,
      at: EventId
  ): Option[EntityInstance] =
    log
      .history(entityDef, RefTo[E](ref.value), at)
      .fold(failure => throw HistoryReadException(failure), identity)
      .lastOption
      .flatMap(_.change match
        case EntityChange.Created(after) => Some(after)
        case EntityChange.Updated(_, after) => Some(after)
        case EntityChange.Deleted(_) => None)
      .map(encodeAsMap(_)(using entityDef.encoder))
