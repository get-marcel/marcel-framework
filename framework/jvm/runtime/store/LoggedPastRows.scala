package marcel.runtime.store

import marcel.core.*
import marcel.entity.Uniqueness
import marcel.evolution.MigrationRegistry
import marcel.handlers.PastRows
import marcel.policy.RowKey
import marcel.read.{EntityChange, HistoryReadException}
import marcel.transport.SeenForm
import marcel.write.Projection

import cats.data.NonEmptyList
import cats.effect.IO
import cats.effect.std.Dispatcher

/** Blocks the calling thread. */
private[marcel] final class LoggedPastRows(
    seen: SeenForm,
    store: EventStore,
    migrations: MigrationRegistry,
    dispatcher: Dispatcher[IO]
) extends PastRows:
  private val log = EventStoreLog(store, migrations, dispatcher)

  private lazy val ownChanges: List[Event] =
    seen.recentOwnCommands
      .flatMap(id => dispatcher.unsafeRunSync(store.readCommand(id)).getOrElse(Nil))
      .filter(Projection.changedRows(_).nonEmpty)

  def shownSince(
      entityDef: EntityDef[?],
      ref: Ref,
      position: EventId
  ): Option[NonEmptyList[Option[EntityInstance]]] =
    seqOf(position).map { seq =>
      val key = RowKey(entityDef.name, ref)
      val defs: Map[EntityName, EntityDef[?]] = Map(entityDef.name -> entityDef)
      val row = committedAt(entityDef, ref, position)
      val states = ownChanges
        .filter(Projection.changedRows(_).contains(key))
        .flatMap(event => seqOf(event.envelope.id).map(_ -> event))
        .filter((eventSeq, _) => eventSeq > seq)
        .sortBy(_._1)
        .map(_._2)
        .scanLeft[RawDb](Map(entityDef.name -> row.map(ref -> _).toMap))(
          Projection.applyEvent(_, _, defs, migrations)
        )
      NonEmptyList(row, states.drop(1).map(_.get(entityDef.name).flatMap(_.get(ref))))
    }

  def deletedLike(
      entityDef: EntityDef[?],
      row: EntityInstance,
      position: EventId
  ): List[Ref] =
    seqOf(position).toList.flatMap { seq =>
      val current = migrations.currentVersionOf(entityDef.name)
      dispatcher
        .unsafeRunSync(
          store.writesToDeleted(entityDef.name, seq, LoggedPastRows.MaxDeletions)
        )
        .groupBy((_, event) => event.refOf)
        .collect {
          case (ref, writes)
              if writes
                .exists(_._1 <= seq) && mayHoldKey(entityDef, row, writes.map(_._2), current) =>
            ref
        }
        .toList
    }

  // An event of an older version may have held the key under another name.
  private def mayHoldKey(
      entityDef: EntityDef[?],
      row: EntityInstance,
      writes: List[Event],
      current: Version
  ): Boolean =
    val written = writes.collect {
      case Event.EntityCreated(_, _, _, data, version) => data -> version
      case Event.FieldUpdated(_, _, _, data, version, _) => data -> version
    }
    written.exists((_, version) => version != current) ||
    entityDef.uniqueness.exists(Uniqueness.mayHaveHeldKey(_, written.map(_._1), row))

  // None for a position of another log, such as one a recreated app lost.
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

private[marcel] object LoggedPastRows:
  /** An older deletion is not noticed, which bounds what one save reads. */
  val MaxDeletions = 1000
