package marcel.runtime.store

import marcel.core.*
import marcel.entity.Uniqueness
import marcel.evolution.MigrationRegistry
import marcel.handlers.PastRows
import marcel.policy.RowKey
import marcel.transport.SeenForm
import marcel.write.Projection

import cats.data.NonEmptyList
import cats.effect.IO
import cats.effect.std.Dispatcher

import scala.collection.concurrent.TrieMap

/** One command's view of the log, for all its runs. Blocks its thread. */
private[marcel] final class LoggedPastRows(
    seen: SeenForm,
    store: EventStore,
    migrations: MigrationRegistry,
    dispatcher: Dispatcher[IO]
) extends PastRows:
  // Mutable: reading the log is slow, and what was found there never changes.
  private val rowsByPosition = TrieMap.empty[(RowKey, Long), Option[EntityInstance]]
  private val ownTransactions = TrieMap.empty[ClientReqId, TxnId]

  def rowAt(
      entityDef: EntityDef[?],
      ref: Ref,
      position: EventId,
      current: EntityInstance
  ): Option[EntityInstance] =
    val row = RowKey(entityDef.name, ref)
    seqOf(position).flatMap { seq =>
      if writes(row, seq, Long.MaxValue).isEmpty then Some(current)
      else stateAt(entityDef, row, seq).flatten
    }

  def shownSince(
      entityDef: EntityDef[?],
      ref: Ref,
      position: EventId,
      current: Option[EntityInstance]
  ): Option[NonEmptyList[Option[EntityInstance]]] =
    val row = RowKey(entityDef.name, ref)
    seqOf(position).flatMap { seq =>
      writes(row, seq, Long.MaxValue) match
        case Nil => Some(NonEmptyList.one(current))
        case later =>
          val own = ownTransactionsNow()
          stateAt(entityDef, row, seq).flatMap { start =>
            AppCodeFailure.caught {
              val states = later
                .filter(event => own(event.envelope.txn))
                .scanLeft[RawDb](Map(entityDef.name -> start.map(ref -> _).toMap))(
                  Projection.applyEvent(_, _, Map(entityDef.name -> entityDef), migrations)
                )
              NonEmptyList(start, states.tail.map(rowIn(_, row)))
            }.toOption
          }
    }

  private def writes(row: RowKey, afterSeq: Long, lastSeq: Long): List[Event] =
    dispatcher.unsafeRunSync(store.rowWrites(row, afterSeq, lastSeq))

  private def rowIn(rows: RawDb, row: RowKey): Option[EntityInstance] =
    rows.get(row.entity).flatMap(_.get(row.ref))

  // None when folding, which runs the app's migrations, fails.
  private def stateAt(
      entityDef: EntityDef[?],
      row: RowKey,
      seq: Long
  ): Option[Option[EntityInstance]] =
    rowsByPosition.get((row, seq)).orElse {
      val earlier = writes(row, 0L, seq)
      val state = AppCodeFailure
        .caught(Projection.projectAll(earlier, Map(entityDef.name -> entityDef), migrations))
        .toOption
        .map(rowIn(_, row))
      state.foreach(rowsByPosition.update((row, seq), _))
      state
    }

  def deletedLike(
      entityDef: EntityDef[?],
      row: EntityInstance,
      position: EventId
  ): List[Ref] =
    seqOf(position).toList.flatMap { seq =>
      val current = migrations.currentVersionOf(entityDef.name)
      val own = ownTransactionsNow()
      dispatcher
        .unsafeRunSync(
          store.writesToDeleted(entityDef.name, seq, LoggedPastRows.MaxDeletions)
        )
        .groupBy((_, event) => event.refOf)
        .collect {
          case (ref, writes)
              if writes.exists((at, event) => at <= seq || own(event.envelope.txn)) &&
                mayHoldKey(entityDef, row, writes.map(_._2), current) =>
            ref
        }
        .toList
    }

  // An earlier command of the tab can still arrive between two runs.
  private def ownTransactionsNow(): Set[TxnId] =
    val missing = seen.recentOwnCommands.filterNot(ownTransactions.contains)
    if missing.nonEmpty then
      ownTransactions ++= dispatcher.unsafeRunSync(store.transactionsOf(missing))
    ownTransactions.values.toSet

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

private[marcel] object LoggedPastRows:
  /** A later deletion is not noticed, which bounds what one save reads. */
  val MaxDeletions = 1000
