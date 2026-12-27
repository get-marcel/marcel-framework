package marcel.runtime

import marcel.core.*
import marcel.evolution.MigrationRegistry
import marcel.read.CommittedState
import marcel.runtime.store.EventStore
import marcel.write.Projection

import cats.effect.IO

private[marcel] final case class ReplayedLog(state: CommittedState, eventCount: Long)

private[marcel] object ReplayedLog:
  def of(
      store: EventStore,
      defs: Map[EntityName, EntityDef[?]],
      migrations: MigrationRegistry
  ): IO[ReplayedLog] =
    store.foldAll(ReplayedLog(CommittedState.start(None), 0L)) { (replayed, event) =>
      val rows = Projection.applyEvent(replayed.state.rows, event, defs, migrations)
      ReplayedLog(replayed.state.advance(rows, List(event)), replayed.eventCount + 1)
    }
