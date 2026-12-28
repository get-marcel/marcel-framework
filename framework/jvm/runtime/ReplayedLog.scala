package marcel.runtime

import marcel.core.*
import marcel.evolution.MigrationRegistry
import marcel.read.CommittedState
import marcel.runtime.store.EventStore
import marcel.write.Projection

import cats.effect.IO

private[marcel] final case class ReplayedLog(state: CommittedState, eventCount: Long):
  private def after(
      event: Event,
      defs: Map[EntityName, EntityDef[?]],
      migrations: MigrationRegistry
  ): ReplayedLog =
    val rows = Projection.applyEvent(state.rows, event, defs, migrations)
    ReplayedLog(state.advance(rows, List(event)), eventCount + 1)

private[marcel] object ReplayedLog:
  private val empty = ReplayedLog(CommittedState.start(None), 0L)

  def of(
      store: EventStore,
      defs: Map[EntityName, EntityDef[?]],
      migrations: MigrationRegistry
  ): IO[ReplayedLog] =
    store.foldAll(empty)(_.after(_, defs, migrations))

  /** The state at `cursor`, though the log may go on. */
  def upTo(
      cursor: EventId,
      store: EventStore,
      defs: Map[EntityName, EntityDef[?]],
      migrations: MigrationRegistry
  ): IO[ReplayedLog] =
    store.foldAll(empty)((replayed, event) =>
      if replayed.state.cursor == cursor then replayed
      else replayed.after(event, defs, migrations)
    )
