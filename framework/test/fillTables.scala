package marcel.test

import marcel.core.EventId
import marcel.policy.RowKey
import marcel.read.CommittedState
import marcel.runtime.db.EntityTableRepo

import cats.effect.IO

/** Makes the tables hold `state`, whatever they held. */
def fillTables(repo: EntityTableRepo, state: CommittedState): IO[Unit] =
  val rows = state.rows.toList.flatMap((entity, rows) => rows.keys.map(RowKey(entity, _)))
  repo.clear *> repo.save(EventId.logStart, state, rows.toSet) *> repo.addIndexes
