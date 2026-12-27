package marcel.test

import marcel.core.RawDb

import scala.collection.immutable.HashMap

/** A copy of `db` that can be read after its runtime closes. */
def rowsInMemory(db: RawDb): RawDb = db.map((entity, rows) => entity -> HashMap.from(rows))
