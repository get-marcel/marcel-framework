package marcel.platform

import cats.data.NonEmptyList
import marcel.core.*
import marcel.read.*
import marcel.runtime.ClientSlices

// shared/ reads through this name; ClientSlices owns the state.
private[marcel] object SliceRuntime:
  def covered(key: CoveringKey.Slice): Boolean = ClientSlices.covered(key)
  def recordMiss(key: CoveringKey): Unit = ClientSlices.recordMiss(key)

  def history[E](entityDef: EntityDef[E], ref: RefTo[E]): SliceOne[NonEmptyList[HistoryEntry[E]]] =
    ClientSlices.history(entityDef, ref)
