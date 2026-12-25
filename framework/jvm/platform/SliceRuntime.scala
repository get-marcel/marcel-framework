package marcel.platform

import cats.data.NonEmptyList
import marcel.core.*
import marcel.read.*

// The JVM holds the full projection, so every slice is covered.
private[marcel] object SliceRuntime:
  def covered(@scala.annotation.unused key: CoveringKey.Slice): Boolean = true
  def recordMiss(@scala.annotation.unused key: CoveringKey): Unit = ()

  def history[E](
      @scala.annotation.unused entityDef: EntityDef[E],
      @scala.annotation.unused ref: RefTo[E]
  ): SliceOne[NonEmptyList[HistoryEntry[E]]] =
    throw HistoryReadException(HistoryReadFailure.NoLog)
