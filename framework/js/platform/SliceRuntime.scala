package marcel.platform

import cats.data.NonEmptyList
import marcel.core.*
import marcel.read.*
import marcel.sync.*

// The shell orders sync, page reads, and drain on the single JS thread.
private[marcel] object SliceRuntime:

  /** Page-read demands and unavailable histories recorded since the last drain. */
  final case class Drained(
      misses: List[CoveringKey],
      unavailable: Map[CoveringKey.History, UnavailableHistory]
  ):
    def isEmpty: Boolean = misses.isEmpty && unavailable.isEmpty

  private var session: ClientSync.SessionGeneration = ClientSync.SessionGeneration(0)
  private var covers: CoverState = CoverState.empty
  private var asked: Set[CoveringKey] = Set.empty
  private var histories: Map[CoveringKey.History, ClientSync.PositionedHistory] = Map.empty
  private var misses: Set[CoveringKey] = Set.empty
  private var unavailable: Map[CoveringKey.History, UnavailableHistory] = Map.empty
  private var reported: Set[CoveringKey.History] = Set.empty
  private var onUndrained: Option[() => Unit] = None

  def reset(nextSession: ClientSync.SessionGeneration): Unit =
    session = nextSession
    covers = CoverState.empty
    asked = Set.empty
    histories = Map.empty
    misses = Set.empty
    unavailable = Map.empty
    reported = Set.empty

  /** Call before page reads; replaces the session's mirrored state. */
  def sync(state: ClientSync.State[?], visible: CoverState): Unit =
    if state.session != session then reset(state.session)
    def isUnchanged(key: CoveringKey.History) =
      state.histories.get(key).map(_.outcome) == histories.get(key).map(_.outcome)
    covers = visible
    asked = state.asked
    reported = reported.filter(isUnchanged)
    unavailable = unavailable.filter((key, _) => isUnchanged(key))
    histories = state.histories

  def covered(key: CoveringKey.Slice): Boolean = covers.covers(key)

  // Prototype: whether a page read found its rows still on the way.
  private var hasPendingReads = false

  def isPendingAfter(pageView: => Unit): Boolean =
    hasPendingReads = false
    pageView
    hasPendingReads

  def recordMiss(key: CoveringKey): Unit =
    hasPendingReads = true
    if !asked(key) && !misses(key) then recordForDrain(misses += key)

  /** Makes `listener` the only listener; it is called when a miss or an unavailable history arrives
    * with nothing undrained, and now if something is undrained.
    */
  def listen(listener: () => Unit): Unit =
    onUndrained = Some(listener)
    if !undrained.isEmpty then listener()

  def unlisten(listener: () => Unit): Unit =
    if onUndrained.exists(_ eq listener) then onUndrained = None

  /** An unreadable history answers `Absent`; the next drain reports it once while it is held. */
  def history[E](entityDef: EntityDef[E], ref: RefTo[E]): SliceOne[NonEmptyList[HistoryEntry[E]]] =
    val key: CoveringKey.History = CoveringKey.History(entityDef.name, ref.toRef)
    histories.get(key) match
      case Some(positioned) =>
        positioned.outcome.read(entityDef) match
          case Right(history) => history
          case Left(failure) =>
            if !reported(key) && !unavailable.contains(key) then
              recordForDrain(unavailable += key -> failure)
            SliceOne.Absent
      case None =>
        recordMiss(key)
        SliceOne.Pending

  def drain(currentSession: ClientSync.SessionGeneration): Drained =
    if currentSession != session then Drained(Nil, Map.empty)
    else
      val out = undrained
      reported ++= unavailable.keySet
      misses = Set.empty
      unavailable = Map.empty
      out

  private def undrained: Drained = Drained(misses.toList, unavailable)

  private def recordForDrain(record: => Unit): Unit =
    val wasEmpty = undrained.isEmpty
    record
    if wasEmpty then onUndrained.foreach(_())
