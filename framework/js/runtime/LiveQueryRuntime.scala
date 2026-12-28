package marcel.runtime

import cats.syntax.all.*
import io.circe.{Decoder, DecodingFailure, Json}
import marcel.platform.PageLocal
import marcel.read.*
import marcel.sync.*

import scala.annotation.tailrec

/** Why a page read of a live query shows no current result. */
private[marcel] enum LiveQueryUnavailability:
  case Denied
  case Failed
  case Undecodable(failure: DecodingFailure)

private[marcel] object LiveQueryRuntime:

  /** What the latest completed page-view pass read. `unavailableKeys` names each read key that
    * shows no current result, once while the key stays watched.
    */
  final case class Report(
      session: ClientSync.SessionGeneration,
      readKeys: Set[LiveQueryKey],
      unavailableKeys: Map[LiveQueryKey, LiveQueryUnavailability]
  )

  private final case class PassReads(
      keys: Set[LiveQueryKey] = Set.empty,
      unavailableKeys: Map[LiveQueryKey, LiveQueryUnavailability] = Map.empty
  ):
    def record(key: LiveQueryKey, unavailability: Option[LiveQueryUnavailability]): PassReads =
      PassReads(keys + key, unavailableKeys ++ unavailability.map(key -> _))

  private final case class State(
      session: ClientSync.SessionGeneration,
      modelWatchedKeys: Set[LiveQueryKey] = Set.empty,
      liveValues: Map[LiveQueryKey, ClientSync.LiveValue] = Map.empty,
      openPass: Option[PassReads] = None,
      lastPassKeys: Set[LiveQueryKey] = Set.empty,
      omittedWhileWatched: Set[LiveQueryKey] = Set.empty,
      reportedReadKeys: Set[LiveQueryKey] = Set.empty,
      unreportedUnavailableKeys: Map[LiveQueryKey, LiveQueryUnavailability] = Map.empty,
      reportedUnavailableKeys: Set[LiveQueryKey] = Set.empty
  )

  // A view cannot change the model, so its reads wait here for update.
  private val pageState: PageLocal[State] = PageLocal(State(ClientSync.SessionGeneration(0)))
  private def state: State = pageState.value
  private var listener: Option[Report => Unit] = None

  def reset(session: ClientSync.SessionGeneration): Unit =
    pageState.value = State(session)

  def sync(
      session: ClientSync.SessionGeneration,
      watchedKeys: Set[LiveQueryKey],
      liveValues: Map[LiveQueryKey, ClientSync.LiveValue]
  ): Unit =
    if session != state.session then reset(session)
    pageState.value = state.copy(
      modelWatchedKeys = watchedKeys,
      liveValues = liveValues,
      omittedWhileWatched = state.omittedWhileWatched & watchedKeys,
      reportedUnavailableKeys = state.reportedUnavailableKeys & watchedKeys
    )

  def pass[T](pageView: => T): T =
    if state.openPass.isDefined then pageView
    else
      pageState.value = state.copy(openPass = Some(PassReads()))
      try
        val rendered = pageView
        val reads = state.openPass.getOrElse(PassReads())
        pageState.value = state.copy(
          openPass = None,
          lastPassKeys = reads.keys,
          omittedWhileWatched = state.omittedWhileWatched ++ (state.modelWatchedKeys -- reads.keys),
          unreportedUnavailableKeys = reads.unavailableKeys -- state.reportedUnavailableKeys
        )
        report()
        rendered
      finally pageState.value = state.copy(openPass = None)

  /** `view` with the results that `resultOf` gives the queries it reads, or `None` at the first
    * query without one. The page's own passes and results stay as they were. Throws when the view
    * cannot decode a result, or still reads new queries after three rounds of results.
    */
  def answered[T](resultOf: LiveQueryKey => Option[Json])(view: => T): Option[T] =
    @tailrec
    def drawnWith(results: Map[LiveQueryKey, Json], roundsLeft: Int): Option[T] =
      pageState.value = State(
        ClientSync.SessionGeneration(0),
        liveValues = results.view.mapValues(ClientSync.LiveValue.Ready(_)).toMap,
        openPass = Some(PassReads())
      )
      val content = view
      val reads = state.openPass.getOrElse(PassReads())
      reads.unavailableKeys.foreach((key, reason) =>
        throw IllegalStateException(s"the page cannot show live query ${key.name.value}: $reason")
      )
      val unanswered = (reads.keys -- results.keySet).toList.sorted
      if unanswered.isEmpty then Some(content)
      else if roundsLeft == 0 then
        throw IllegalStateException(
          s"the page still reads new live queries after $MaxAnswerRounds rounds of answers: " +
            unanswered.map(_.name.value).mkString(", ")
        )
      else
        unanswered.foldM(results)((known, key) => resultOf(key).map(known.updated(key, _))) match
          case Some(known) => drawnWith(known, roundsLeft - 1)
          case None => None

    val pageOwnState = state
    try drawnWith(Map.empty, MaxAnswerRounds)
    finally pageState.value = pageOwnState

  private val MaxAnswerRounds = 3

  /** Whether the last pass read a query that has no answer yet. */
  def isAwaitingAnswer: Boolean = state.lastPassKeys.exists(heldValue(_).isEmpty)

  private def heldValue(key: LiveQueryKey): Option[ClientSync.LiveValue] =
    if state.omittedWhileWatched(key) then None else state.liveValues.get(key)

  def read[R](key: LiveQueryKey, decoder: Decoder[R]): Option[R] =
    val (answer, unavailability) = heldValue(key) match
      case None => (None, None)
      case Some(ClientSync.LiveValue.Ready(result)) =>
        decoder.decodeJson(result) match
          case Right(value) => (Some(value), None)
          case Left(failure) => (None, Some(LiveQueryUnavailability.Undecodable(failure)))
      case Some(ClientSync.LiveValue.Denied) => (None, Some(LiveQueryUnavailability.Denied))
      case Some(ClientSync.LiveValue.Failed(lastResult)) =>
        (lastResult.flatMap(decoder.decodeJson(_).toOption), Some(LiveQueryUnavailability.Failed))
    pageState.value = state.copy(openPass = state.openPass.map(_.record(key, unavailability)))
    answer

  def listen(deliver: Report => Unit): Unit =
    listener = Some(deliver)
    report()

  def unlisten(deliver: Report => Unit): Unit =
    if listener.contains(deliver) then listener = None

  private def report(): Unit =
    val readKeys = state.lastPassKeys -- state.omittedWhileWatched
    listener.foreach: deliver =>
      if readKeys != state.reportedReadKeys || state.unreportedUnavailableKeys.nonEmpty then
        val next = Report(state.session, readKeys, state.unreportedUnavailableKeys)
        pageState.value = state.copy(
          reportedReadKeys = readKeys,
          unreportedUnavailableKeys = Map.empty,
          reportedUnavailableKeys =
            state.reportedUnavailableKeys ++ state.unreportedUnavailableKeys.keySet
        )
        deliver(next)
