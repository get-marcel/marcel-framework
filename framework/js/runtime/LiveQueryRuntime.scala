package marcel.runtime

import io.circe.{Decoder, DecodingFailure}
import marcel.platform.PageLocal
import marcel.read.*
import marcel.sync.*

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
  private val page: PageLocal[State] = PageLocal(State(ClientSync.SessionGeneration(0)))
  private def state: State = page.value
  private var listener: Option[Report => Unit] = None

  def reset(session: ClientSync.SessionGeneration): Unit =
    page.value = State(session)

  def sync(
      session: ClientSync.SessionGeneration,
      watchedKeys: Set[LiveQueryKey],
      liveValues: Map[LiveQueryKey, ClientSync.LiveValue]
  ): Unit =
    if session != state.session then reset(session)
    page.value = state.copy(
      modelWatchedKeys = watchedKeys,
      liveValues = liveValues,
      omittedWhileWatched = state.omittedWhileWatched & watchedKeys,
      reportedUnavailableKeys = state.reportedUnavailableKeys & watchedKeys
    )

  def pass[T](pageView: => T): T =
    if state.openPass.isDefined then pageView
    else
      page.value = state.copy(openPass = Some(PassReads()))
      try
        val rendered = pageView
        val reads = state.openPass.getOrElse(PassReads())
        page.value = state.copy(
          openPass = None,
          lastPassKeys = reads.keys,
          omittedWhileWatched = state.omittedWhileWatched ++ (state.modelWatchedKeys -- reads.keys),
          unreportedUnavailableKeys = reads.unavailableKeys -- state.reportedUnavailableKeys
        )
        report()
        rendered
      finally page.value = state.copy(openPass = None)

  /** The live queries that the latest completed pass read. */
  def lastReadKeys: Set[LiveQueryKey] = state.lastPassKeys

  def read[R](key: LiveQueryKey, decoder: Decoder[R]): Option[R] =
    val held = if state.omittedWhileWatched(key) then None else state.liveValues.get(key)
    val (answer, unavailability) = held match
      case None => (None, None)
      case Some(ClientSync.LiveValue.Ready(result)) =>
        decoder.decodeJson(result) match
          case Right(value) => (Some(value), None)
          case Left(failure) => (None, Some(LiveQueryUnavailability.Undecodable(failure)))
      case Some(ClientSync.LiveValue.Denied) => (None, Some(LiveQueryUnavailability.Denied))
      case Some(ClientSync.LiveValue.Failed(lastResult)) =>
        (lastResult.flatMap(decoder.decodeJson(_).toOption), Some(LiveQueryUnavailability.Failed))
    page.value = state.copy(openPass = state.openPass.map(_.record(key, unavailability)))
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
        page.value = state.copy(
          reportedReadKeys = readKeys,
          unreportedUnavailableKeys = Map.empty,
          reportedUnavailableKeys =
            state.reportedUnavailableKeys ++ state.unreportedUnavailableKeys.keySet
        )
        deliver(next)
