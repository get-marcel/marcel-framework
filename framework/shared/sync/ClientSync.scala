package marcel.sync

import marcel.async.*
import marcel.core.*
import marcel.policy.*
import marcel.read.*

import io.circe.Json

import scala.collection.immutable.VectorMap

private[marcel] object ClientSync:
  final case class SessionGeneration(value: Int):
    def next: SessionGeneration = SessionGeneration(value + 1)
  final case class SocketAttempt(value: Int):
    def next: SocketAttempt = SocketAttempt(value + 1)
  object SocketAttempt:
    val initial: SocketAttempt = SocketAttempt(0)
  final case class Generation(value: Int):
    def next: Generation = Generation(value + 1)
  final case class PageEpoch(value: Int)
  final case class RuntimeIncarnation(value: String)

  private val MaximumBufferedDeltas = 128

  enum RecoverySource:
    case Http(generation: Generation)
    case Bootstrap(attempt: SocketAttempt)
    case Rebase(attempt: SocketAttempt, generation: Generation)

  enum RecoveryChannel:
    case Socket(attempt: SocketAttempt)
    case Http

  private enum RecoveryMode:
    case PreferSocket, Http

  final case class RecoveryRequest(
      covers: Set[CoveringKey],
      observedIncarnations: Set[RuntimeIncarnation],
      watchedKeys: Set[LiveQueryKey],
      commandIds: Set[ClientReqId] = Set.empty
  )

  enum Phase[+A]:
    case Ready
    case Recovering(
        generation: Generation,
        channel: RecoveryChannel,
        buffered: Vector[AuthorizedDelta[A]],
        request: RecoveryRequest
    )

  enum ActiveSocket(val attempt: SocketAttempt):
    /** `requiredIncarnation` is set once an HTTP snapshot was adopted while the bootstrap was
      * pending: a bootstrap from another runtime then retires the socket.
      */
    case AwaitingBootstrap(
        socketAttempt: SocketAttempt,
        request: RecoveryRequest,
        requiredIncarnation: Option[RuntimeIncarnation]
    ) extends ActiveSocket(socketAttempt)

    /** `histories` and `watchedKeys` are the record histories and live queries this socket's server
      * session holds.
      */
    case Connected(
        socketAttempt: SocketAttempt,
        covers: CoverState,
        histories: Set[CoveringKey.History],
        watchedKeys: Set[LiveQueryKey]
    ) extends ActiveSocket(socketAttempt)

  /** What the client holds for one answered live query. A failed run keeps the last result; a
    * denial keeps none.
    */
  enum LiveValue:
    case Ready(value: Json)
    case Denied
    case Failed(lastResult: Option[Json])

  /** An outcome and the position of the frame that carried it. */
  final case class PositionedOutcome(position: PublishedPosition, outcome: LiveQueryOutcome):
    def isSettled: Boolean = outcome != LiveQueryOutcome.Failure(LiveQueryFailure.Failed)

  /** A watched live query. `latest` is the newest outcome of any kind and `settled` the newest
    * result or denial, so a failed run falls back to the same result in any delivery order.
    * Outcomes from an older position never replace either; only a snapshot replaces across
    * runtimes.
    */
  enum LiveWatch:
    case Unanswered
    case Answered(latest: PositionedOutcome, settled: Option[PositionedOutcome])

    def value: Option[LiveValue] = this match
      case Unanswered => None
      case Answered(latest, settled) =>
        Some(latest.outcome match
          case LiveQueryOutcome.Ready(result) => LiveValue.Ready(result)
          case LiveQueryOutcome.Failure(LiveQueryFailure.Denied) => LiveValue.Denied
          case LiveQueryOutcome.Failure(LiveQueryFailure.Failed) =>
            LiveValue.Failed(settled.map(_.outcome).collect { case LiveQueryOutcome.Ready(result) =>
              result
            }))

    def absorb(frame: PositionedOutcome, isSnapshot: Boolean): LiveWatch = this match
      case Unanswered => Answered(frame, Option.when(frame.isSettled)(frame))
      case Answered(latest, settled) =>
        Answered(
          newest(latest, frame, isSnapshot),
          if frame.isSettled then Some(settled.fold(frame)(newest(_, frame, isSnapshot)))
          else settled
        )

  final case class PositionedHistory(position: PublishedPosition, outcome: HistoryOutcome)

  final case class SuccessfulReceipt(
      receipt: CommandReceipt,
      position: PublishedPosition,
      coverKeys: Set[CoveringKey.Slice]
  )

  enum ReceiptDelivery:
    case Direct, Recovered

  enum RequestLifecycle:
    case Pending, NeedsVerification, WaitingForOutcome, CanRetry, Retrying
    case Succeeded(value: SuccessfulReceipt, delivery: ReceiptDelivery)

    def isRecoveringCommand: Boolean = this match
      case Pending | Succeeded(_, ReceiptDelivery.Direct) => false
      case _ => true

    def needsOutcome: Boolean = this match
      case NeedsVerification | WaitingForOutcome | CanRetry => true
      case Pending | Retrying | Succeeded(_, _) => false

  enum PreviewState:
    case Visible, Suppressed, Adopted

  final case class Request(
      preview: Optimistic.Pending,
      pageEpoch: PageEpoch,
      lifecycle: RequestLifecycle = RequestLifecycle.Pending,
      previewState: PreviewState = PreviewState.Visible
  ):
    def isPreviewVisible: Boolean = previewState == PreviewState.Visible

    def success: Option[SuccessfulReceipt] = lifecycle match
      case RequestLifecycle.Succeeded(value, _) => Some(value)
      case _ => None

  final case class State[A](
      session: SessionGeneration,
      identity: SyncIdentity,
      confirmed: Option[HeldSnapshot[A]],
      socket: Option[ActiveSocket],
      desired: Set[CoveringKey],
      declinedCovers: Set[CoveringKey],
      phase: Phase[A],
      generation: Generation,
      hydration: Map[CoveringKey, Generation],
      requests: VectorMap[ClientReqId, Request],
      recoveryEvidence: Set[RuntimeIncarnation],
      live: Map[LiveQueryKey, LiveWatch],
      histories: Map[CoveringKey.History, PositionedHistory]
  ):
    def watchedKeys: Set[LiveQueryKey] = live.keySet

    def pendingCommandIds: Set[ClientReqId] = requests.iterator.collect {
      case (id, request) if request.lifecycle.needsOutcome => id
    }.toSet

    /** Every key the session requested or was given: served, in flight or declined. */
    def asked: Set[CoveringKey] = desired ++ declinedCovers

    def holds(key: CoveringKey): Boolean = key match
      case history: CoveringKey.History => histories.contains(history)
      case slice: CoveringKey.Slice => confirmed.exists(_.covers.covers(slice))

    def liveValues: Map[LiveQueryKey, LiveValue] =
      live.flatMap((key, watch) => watch.value.map(key -> _))

    def isAwaitingResponse(requestId: ClientReqId): Boolean =
      requests.get(requestId).exists(_.success.isEmpty)

    /** The confirmed view with visible previews; `None` before the first snapshot. */
    def optimistic: Option[Optimistic.State] = confirmed.map(snapshot =>
      Optimistic.State(
        snapshot.db,
        requests.valuesIterator.filter(_.isPreviewVisible).map(_.preview).toList
      )
    )

  object State:
    def empty[A](identity: SyncIdentity): State[A] = State(
      SessionGeneration(0),
      identity,
      None,
      None,
      Set.empty,
      Set.empty,
      Phase.Ready,
      Generation(0),
      Map.empty,
      VectorMap.empty,
      Set.empty,
      Map.empty,
      Map.empty
    )

  sealed trait Event[+A]

  object Event:
    enum Connection extends Event[Nothing]:
      case SessionChanged(identity: SyncIdentity)
      case SocketOpened(attempt: SocketAttempt)
      case SocketClosed(attempt: SocketAttempt)

    enum Command[+A] extends Event[A]:
      case Dispatched(preview: Optimistic.Pending, pageEpoch: PageEpoch)
      case Succeeded(value: SyncCommandResponse[A])
      case Failed(requestId: ClientReqId)
      case Uncertain(requestId: ClientReqId)
      case Retried(requestId: ClientReqId)

    enum Publication[+A] extends Event[A]:
      case Snapshot(source: RecoverySource, value: AuthorizedSnapshot[A])
      case Delta(attempt: SocketAttempt, value: AuthorizedDelta[A])
      case Hydration(attempt: SocketAttempt, value: PositionedHydration)

    export Connection.*, Command.*, Publication.*

    case object Recover extends Event[Nothing]
    final case class Demand(coverKeys: Set[CoveringKey]) extends Event[Nothing]

    /** The complete set of live queries now watched; it replaces the previous set. */
    final case class Watched(liveKeys: Set[LiveQueryKey]) extends Event[Nothing]
    final case class RecoveryFailed(generation: Generation) extends Event[Nothing]

  enum Effect:
    case Bootstrap(
        attempt: SocketAttempt,
        coverKeys: Set[CoveringKey],
        watchedKeys: Set[LiveQueryKey]
    )
    case Rebase(
        attempt: SocketAttempt,
        generation: Generation,
        coverKeys: Set[CoveringKey],
        watchedKeys: Set[LiveQueryKey]
    )
    case Fetch(
        generation: Generation,
        coverKeys: Set[CoveringKey],
        watchedKeys: Set[LiveQueryKey]
    )
    case Subscribe(attempt: SocketAttempt, generation: Generation, cover: CoveringKey)
    case Watch(attempt: SocketAttempt, key: LiveQueryKey)
    case Unwatch(attempt: SocketAttempt, key: LiveQueryKey)
    case Close(attempt: SocketAttempt)
    case Confirm(receipt: CommandReceipt, command: CommandName, pageEpoch: PageEpoch)
    case ConfirmRecovered(receipt: CommandReceipt, command: CommandName, pageEpoch: PageEpoch)
    case Reject(id: ClientReqId, errors: List[OperationError], pageEpoch: PageEpoch)
    case Unresolved(id: ClientReqId, pageEpoch: PageEpoch)
    case Waiting(id: ClientReqId, pageEpoch: PageEpoch)
    case Recheck(id: ClientReqId)

  final case class Result[A](
      state: State[A],
      effects: List[Effect],
      acceptedSnapshotSource: Option[RecoverySource] = None
  )

  /** Adopts whole authorized views and releases receipts only after their state and covers exist.
    * Cross-runtime receipts require recovery requested after observing their runtime. A requested
    * cover that the accepted snapshot does not cover stays pending and is not requested again in
    * that session; a successful receipt that needs it stays stored, unconfirmed, and starts no
    * recovery.
    *
    * A live value takes the position of the frame that delivered it and ignores older frames,
    * whatever position the rows are at; a command response delivers none. Each watched key is asked
    * once per socket session, so a denied or failed key is not asked again.
    */
  def transition[A](state: State[A], session: SessionGeneration, event: Event[A]): Result[A] =
    if session != state.session then Result(state, Nil)
    else
      val result = event match
        case connection: Event.Connection => connectionEvent(state, connection)
        case command: Event.Command[A] => commandEvent(state, command)
        case publication: Event.Publication[A] => publicationEvent(state, publication)
        case Event.Recover => recover(state)
        case Event.Demand(coverKeys) => demand(state, coverKeys)
        case Event.Watched(liveKeys) => watched(state, liveKeys)
        case Event.RecoveryFailed(generation) => recoveryFailed(state, generation)
      val confirmed = confirmReady(result)
      event match
        case Event.Uncertain(_) => confirmed
        case Event.RecoveryFailed(_) => confirmed
        case _ =>
          val progress = reconcile(confirmed.state)
          confirmed.copy(state = progress.state, effects = confirmed.effects ++ progress.effects)

  private def connectionEvent[A](state: State[A], event: Event.Connection): Result[A] =
    event match
      case Event.SessionChanged(identity) =>
        Result(
          State.empty[A](identity).copy(session = state.session.next),
          state.socket.toList.map(socket => Effect.Close(socket.attempt))
        )
      case Event.SocketOpened(attempt) if state.socket.exists(_.attempt == attempt) =>
        Result(state, Nil)
      case Event.SocketOpened(attempt) =>
        val desired = state.desired ++ state.confirmed.toList.flatMap(_.covers.keys)
        val phase = state.phase match
          case Phase.Recovering(_, RecoveryChannel.Socket(_), _, _) => Phase.Ready
          case _ => state.phase
        Result(
          state.copy(
            socket = Some(
              ActiveSocket.AwaitingBootstrap(
                attempt,
                RecoveryRequest(
                  desired,
                  observedIncarnations(state),
                  state.watchedKeys,
                  state.pendingCommandIds
                ),
                requiredIncarnation = None
              )
            ),
            desired = desired,
            phase = phase,
            hydration = Map.empty
          ),
          state.socket.toList.map(socket => Effect.Close(socket.attempt)) ++
            List(Effect.Bootstrap(attempt, desired, state.watchedKeys))
        )
      case Event.SocketClosed(attempt) if state.socket.exists(_.attempt == attempt) =>
        val closed = state.copy(socket = None, hydration = Map.empty)
        state.phase match
          case Phase.Recovering(_, RecoveryChannel.Socket(`attempt`), _, _) =>
            recover(closed.copy(phase = Phase.Ready), RecoveryMode.Http)
          case _ => Result(closed, Nil)
      case Event.SocketClosed(_) => Result(state, Nil)

  private def commandEvent[A](state: State[A], event: Event.Command[A]): Result[A] =
    event match
      case Event.Dispatched(preview, pageEpoch) =>
        Result(
          state.copy(requests =
            state.requests.updated(preview.clientReqId, Request(preview, pageEpoch))
          ),
          Nil
        )
      case Event.Uncertain(id) =>
        updateRequest(state, id)(request =>
          suppress(request)
            .copy(lifecycle = RequestLifecycle.NeedsVerification)
        )
      case Event.Retried(id) =>
        updateRequest(state, id)(_.copy(lifecycle = RequestLifecycle.Retrying))
      case Event.Failed(id) =>
        if state.isAwaitingResponse(id) then Result(state.copy(requests = state.requests - id), Nil)
        else Result(state, Nil)
      case Event.Succeeded(response) => success(state, response)

  private def publicationEvent[A](state: State[A], event: Event.Publication[A]): Result[A] =
    event match
      case Event.Snapshot(source, snapshot) =>
        acceptedRequest(state, source).fold(Result(state, Nil))(request =>
          if isFromOtherRuntime(state, source, snapshot) then recoverWithHttp(state)
          else
            val installed = receiveSnapshot(state, source, request, snapshot)
            if installed.acceptedSnapshotSource.contains(source) then
              acceptOutcomes(installed, request.commandIds, snapshot)
            else installed
        )
      case Event.Delta(attempt, delta) if state.socket.exists {
            case ActiveSocket.Connected(`attempt`, _, _, _) => true
            case _ => false
          } =>
        socketDelta(state, delta)
      case Event.Hydration(attempt, value) if state.socket.exists(_.attempt == attempt) =>
        receiveHydration(state, value)
      case _ => Result(state, Nil)

  private def receiveSnapshot[A](
      state: State[A],
      source: RecoverySource,
      request: RecoveryRequest,
      snapshot: AuthorizedSnapshot[A]
  ): Result[A] =
    val served = snapshot.histories.map(_.key).toSet
    val declined = request.covers.filterNot(isServed(_, snapshot.covers, served))
    def connected(attempt: SocketAttempt) =
      Some(ActiveSocket.Connected(attempt, snapshot.covers, served, request.watchedKeys))
    val nextSocket = source match
      case RecoverySource.Bootstrap(attempt) => connected(attempt)
      case RecoverySource.Rebase(attempt, _) => connected(attempt)
      case RecoverySource.Http(_) =>
        state.socket.collect { case ActiveSocket.AwaitingBootstrap(attempt, pending, _) =>
          ActiveSocket.AwaitingBootstrap(
            attempt,
            pending,
            Some(runtimeIncarnation(snapshot.position))
          )
        }
    val retired = state.socket.filterNot(socket => nextSocket.exists(_.attempt == socket.attempt))
    val buffered = state.phase match
      case Phase.Recovering(_, _, frames, _) => frames
      case _ => Vector.empty
    val receiving = state.copy(
      phase = Phase.Ready,
      recoveryEvidence = request.observedIncarnations,
      desired = state.desired -- declined,
      declinedCovers = state.declinedCovers ++ declined
    )
    val older = buffered.filter(delta =>
      PublishedPosition.compare(delta.position, snapshot.position).exists(_ < 0)
    )
    val newer = buffered.filter(delta =>
      PublishedPosition.compare(delta.position, snapshot.position).exists(_ >= 0)
    )
    val absorbed = absorbSnapshotResults(
      older.foldLeft(receiving)(absorbDeltaResults),
      snapshot
    )
    val unanswered = declined.collect { case history: CoveringKey.History => history }
    val (installed, hasInstalledSnapshot) = adoptSnapshot(
      absorbed.copy(
        socket = nextSocket,
        hydration = Map.empty,
        histories = absorbed.histories -- unanswered
      ),
      snapshot.held,
      canChangeIncarnation = true
    )
    val replayed = newer
      .foldLeft(Result(installed, Nil)) { (result, delta) =>
        val next = socketDelta(result.state, delta)
        Result(next.state, result.effects ++ next.effects)
      }
    Result(
      replayed.state,
      retired.toList.map(socket => Effect.Close(socket.attempt)) ++ replayed.effects,
      Option.when(hasInstalledSnapshot)(source)
    )

  private def updateRequest[A](
      state: State[A],
      id: ClientReqId
  )(update: Request => Request): Result[A] =
    Result(state.copy(requests = state.requests.updatedWith(id)(_.map(update))), Nil)

  private def acceptOutcomes[A](
      installed: Result[A],
      asked: Set[ClientReqId],
      snapshot: AuthorizedSnapshot[A]
  ): Result[A] =
    val received = snapshot.commandOutcomes.foldLeft(installed)((result, outcome) =>
      absorbOutcome(result, asked, snapshot.position, outcome)
    )
    val unanswered = asked -- snapshot.commandOutcomes.map(_.requestId)
    unanswered.intersect(received.state.pendingCommandIds).foldLeft(received) { (result, id) =>
      val request = result.state.requests(id)
      val lifecycle = request.lifecycle match
        case RequestLifecycle.NeedsVerification => RequestLifecycle.WaitingForOutcome
        case previous => previous
      recordVerification(result, id, request, lifecycle, Effect.Recheck(id))
    }

  private def absorbOutcome[A](
      result: Result[A],
      asked: Set[ClientReqId],
      position: PublishedPosition,
      outcome: RecoveredCommand
  ): Result[A] =
    val id = outcome.requestId
    val pending =
      result.state.requests.get(id).filter(request => asked(id) && request.lifecycle.needsOutcome)
    pending.fold(result) { request =>
      outcome match
        case RecoveredCommand.Confirmed(receipt, covers) =>
          result.copy(state = storeSuccess(result.state, request, receipt, position, covers))
        case RecoveredCommand.Rejected(_, errors) =>
          result.copy(
            state = result.state.copy(requests = result.state.requests - id),
            effects = result.effects :+ Effect.Reject(id, errors, request.pageEpoch)
          )
        case RecoveredCommand.Waiting(_) =>
          recordVerification(
            result,
            id,
            request,
            RequestLifecycle.WaitingForOutcome,
            Effect.Waiting(id, request.pageEpoch)
          )
        case RecoveredCommand.Unknown(_) =>
          recordVerification(
            result,
            id,
            request,
            RequestLifecycle.CanRetry,
            Effect.Unresolved(id, request.pageEpoch)
          )
    }

  private def recordVerification[A](
      result: Result[A],
      id: ClientReqId,
      request: Request,
      lifecycle: RequestLifecycle,
      effect: Effect
  ): Result[A] =
    result.copy(
      state = result.state
        .copy(requests = result.state.requests.updated(id, request.copy(lifecycle = lifecycle))),
      effects = result.effects :+ effect
    )

  private def storeSuccess[A](
      state: State[A],
      request: Request,
      receipt: CommandReceipt,
      position: PublishedPosition,
      covers: Set[CoveringKey.Slice]
  ): State[A] =
    val stored = SuccessfulReceipt(receipt, position, covers)
    val delivery =
      if request.lifecycle.isRecoveringCommand then ReceiptDelivery.Recovered
      else ReceiptDelivery.Direct
    state.copy(
      requests = state.requests
        .updated(
          receipt.clientReqId,
          request.copy(lifecycle = RequestLifecycle.Succeeded(stored, delivery))
        ),
      desired = state.desired ++ covers.filterNot(state.declinedCovers)
    )

  private def observedIncarnations[A](state: State[A]): Set[RuntimeIncarnation] =
    state.confirmed.map(_.position).map(runtimeIncarnation).toSet ++
      state.requests.valuesIterator.flatMap(_.success.map(_.position).map(runtimeIncarnation))

  private def isFromOtherRuntime[A](
      state: State[A],
      source: RecoverySource,
      snapshot: AuthorizedSnapshot[A]
  ): Boolean = (source, state.socket) match
    case (
          RecoverySource.Bootstrap(attempt),
          Some(ActiveSocket.AwaitingBootstrap(socketAttempt, _, Some(required)))
        ) =>
      attempt == socketAttempt && required != runtimeIncarnation(snapshot.position)
    case _ => false

  private def runtimeIncarnation(position: PublishedPosition): RuntimeIncarnation =
    RuntimeIncarnation(position.incarnation)

  private def receiveHydration[A](state: State[A], value: PositionedHydration): Result[A] =
    val covering = value.hydrated.covering
    def received(served: ActiveSocket.Connected => ActiveSocket.Connected): State[A] =
      val socket = state.socket.map {
        case connected: ActiveSocket.Connected => served(connected)
        case awaiting => awaiting
      }
      state.copy(hydration = state.hydration - covering, socket = socket)
    (state.hydration.get(covering), state.confirmed, value.hydrated) match
      case (Some(generation), _, _) if generation != Generation(value.generation) =>
        Result(state, Nil)
      case (Some(_), Some(_), Hydrated.History(record)) =>
        val delivered =
          received(connected => connected.copy(histories = connected.histories + record.key))
        Result(absorbHistories(delivered, value.position, List(record), isSnapshot = false), Nil)
      case (Some(_), Some(current), Hydrated.Rows(_, _, _)) if current.position != value.position =>
        recover(state.copy(hydration = state.hydration - covering))
      case (Some(_), Some(current), Hydrated.Rows(key, isExhausted, rows)) =>
        val snapshot = current.copy(
          rows = mergeRows(removeCovered(current.rows, key), rows),
          covers = current.covers.add(key, isExhausted)
        )
        val delivered =
          received(connected => connected.copy(covers = connected.covers.add(key, isExhausted)))
        Result(install(delivered, snapshot), Nil)
      case _ => Result(state, Nil)

  private def recoveryFailed[A](state: State[A], generation: Generation): Result[A] =
    state.phase match
      case Phase.Recovering(`generation`, _, _, _) =>
        val rechecks = state.pendingCommandIds.toList.map(Effect.Recheck(_))
        Result(state.copy(phase = Phase.Ready), rechecks)
      case _ => Result(state, Nil)

  def acceptedRequest[A](
      state: State[A],
      source: RecoverySource
  ): Option[RecoveryRequest] = source match
    case RecoverySource.Bootstrap(attempt) =>
      state.socket.collect { case ActiveSocket.AwaitingBootstrap(`attempt`, request, _) => request }
    case RecoverySource.Rebase(attempt, generation) =>
      state.phase match
        case Phase.Recovering(`generation`, RecoveryChannel.Socket(`attempt`), _, request)
            if state.socket.exists(_.attempt == attempt) =>
          Some(request)
        case _ => None
    case RecoverySource.Http(generation) =>
      state.phase match
        case Phase.Recovering(`generation`, RecoveryChannel.Http, _, request) => Some(request)
        case _ => None

  private def recover[A](
      state: State[A],
      mode: RecoveryMode = RecoveryMode.PreferSocket
  ): Result[A] = state.phase match
    case Phase.Recovering(_, _, _, _) => Result(state, Nil)
    case Phase.Ready =>
      val generation = state.generation.next
      val channel = (mode, state.socket) match
        case (RecoveryMode.PreferSocket, Some(ActiveSocket.Connected(attempt, _, _, _))) =>
          RecoveryChannel.Socket(attempt)
        case _ => RecoveryChannel.Http
      val effect = channel match
        case RecoveryChannel.Http => Effect.Fetch(generation, state.desired, state.watchedKeys)
        case RecoveryChannel.Socket(attempt) =>
          Effect.Rebase(attempt, generation, state.desired, state.watchedKeys)
      Result(
        state.copy(
          phase = Phase.Recovering(
            generation,
            channel,
            Vector.empty,
            RecoveryRequest(
              state.desired,
              observedIncarnations(state),
              state.watchedKeys,
              state.pendingCommandIds
            )
          ),
          generation = generation
        ),
        List(effect)
      )

  private def demand[A](state: State[A], coverKeys: Set[CoveringKey]): Result[A] =
    val requested = coverKeys -- state.declinedCovers
    val desired = state.desired ++ requested
    val fresh = requested.filterNot(key => state.holds(key) || state.hydration.contains(key))
    (state.socket, state.phase) match
      case (Some(ActiveSocket.Connected(attempt, _, _, _)), Phase.Ready) =>
        val generation = state.generation.next
        Result(
          state.copy(
            desired = desired,
            generation = generation,
            hydration = state.hydration ++ fresh.map(_ -> generation)
          ),
          fresh.toList.map(key => Effect.Subscribe(attempt, generation, key))
        )
      case _ => Result(state.copy(desired = desired), Nil)

  private def success[A](state: State[A], response: SyncCommandResponse[A]): Result[A] =
    val id = response.receipt.clientReqId
    state.requests.get(id) match
      case None => Result(state, Nil)
      case Some(request) if request.success.isDefined => Result(state, Nil)
      case Some(request) =>
        val (position, coverKeys) = response.update match
          case AuthorizedUpdate.Snapshot(value) => (value.position, value.covers.keys)
          case AuthorizedUpdate.Delta(value) => (value.position, value.supplements.keys)
        val next = storeSuccess(state, request, response.receipt, position, coverKeys)
        val hasCurrentIncarnation =
          state.confirmed.forall(_.position.incarnation == position.incarnation)
        if next.phase != Phase.Ready || !hasCurrentIncarnation || !hasSocketCoverage(
            next,
            coverKeys
          )
        then Result(next, Nil)
        else
          response.update match
            case AuthorizedUpdate.Snapshot(snapshot) =>
              Result(adoptSnapshot(next, snapshot, canChangeIncarnation = false)._1, Nil)
            case AuthorizedUpdate.Delta(delta) =>
              applyDelta(next, delta.copy(liveResults = LiveQueryResults.empty, histories = Nil))

  private def socketDelta[A](state: State[A], delta: AuthorizedDelta[A]): Result[A] =
    state.phase match
      case Phase.Recovering(generation, channel, buffered, request) =>
        if buffered.size >= MaximumBufferedDeltas then recoverWithHttp(state)
        else
          Result(
            state.copy(phase = Phase.Recovering(generation, channel, buffered :+ delta, request)),
            Nil
          )
      case Phase.Ready =>
        val applied = applyDelta(state, delta)
        val hasUnresolvedOutcome = delta.patch.clientReqIds.exists(id =>
          applied.state.requests.get(id).exists(_.lifecycle.needsOutcome)
        )
        if hasUnresolvedOutcome then
          val recovery = recover(applied.state)
          applied.copy(state = recovery.state, effects = applied.effects ++ recovery.effects)
        else applied

  private def watched[A](state: State[A], liveKeys: Set[LiveQueryKey]): Result[A] =
    Result(
      state.copy(live =
        liveKeys.map(key => key -> state.live.getOrElse(key, LiveWatch.Unanswered)).toMap
      ),
      Nil
    )

  private def absorbDeltaResults[A](state: State[A], delta: AuthorizedDelta[A]): State[A] =
    absorbHistories(
      absorbLiveResults(state, delta.position, delta.liveResults, isSnapshot = false),
      delta.position,
      delta.histories,
      isSnapshot = false
    )

  private def absorbSnapshotResults[A](
      state: State[A],
      snapshot: AuthorizedSnapshot[A]
  ): State[A] =
    absorbHistories(
      absorbLiveResults(state, snapshot.position, snapshot.liveResults, isSnapshot = true),
      snapshot.position,
      snapshot.histories,
      isSnapshot = true
    )

  // Histories and live results order by their own frames, not rows.
  private def absorbHistories[A](
      state: State[A],
      position: PublishedPosition,
      records: List[RecordHistory],
      isSnapshot: Boolean
  ): State[A] =
    val histories = records.foldLeft(state.histories) { (histories, record) =>
      val frame = PositionedHistory(position, record.outcome)
      val kept = histories
        .get(record.key)
        .filterNot(held => isAtLeast(frame.position, held.position, isSnapshot))
      histories.updated(record.key, kept.getOrElse(frame))
    }
    state.copy(histories = histories)

  private def absorbLiveResults[A](
      state: State[A],
      position: PublishedPosition,
      results: LiveQueryResults,
      isSnapshot: Boolean
  ): State[A] =
    val live = results.outcomes.foldLeft(state.live) { case (live, (key, outcome)) =>
      live.get(key).fold(live) { watch =>
        live.updated(key, watch.absorb(PositionedOutcome(position, outcome), isSnapshot))
      }
    }
    state.copy(live = live)

  private def newest(
      held: PositionedOutcome,
      frame: PositionedOutcome,
      isSnapshot: Boolean
  ): PositionedOutcome =
    if isAtLeast(frame.position, held.position, isSnapshot) then frame else held

  private def isAtLeast(
      frame: PublishedPosition,
      held: PublishedPosition,
      isSnapshot: Boolean
  ): Boolean =
    PublishedPosition.compare(frame, held).fold(isSnapshot)(_ >= 0)

  private def askWatchedKeys[A](state: State[A]): Result[A] =
    (state.socket, state.phase) match
      case (Some(connected: ActiveSocket.Connected), Phase.Ready)
          if connected.watchedKeys != state.watchedKeys =>
        val attempt = connected.socketAttempt
        val added = (state.watchedKeys -- connected.watchedKeys).toList.sorted
        val removed = (connected.watchedKeys -- state.watchedKeys).toList.sorted
        Result(
          state.copy(socket = Some(connected.copy(watchedKeys = state.watchedKeys))),
          added.map(Effect.Watch(attempt, _)) ++ removed.map(Effect.Unwatch(attempt, _))
        )
      case _ => Result(state, Nil)

  private def recoverWithHttp[A](state: State[A]): Result[A] =
    val phase = state.phase match
      case Phase.Recovering(_, RecoveryChannel.Http, _, _) => state.phase
      case _ => Phase.Ready
    val recovering = recover(
      state.copy(socket = None, phase = phase, hydration = Map.empty),
      RecoveryMode.Http
    )
    Result(
      recovering.state,
      state.socket.toList.map(socket => Effect.Close(socket.attempt)) ++ recovering.effects
    )

  private def applyDelta[A](state: State[A], delta: AuthorizedDelta[A]): Result[A] =
    state.confirmed match
      case None => recover(state)
      case Some(current) =>
        PublishedPosition.compare(delta.position, current.position) match
          case Some(comparison) if comparison < 0 => Result(absorbDeltaResults(state, delta), Nil)
          case Some(0) =>
            val supplement = delta.patch.upserts.filter((entity, _) =>
              delta.supplements.keys.exists(_.entityName == entity)
            )
            val snapshot = current.copy(
              rows = mergeRows(current.rows, supplement),
              covers = union(current.covers, delta.supplements)
            )
            val installed = install(absorbDeltaResults(state, delta), snapshot)
            Result(retire(installed, delta.patch.clientReqIds.toSet), Nil)
          case Some(_) if delta.basePosition == current.position =>
            val snapshot = HeldSnapshot(
              delta.position,
              delta.patch.cursor,
              DbPatch.applyTo(current.rows, delta.patch),
              delta.viewer,
              union(current.covers, delta.supplements)
            )
            val installed = install(absorbDeltaResults(state, delta), snapshot)
            Result(retire(installed, delta.patch.clientReqIds.toSet), Nil)
          case _ => recover(state)

  private def adoptSnapshot[A](
      state: State[A],
      snapshot: HeldSnapshot[A],
      canChangeIncarnation: Boolean
  ): (State[A], Boolean) =
    state.confirmed match
      case Some(current) =>
        PublishedPosition.compare(snapshot.position, current.position) match
          case Some(comparison) if comparison < 0 => (state, false)
          case Some(0) if !canChangeIncarnation =>
            (
              install(
                state,
                snapshot.copy(
                  rows = mergeRows(current.rows, snapshot.rows),
                  covers = union(current.covers, snapshot.covers)
                )
              ),
              true
            )
          case None if !canChangeIncarnation => (state, false)
          case _ => (install(state, snapshot), true)
      case None => (install(state, snapshot), true)

  private def install[A](state: State[A], snapshot: HeldSnapshot[A]): State[A] =
    val hasViewerChanged = state.confirmed.exists(_.viewer != snapshot.viewer)
    val removed = state.confirmed.toList
      .flatMap(_.rows)
      .flatMap { (entity, rows) =>
        rows.keySet
          .diff(snapshot.rows.getOrElse(entity, Map.empty).keySet)
          .map(ref => RowKey(entity, ref))
      }
      .toSet
    val requests = state.requests.map { (id, request) =>
      val hasRemovedRowOverlap = request.preview.events.exists {
        case event: marcel.core.Event.EntityCreated =>
          removed.contains(RowKey(event.entity, event.ref))
        case event: marcel.core.Event.FieldUpdated =>
          removed.contains(RowKey(event.entity, event.ref))
        case event: marcel.core.Event.EntityDeleted =>
          removed.contains(RowKey(event.entity, event.ref))
        case _ => false
      }
      id -> (if hasViewerChanged || hasRemovedRowOverlap then suppress(request) else request)
    }
    state.copy(
      confirmed = Some(snapshot),
      requests = requests,
      desired = state.desired ++ snapshot.covers.keys
    )

  private def suppress(request: Request): Request =
    request.copy(previewState = PreviewState.Suppressed)

  private def adoptPreview(request: Request): Request = request.previewState match
    case PreviewState.Visible => request.copy(previewState = PreviewState.Adopted)
    case PreviewState.Suppressed | PreviewState.Adopted => request

  private def retire[A](state: State[A], ids: Set[ClientReqId]): State[A] =
    state.copy(requests = state.requests.map { (id, request) =>
      id -> (if ids.contains(id) then adoptPreview(request) else request)
    })

  private def hasSocketCoverage[A](state: State[A], coverKeys: Iterable[CoveringKey]): Boolean =
    state.socket.forall {
      case ActiveSocket.Connected(_, covers, histories, _) =>
        coverKeys.forall(isServed(_, covers, histories))
      case ActiveSocket.AwaitingBootstrap(_, _, _) => true
    }

  private def hasAdoptedSuccess[A](state: State[A], success: SuccessfulReceipt): Boolean =
    state.confirmed.exists { current =>
      val hasBarrier = PublishedPosition.compare(current.position, success.position) match
        case Some(comparison) => comparison >= 0
        case None => state.recoveryEvidence.contains(runtimeIncarnation(success.position))
      hasBarrier && success.coverKeys.forall(current.covers.covers)
    }

  private def isReceiptReady[A](state: State[A], success: SuccessfulReceipt): Boolean =
    hasAdoptedSuccess(state, success) && hasSocketCoverage(state, success.coverKeys)

  private def recoveredReceiptAt[A](
      confirmed: Option[HeldSnapshot[A]],
      success: SuccessfulReceipt
  ): CommandReceipt =
    confirmed.filter(_.position != success.position).fold(success.receipt) { current =>
      val patch = success.receipt.patch
      val stillVisible = patch.upserts.flatMap { (entity, rows) =>
        val visible = current.rows.getOrElse(entity, Map.empty)
        val retained = rows.keysIterator.flatMap(ref => visible.get(ref).map(ref -> _)).toMap
        Option.when(retained.nonEmpty)(entity -> retained)
      }
      success.receipt.copy(patch = patch.copy(upserts = stillVisible))
    }

  private def confirmReady[A](result: Result[A]): Result[A] =
    val adopted = result.state.requests.collect {
      case (id, request) if request.success.exists(hasAdoptedSuccess(result.state, _)) => id
    }.toSet
    val state = retire(result.state, adopted)
    val ready = state.requests.toList.flatMap { (id, request) =>
      request.success.flatMap { success =>
        Option.when(isReceiptReady(state, success))(
          id -> (if request.lifecycle.isRecoveringCommand then
                   Effect.ConfirmRecovered(
                     recoveredReceiptAt(state.confirmed, success),
                     request.preview.handlerName,
                     request.pageEpoch
                   )
                 else
                   Effect.Confirm(success.receipt, request.preview.handlerName, request.pageEpoch))
        )
      }
    }
    result.copy(
      state = state.copy(requests = state.requests -- ready.map(_._1)),
      effects = result.effects ++ ready.map(_._2)
    )

  private def reconcile[A](state: State[A]): Result[A] =
    val recoverableReceipts = state.requests.valuesIterator
      .flatMap(_.success)
      .filterNot(_.coverKeys.exists(state.declinedCovers))
      .toList
    val hasUnorderedReceipt = recoverableReceipts.exists(success =>
      state.confirmed.exists(_.position.incarnation != success.position.incarnation)
    )
    val queued = state.requests.iterator.collect {
      case (id, request) if request.lifecycle == RequestLifecycle.NeedsVerification => id
    }.toSet
    val bootstrapping = state.socket
      .collect { case ActiveSocket.AwaitingBootstrap(_, request, _) =>
        request.commandIds
      }
      .getOrElse(Set.empty)
    val hasQueuedVerification = (queued -- bootstrapping).nonEmpty
    if hasUnorderedReceipt then recoverWithHttp(state)
    else if hasQueuedVerification then recover(state)
    else
      val uncovered = state.desired.filterNot(state.hydration.contains)
      val hasMissingCover = uncovered.exists(key => !state.holds(key))
      if recoverableReceipts.nonEmpty || hasMissingCover || !hasSocketCoverage(state, uncovered)
      then recover(state)
      else askWatchedKeys(state)

  private def isServed(
      key: CoveringKey,
      covers: CoverState,
      histories: Set[CoveringKey.History]
  ): Boolean = key match
    case history: CoveringKey.History => histories(history)
    case slice: CoveringKey.Slice => covers.covers(slice)

  private def union(left: CoverState, right: CoverState): CoverState =
    CoverState(left.keys ++ right.keys, left.latestExhausted ++ right.latestExhausted)

  private def mergeRows(left: RawDb, right: RawDb): RawDb = right.foldLeft(left) {
    case (db, (entity, rows)) => db.updated(entity, db.getOrElse(entity, Map.empty) ++ rows)
  }

  private def removeCovered(rows: RawDb, covering: CoveringKey.Slice): RawDb =
    val entity = covering.entityName
    val remaining = rows.getOrElse(entity, Map.empty).filterNot { (ref, fields) =>
      covering match
        case CoveringKey.Row(_, target) => ref == target
        case CoveringKey.ByRef(_, field, target) =>
          fields.get(field).flatMap(_.asString).contains(target.value)
        case CoveringKey.Latest(_, _) => false
    }
    if remaining.isEmpty then rows - entity else rows.updated(entity, remaining)
