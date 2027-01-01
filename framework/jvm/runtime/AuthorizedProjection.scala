package marcel.runtime

import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.sync.*
import marcel.write.*

import java.time.Instant
import scala.math.Ordering.Implicits.infixOrderingOps

private[marcel] final case class AuthorizedBaseline[A](
    view: SessionView[A],
    covers: CoverState,
    cutoffs: Map[EntityName, Instant],
    liveQueries: Map[LiveQueryKey, LiveSubscription],
    histories: Map[CoveringKey.History, HeldHistory]
):
  def published: PublishedState = view.published
  def viewer: AuthorizedViewer[A] = view.viewer

private[marcel] enum HeldHistory:
  // Never read a system record's history log.
  case Hidden
  case Read[E](
      entityDef: EntityDef[E],
      ref: RefTo[E],
      committed: List[HistoryEntry[E]],
      visible: Either[Throwable, List[HistoryEntry[E]]]
  )
  case Failed(failure: HistoryReadFailure)

  def answerFailure: Option[HistoryAnswerFailure] = this match
    case Failed(failure) => Some(HistoryAnswerFailure.LogFailed(failure))
    case Read(_, _, _, Left(cause)) => Some(HistoryAnswerFailure.RuleFailed(cause))
    case Hidden | Read(_, _, _, Right(_)) => None

  /** Only a reader who sees the record's row learns that its history failed. */
  def answer(key: CoveringKey.History, canSeeRecord: Boolean): RecordHistory =
    val outcome = this match
      case Read(entityDef, _, _, Right(visible)) =>
        HistoryOutcome.Entries(visible.map(HistoryEntryRow.of(entityDef, _)))
      case _ => shown(canSeeRecord).fold(HistoryOutcome.Failed)(_ => HistoryOutcome.Entries(Nil))
    RecordHistory(key.entity, key.ref, outcome)

  // Same answer as comparing `answer`s, without encoding entries.
  def answersAlike(canSeeRecord: Boolean, other: HeldHistory, canOtherSee: Boolean): Boolean =
    shown(canSeeRecord) == other.shown(canOtherSee)

  private def shown(canSeeRecord: Boolean): Option[List[HistoryEntry[?]]] = this match
    case Read(_, _, _, Right(visible)) => Some(visible)
    case Read(_, _, _, Left(_)) | Failed(_) => Option.when(!canSeeRecord)(Nil)
    case Hidden => Some(Nil)

private[marcel] enum HistoryAnswerFailure:
  case LogFailed(failure: HistoryReadFailure)
  case RuleFailed(cause: Throwable)

  def exception: Option[Throwable] = this match
    case LogFailed(failure) => failure.exception
    case RuleFailed(cause) => Some(cause)

  override def toString: String = this match
    case LogFailed(failure) => failure.toString
    case RuleFailed(cause) =>
      val reason = Option(cause.getMessage).getOrElse(cause.getClass.getSimpleName)
      s"the read rule threw on an earlier version: $reason"

private[marcel] final case class LiveSubscription(
    outcome: LiveQueryOutcome,
    reads: ObservedEntities
)

private[marcel] sealed trait SessionIncident

private[marcel] final case class LiveQueryError(name: QueryName, cause: Throwable)
    extends SessionIncident

private[marcel] final case class HistoryReadError(
    key: CoveringKey.History,
    failure: HistoryAnswerFailure
) extends SessionIncident

private[marcel] sealed trait RanSessionWork:
  def incidents: List[SessionIncident]

private[marcel] final case class AuthorizedSessionStep[A](
    state: AuthorizedBaseline[A],
    frames: List[SyncServerFrame[A]],
    incidents: List[SessionIncident]
) extends RanSessionWork

private[marcel] final case class OpenedSession[A](
    baseline: AuthorizedBaseline[A],
    bootstrap: SyncBootstrap[A],
    incidents: List[SessionIncident]
) extends RanSessionWork

private[marcel] final case class AuthorizedAdvance[A](
    baseline: AuthorizedBaseline[A],
    delta: AuthorizedDelta[A],
    change: ViewerChange[A],
    incidents: List[SessionIncident]
)

private[marcel] enum AuthorizedSessionInput:
  case Publication(value: PublishedCommit)
  case Rebase(
      generation: Int,
      published: PublishedState,
      covers: Set[CoveringKey],
      watchedKeys: Set[LiveQueryKey]
  )
  case Subscribe(generation: Int, covering: CoveringKey)
  case Watch(key: LiveQueryKey)
  case Unwatch(key: LiveQueryKey)
  case Presence(subject: String, isConnected: Boolean)

/** Produces viewer, rows, coverage, and live-query results from one acknowledged publication. */
private[marcel] final class AuthorizedProjection[A](
    policy: ReadPolicy.Aux[?, A],
    defs: Map[EntityName, EntityDef[?]],
    liveQueries: LiveQueryEvaluator,
    migrations: MigrationRegistry
):
  import AuthorizedProjection.*

  private val schemaHash = SyncSchema.hash(defs)

  def baseline(
      state: PublishedState,
      subject: Option[RefTo[User]],
      desired: Set[CoveringKey]
  ): AuthorizedBaseline[A] =
    val view = SessionView.at(state, subject, policy, defs)
    withCovers(
      AuthorizedBaseline(view, CoverState.empty, Map.empty, Map.empty, Map.empty),
      desired
    )

  /** Invalid covers leave the baseline unchanged; Latest windows clamp to MaxLatestWindow. */
  def hydrate(
      baseline: AuthorizedBaseline[A],
      generation: Int,
      key: CoveringKey
  ): (AuthorizedBaseline[A], Option[PositionedHydration]) =
    def positioned(hydrated: Hydrated) =
      PositionedHydration(baseline.published.position, generation, hydrated)
    historyKey(key) match
      case Some(history) =>
        val held = openHistory(baseline.published, baseline.viewer, history)
        (
          baseline.copy(histories = baseline.histories.updated(history, held)),
          Some(
            positioned(Hydrated.History(held.answer(history, canSee(baseline.view.rows, history))))
          )
        )
      case None =>
        normalize(key).fold((baseline, Option.empty[PositionedHydration])) { normalized =>
          val (rows, isExhausted, cutoff) = hydrationRows(baseline.view.rows, normalized)
          (
            addCover(baseline, normalized, isExhausted, cutoff),
            Some(positioned(Hydrated.Rows(normalized, isExhausted, rows)))
          )
        }

  private def historyKey(key: CoveringKey): Option[CoveringKey.History] = key match
    case history @ CoveringKey.History(entity, _) =>
      Option.when(defs.get(entity).exists(!_.ephemeral))(history)
    case _ => None

  private def openHistory(
      published: PublishedState,
      viewer: AuthorizedViewer[A],
      key: CoveringKey.History
  ): HeldHistory =
    def read[E](entityDef: EntityDef[E]): HeldHistory =
      val ref = RefTo[E](key.ref.value)
      published.state.log
        .toRight(HistoryReadFailure.NoLog)
        .flatMap(_.history(entityDef, ref, published.cursor))
        .fold(
          HeldHistory.Failed(_),
          committed =>
            filtered(HeldHistory.Read(entityDef, ref, committed, Right(Nil)), viewer, published.db)
        )
    val entityDef = defs(key.entity)
    if entityDef.system then HeldHistory.Hidden else read(entityDef)

  private def advanceHistory(
      key: CoveringKey.History,
      held: HeldHistory,
      published: PublishedState,
      commit: Commit,
      hasViewerChanged: Boolean,
      viewer: AuthorizedViewer[A]
  ): HeldHistory = held match
    case read: HeldHistory.Read[e] =>
      EntityHistory.ofCommit(read.entityDef, read.ref, commit, migrations) match
        case Left(EntityHistoryError.MissingOrigin(_, _)) => openHistory(published, viewer, key)
        case Left(error) => HeldHistory.Failed(HistoryReadFailure.Corrupted(error))
        case Right(added) =>
          if added.isEmpty && !hasViewerChanged &&
            !policy.canChangeHistoryVisibility(read.entityDef.name, commit)
          then read
          else filtered(read.copy(committed = read.committed ++ added), viewer, published.db)
    case HeldHistory.Failed(HistoryReadFailure.Unreadable(_)) =>
      openHistory(published, viewer, key)
    case HeldHistory.Hidden | HeldHistory.Failed(_) => held

  private def filtered[E](
      read: HeldHistory.Read[E],
      viewer: AuthorizedViewer[A],
      db: TypedDb[Any]
  ): HeldHistory.Read[E] =
    val visible = AppCodeFailure.caught(
      policy.readableHistory(viewer, db, read.entityDef, read.committed)
    )
    read.copy(visible = visible)

  private def withCovers(
      baseline: AuthorizedBaseline[A],
      desired: Iterable[CoveringKey]
  ): AuthorizedBaseline[A] =
    desired.flatMap(normalize).foldLeft(baseline) { (current, key) =>
      val (_, isExhausted, cutoff) = hydrationRows(current.view.rows, key)
      addCover(current, key, isExhausted, cutoff)
    }

  private def addCover(
      baseline: AuthorizedBaseline[A],
      key: CoveringKey.Slice,
      isExhausted: Boolean,
      cutoff: Option[Instant]
  ): AuthorizedBaseline[A] =
    val cutoffs = cutoff.fold(baseline.cutoffs)(
      AuthorizedProjection.withOldestCutoff(baseline.cutoffs, key.entityName, _)
    )
    baseline.copy(covers = baseline.covers.add(key, isExhausted), cutoffs = cutoffs)

  private def openBaseline(
      published: PublishedState,
      subject: Option[RefTo[User]],
      covers: Set[CoveringKey],
      watchedKeys: Set[LiveQueryKey]
  ): (AuthorizedBaseline[A], List[SessionIncident]) =
    val evaluations =
      watchedKeys.toList.sorted.map(key => key -> evaluate(published, subject, key))
    val opened = baseline(published, subject, covers)
    val histories = covers
      .flatMap(historyKey)
      .map(key => key -> openHistory(published, opened.viewer, key))
      .toMap
    (
      opened.copy(
        liveQueries = evaluations.map((key, evaluation) => key -> evaluation.subscription).toMap,
        histories = histories
      ),
      evaluations.flatMap((_, evaluation) => evaluation.error) ++
        failedSince(Map.empty, histories)
    )

  private def evaluate(
      published: PublishedState,
      subject: Option[RefTo[User]],
      key: LiveQueryKey
  ): LiveEvaluation =
    val tracking = new TrackingDb(published.db)
    val result = liveQueries(key, subject, tracking.db)
    LiveEvaluation(
      LiveSubscription(LiveQueryFault.outcomeOf(result), tracking.observed),
      result.left.toOption.collect { case LiveQueryFault.HandlerError(cause) =>
        LiveQueryError(key.name, cause)
      }
    )

  def snapshot(baseline: AuthorizedBaseline[A]): AuthorizedSnapshot[A] =
    val rows = baseline.view.rows.ofEntities(entity => defs.get(entity).forall(!_.unbounded))
    val coveredRows = baseline.covers.keys.foldLeft(rows) { (rows, key) =>
      val (supplement, _, _) = hydrationRows(baseline.view.rows, key)
      supplement.foldLeft(rows) { case (rows, (entity, additions)) =>
        rows.updated(entity, rows.getOrElse(entity, Map.empty) ++ additions)
      }
    }
    AuthorizedSnapshot(
      baseline.published.position,
      baseline.published.cursor,
      coveredRows,
      baseline.viewer,
      baseline.covers,
      LiveQueryResults(baseline.liveQueries.view.mapValues(_.outcome).toMap),
      records(baseline.histories, baseline.view.rows)
    )

  /** Reuse excludes historical Latest windows and ByRef sets without complete collection coverage.
    */
  def bootstrap(
      baseline: AuthorizedBaseline[A],
      subject: Option[RefTo[User]],
      request: SyncBootstrapRequest
  ): SyncBootstrap[A] =
    val principal = baseline.viewer.actor.fold[CachedPrincipal](CachedPrincipal.Anonymous)(user =>
      CachedPrincipal.Admitted(user.id)
    )
    val durableCovers = baseline.covers.copy(
      keys = baseline.covers.keys.filter(key => defs.get(key.entityName).forall(!_.ephemeral)),
      latestExhausted =
        baseline.covers.latestExhausted.filter(entity => defs.get(entity).forall(!_.ephemeral))
    )
    val hasInexactCover = durableCovers.keys.exists {
      case CoveringKey.Latest(entity, _) => !durableCovers.latestExhausted.contains(entity)
      case CoveringKey.ByRef(entity, _, _) => !durableCovers.latestExhausted.contains(entity)
      case CoveringKey.Row(_, _) => false
    }
    val canReuseCache = !hasInexactCover && request.cache.exists(offer =>
      offer.position == baseline.published.position && offer.schemaHash == schemaHash &&
        offer.identity == SyncIdentity.of(subject.map(_.value)) && offer.principal == principal &&
        offer.covers == durableCovers
    )
    if canReuseCache then
      val current = snapshot(baseline)
      SyncBootstrap.ReuseCache(
        current.position,
        current.cursor,
        current.viewer,
        current.covers,
        current.rows.filter((entity, _) => defs.get(entity).exists(_.ephemeral)),
        current.liveResults,
        current.histories
      )
    else SyncBootstrap.FullSnapshot(snapshot(baseline))

  /** Answers `request` from `published` with every watched live query run once. */
  def open(
      published: PublishedState,
      subject: Option[RefTo[User]],
      request: SyncBootstrapRequest
  ): OpenedSession[A] =
    val (opened, incidents) =
      openBaseline(published, subject, request.covers, request.watchedKeys)
    OpenedSession(opened, bootstrap(opened, subject, request), incidents)

  def openSession(
      published: PublishedState,
      subject: Option[RefTo[User]],
      request: SyncBootstrapRequest,
      online: Option[Set[String]]
  ): AuthorizedSessionStep[A] =
    val opened = open(published, subject, request)
    AuthorizedSessionStep(
      opened.baseline,
      List(SyncServerFrame.Bootstrap(opened.bootstrap)) ++
        presenceSnapshot(opened.baseline, online),
      opened.incidents
    )

  private def presenceSnapshot(
      state: AuthorizedBaseline[A],
      online: Option[Set[String]]
  ): List[SyncServerFrame[A]] =
    online.toList.map(ids =>
      SyncServerFrame.PresenceSnapshot(ids.filter(id => state.view.rows.containsId(Ref(id))))
    )

  /** Rebase replaces coverage and watched keys before later publications; duplicates emit no
    * frames.
    */
  def sessionStep(
      state: AuthorizedBaseline[A],
      subject: Option[RefTo[User]],
      input: AuthorizedSessionInput,
      online: Option[Set[String]]
  ): AuthorizedSessionStep[A] = input match
    case AuthorizedSessionInput.Publication(publication) if state.view.includes(publication) =>
      AuthorizedSessionStep(state, Nil, Nil)
    case AuthorizedSessionInput.Publication(publication) =>
      val advanced = advance(state, subject, publication)
      val next = advanced.baseline
      val presence = online.toList.flatMap { online =>
        advanced.change.gained.toList
          .map(_.ref.value)
          .filter(online.contains)
          .map(id =>
            SyncServerFrame.PresenceDelta(id, connected = true)
          ) ++ advanced.change.lost.toList
          .map(key => SyncServerFrame.PresenceDelta(key.ref.value, connected = false))
      }
      AuthorizedSessionStep(
        next,
        List(SyncServerFrame.Update(advanced.delta)) ++ presence,
        advanced.incidents
      )
    case AuthorizedSessionInput.Rebase(generation, published, covers, watchedKeys) =>
      val (next, incidents) = openBaseline(published, subject, covers, watchedKeys)
      AuthorizedSessionStep(
        next,
        List(SyncServerFrame.Rebase(generation, snapshot(next))) ++
          presenceSnapshot(next, online),
        incidents
      )
    case AuthorizedSessionInput.Subscribe(generation, key) =>
      val (next, hydration) = hydrate(state, generation, key)
      AuthorizedSessionStep(
        next,
        hydration.toList.map(SyncServerFrame.Hydration(_)),
        failedSince(state.histories, next.histories)
      )
    case AuthorizedSessionInput.Watch(key) if state.liveQueries.contains(key) =>
      AuthorizedSessionStep(state, Nil, Nil)
    case AuthorizedSessionInput.Watch(key) =>
      val evaluation = evaluate(state.published, subject, key)
      val answer = AuthorizedDelta(
        state.published.position,
        state.published.position,
        DbPatch.empty(state.published.cursor),
        state.viewer,
        CoverState.empty,
        LiveQueryResults(Map(key -> evaluation.subscription.outcome)),
        Nil
      )
      AuthorizedSessionStep(
        state.copy(liveQueries = state.liveQueries.updated(key, evaluation.subscription)),
        List(SyncServerFrame.Update(answer)),
        evaluation.error.toList
      )
    case AuthorizedSessionInput.Unwatch(key) =>
      AuthorizedSessionStep(state.copy(liveQueries = state.liveQueries - key), Nil, Nil)
    case AuthorizedSessionInput.Presence(id, isConnected) =>
      val frames = Option
        .when(online.isDefined && state.view.rows.containsId(Ref(id)))(
          SyncServerFrame.PresenceDelta(id, isConnected)
        )
        .toList
      AuthorizedSessionStep(state, frames, Nil)

  /** Applies one publication. A watched live query runs again when the publication changed an
    * entity its last run read or changed the viewer; each held history becomes what
    * `visibleHistory` answers its reader at the publication; a read failure reaches only a reader
    * who sees the record. The delta carries only changed outcomes and histories.
    */
  def advance(
      baseline: AuthorizedBaseline[A],
      subject: Option[RefTo[User]],
      publication: PublishedCommit
  ): AuthorizedAdvance[A] =
    val (view, change) = baseline.view.advance(publication, subject, policy, defs)
    val viewer = view.viewer
    val next = baseline.copy(view = view)
    val hasViewerChanged = viewer != baseline.viewer
    val isSameState = publication.commit.after eq baseline.published.rows
    val reruns = next.liveQueries.toList.sortBy((key, _) => key).collect {
      case (key, subscription)
          if hasViewerChanged ||
            (!isSameState && subscription.reads.isStaleAgainst(next.published.rows)) =>
        (key, subscription.outcome, evaluate(next.published, subject, key))
    }
    val changed = reruns.collect {
      case (key, previous, evaluation) if evaluation.subscription.outcome != previous =>
        key -> evaluation.subscription.outcome
    }
    val histories = baseline.histories.map((key, held) =>
      key -> advanceHistory(key, held, view.published, publication.commit, hasViewerChanged, viewer)
    )
    val changedHistories = histories.filter((key, held) =>
      !baseline
        .histories(key)
        .answersAlike(canSee(baseline.view.rows, key), held, canSee(view.rows, key))
    )
    AuthorizedAdvance(
      next.copy(
        liveQueries =
          next.liveQueries ++ reruns.map((key, _, evaluation) => key -> evaluation.subscription),
        histories = histories
      ),
      delta(
        baseline.covers,
        baseline.cutoffs,
        publication,
        change.patch,
        viewer,
        LiveQueryResults(changed.toMap),
        records(changedHistories, view.rows)
      ),
      change,
      reruns.flatMap((_, _, evaluation) => evaluation.error) ++
        failedSince(baseline.histories, histories)
    )

  private def delta(
      covers: CoverState,
      cutoffs: Map[EntityName, Instant],
      publication: PublishedCommit,
      patch: DbPatch,
      viewer: AuthorizedViewer[A],
      liveResults: LiveQueryResults,
      histories: List[RecordHistory]
  ): AuthorizedDelta[A] =
    AuthorizedDelta(
      publication.basePosition,
      publication.position,
      filterPartialPatch(patch, publication.commit, covers, cutoffs, defs),
      viewer,
      CoverState.empty,
      liveResults,
      histories
    )

  /** Latest requests replace accumulated windows; other covers allow exact commit deltas. */
  def command(
      current: PublishedState,
      subject: Option[RefTo[User]],
      causal: Commit,
      requestId: ClientReqId,
      effects: List[AwaitedEffectReceipt],
      desired: Set[CoveringKey]
  ): SyncCommandResponse[A] =
    val causalPatch = policy.patchForCommit(subject, causal, defs)
    def receiptFor(context: A): (CommandReceipt, Set[CoveringKey.Slice]) =
      causalReceipt(current, subject, context, causal, requestId, effects, causalPatch)
    causal.publication match
      case Some(PublicationSpan(basePosition, position))
          if position == current.position && effects.isEmpty && !desired.exists {
            case CoveringKey.Latest(_, _) => true
            case _ => false
          } =>
        val context = policy.buildAuthContextFor(subject, current.db)
        val (receipt, outputCovers) = receiptFor(context)
        // Only a Latest cover needs visible rows to be installed.
        val covers = (desired ++ outputCovers)
          .flatMap(normalize)
          .foldLeft(CoverState.empty)(_.add(_, exhausted = false))
        val update = delta(
          covers,
          Map.empty,
          PublishedCommit(basePosition, position, causal),
          causalPatch,
          AuthorizedViewer.resolve(subject, current.db, context),
          LiveQueryResults.empty,
          Nil
        )
        SyncCommandResponse(
          AuthorizedUpdate.Delta(update.copy(supplements = CoverState(outputCovers))),
          receipt
        )
      case _ =>
        val currentBaseline = baseline(current, subject, desired)
        val (receipt, outputCovers) = receiptFor(currentBaseline.viewer.authContext)
        SyncCommandResponse(
          AuthorizedUpdate.Snapshot(snapshot(withCovers(currentBaseline, outputCovers)).held),
          receipt
        )

  def recoveredReceipt(
      current: AuthorizedBaseline[A],
      subject: RefTo[User],
      causal: Commit,
      requestId: ClientReqId,
      effects: List[AwaitedEffectReceipt]
  ): RecoveredCommand.Confirmed =
    val patch = policy.patchForCommit(Some(subject), causal, defs)
    val (receipt, covers) =
      causalReceipt(
        current.published,
        Some(subject),
        current.viewer.authContext,
        causal,
        requestId,
        effects,
        patch
      )
    RecoveredCommand.Confirmed(receipt, covers)

  def withReceiptCoverage(
      baseline: AuthorizedBaseline[A],
      outcomes: List[RecoveredCommand]
  ): AuthorizedBaseline[A] =
    val keys = outcomes.iterator
      .collect { case RecoveredCommand.Confirmed(_, covers) =>
        covers
      }
      .flatten
      .toSet
    withCovers(baseline, keys.filterNot(baseline.covers.covers))

  private def causalReceipt(
      current: PublishedState,
      subject: Option[RefTo[User]],
      context: A,
      causal: Commit,
      requestId: ClientReqId,
      effects: List[AwaitedEffectReceipt],
      causalPatch: DbPatch
  ): (CommandReceipt, Set[CoveringKey.Slice]) =
    val touched = causal.events.flatMap(Projection.changedRows).toSet
    val changed = causalPatch.upserts.toSet.flatMap { case (entity, rows) =>
      rows.keySet.map(RowKey(entity, _))
    }
    val currentlyVisible = policy.visibleKeys(subject, current.db, context, changed, defs)
    val outputRows = causalPatch.upserts.flatMap { case (entity, rows) =>
      val allowed = rows.filter { case (ref, _) =>
        currentlyVisible.contains(RowKey(entity, ref)) &&
        (defs.get(entity).forall(!_.unbounded) || touched.contains(RowKey(entity, ref)))
      }
      Option.when(allowed.nonEmpty)(entity -> allowed)
    }
    // Current-key access cannot authorize historical receipt bytes.
    val receiptRows = policy.filterReadableRows(subject, current.db, outputRows, defs)
    val receipt = CommandReceipt(
      requestId,
      causal.events.head.envelope.txn,
      causalPatch.copy(upserts = receiptRows),
      effects,
      argumentsSettledBy(causal)
    )
    val outputCovers = outputRows.iterator
      .filter((entity, _) => defs.get(entity).exists(_.unbounded))
      .flatMap((entity, rows) =>
        rows.keys.map(ref => CoveringKey.Row(entity, ref): CoveringKey.Row)
      )
      .toSet[CoveringKey.Slice]
    (receipt, outputCovers)

  // An argument that the command did not store may hide another value.
  private def argumentsSettledBy(causal: Commit): Option[ComparedArguments] =
    val stored = causal.events
      .collect {
        case Event.EntityCreated(_, entity, _, data, _) => entity -> data
        case Event.FieldUpdated(_, entity, _, data, _, _) => entity -> data
      }
      .collect { case (entity, data) if defs.get(entity).exists(!_.ephemeral) => data }
    for
      invoked <- causal.events.collectFirst { case event: Event.CommandInvoked => event }
      storedAsSent = invoked.args.collect {
        case (name, value) if stored.exists(_.get(name).contains(value)) => name
      }
      names = (storedAsSent ++ invoked.compared.toList.flatMap(_.names)).toList.distinct.sorted
      if names.nonEmpty
    yield ComparedArguments(causal.cursor, names, invoked.compared.fold(Map.empty)(_.newer))

  private def normalize(key: CoveringKey): Option[CoveringKey.Slice] =
    key.asSlice.filter(slice => defs.get(slice.entityName).exists(_.unbounded)).flatMap {
      case CoveringKey.Latest(_, n) if n <= 0 => None
      case CoveringKey.Latest(entity, n) =>
        Some(CoveringKey.Latest(entity, math.min(n, CoveringKey.MaxLatestWindow)))
      case slice => Some(slice)
    }

private[marcel] object AuthorizedProjection:

  private def records(
      histories: Map[CoveringKey.History, HeldHistory],
      viewerRows: ViewerRows[?]
  ): List[RecordHistory] =
    sorted(histories).map((key, held) => held.answer(key, canSee(viewerRows, key)))

  private def canSee(viewerRows: ViewerRows[?], key: CoveringKey.History): Boolean =
    viewerRows.contains(RowKey(key.entity, key.ref))

  private def sorted(
      histories: Map[CoveringKey.History, HeldHistory]
  ): List[(CoveringKey.History, HeldHistory)] =
    histories.toList.sortBy((key, _) => (key.entity.value, key.ref.value))

  private def failedSince(
      before: Map[CoveringKey.History, HeldHistory],
      after: Map[CoveringKey.History, HeldHistory]
  ): List[HistoryReadError] =
    sorted(after).flatMap((key, held) =>
      held.answerFailure
        .filterNot(_ => before.get(key).exists(_.answerFailure.isDefined))
        .map(HistoryReadError(key, _))
    )

  private final case class LiveEvaluation(
      subscription: LiveSubscription,
      error: Option[LiveQueryError]
  )

  /** `cutoffs` with `cutoff` added for `entity`; several `Latest` windows keep the oldest. */
  private[marcel] def withOldestCutoff(
      cutoffs: Map[EntityName, Instant],
      entity: EntityName,
      cutoff: Instant
  ): Map[EntityName, Instant] =
    cutoffs.updated(entity, cutoffs.get(entity).fold(cutoff)(_ min cutoff))

  /** Authorized rows, exhaustion, and a `Latest` window's cutoff: the epoch once exhausted. */
  private[marcel] def hydrationRows(
      viewerRows: ViewerRows[?],
      key: CoveringKey.Slice
  ): (DbRows, Boolean, Option[Instant]) =
    key match
      case CoveringKey.ByRef(entity, field, ref) =>
        val rows = viewerRows.referencing(entity, field, ref)
        (if rows.isEmpty then Map.empty else Map(entity -> rows), false, None)
      case CoveringKey.Row(entity, ref) =>
        viewerRows.row(RowKey(entity, ref)) match
          case Some(row) => (Map(entity -> Map(ref -> row)), false, None)
          case None => (Map.empty, false, None)
      case CoveringKey.Latest(entity, n) =>
        // One row past the window tells whether it holds every readable row.
        val newest = viewerRows.newest(entity, n + 1)
        val window = newest.take(n)
        val isExhausted = newest.sizeIs <= n
        val cutoff =
          if isExhausted then Instant.EPOCH
          else
            window.lastOption.map { case (_, row) => readCreatedAt(row) }.getOrElse(Instant.EPOCH)
        (
          if window.isEmpty then Map.empty else Map(entity -> window.toMap),
          isExhausted,
          Some(cutoff)
        )

  /** Keeps rows in any installed cover and deletes rows that leave every cover. Deletes use both
    * commit states; an unknown row's delete is kept because it is harmless for an absent row.
    */
  private[marcel] def filterPartialPatch(
      patch: DbPatch,
      commit: Commit,
      covered: CoverState,
      latestCutoffs: Map[EntityName, Instant],
      defs: Map[EntityName, EntityDef[?]]
  ): DbPatch =
    def isPartial(entity: EntityName): Boolean =
      defs.get(entity).exists(_.unbounded)

    val upserts = patch.upserts
      .map { case (entity, rows) =>
        if !isPartial(entity) then entity -> rows
        else
          entity -> rows.filter { case (_, row) =>
            coveredRowMatch(covered, latestCutoffs, entity, row)
          }
      }
      .filter { case (_, rows) => rows.nonEmpty }
    val withExits = patch.upserts.foldLeft(patch.deletes) { case (deletes, (entity, rows)) =>
      val exits = rows.collect {
        case (ref, row)
            if isPartial(entity) && !coveredRowMatch(covered, latestCutoffs, entity, row) &&
              commit.before
                .get(entity)
                .flatMap(_.get(ref))
                .exists(before => coveredRowMatch(covered, latestCutoffs, entity, before)) =>
          ref
      }.toSet
      if exits.isEmpty then deletes
      else deletes.updated(entity, deletes.getOrElse(entity, Set.empty) ++ exits)
    }
    val deletes = withExits
      .map { case (entity, refs) =>
        if !isPartial(entity) then entity -> refs
        else
          entity -> refs.filter { ref =>
            val states =
              List(commit.before, commit.after).flatMap(_.get(entity).flatMap(_.get(ref)))
            states.isEmpty || states
              .exists(row => coveredRowMatch(covered, latestCutoffs, entity, row))
          }
      }
      .filter { case (_, refs) => refs.nonEmpty }
    patch.copy(upserts = upserts, deletes = deletes)

  // Session writes grow Latest windows; added covers cannot narrow cutoffs.
  private def coveredRowMatch(
      covered: CoverState,
      latestCutoffs: Map[EntityName, Instant],
      entity: EntityName,
      row: EntityInstance
  ): Boolean =
    covered.latestExhausted.contains(entity) ||
      latestCutoffs.get(entity).exists(cutoff => readCreatedAt(row) >= cutoff) ||
      covered.keys.exists {
        case CoveringKey.ByRef(e, field, ref) =>
          e == entity &&
          row.get(field).flatMap(_.asString).contains(ref.value)
        case CoveringKey.Latest(_, _) => false
        case CoveringKey.Row(e, ref) =>
          e == entity && row.get("id").flatMap(_.asString).contains(ref.value)
      }
