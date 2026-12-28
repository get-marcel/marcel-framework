package marcel.jobs

import java.time.Instant

import cats.effect.std.{Mutex, Queue, Supervisor}
import cats.effect.{Deferred, Fiber, IO, Ref as CatsRef, Resource}
import fs2.Stream
import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.read.*
import marcel.runtime.*
import marcel.effects.{IdempotentWriteEffect, LocalCompletion}
import marcel.runtime.files.StoredFileUploads
import marcel.runtime.files.StoredFileUploads.Refusal
import marcel.jobs.JobError.formatThrown

import java.util.UUID
import scala.math.Ordering.Implicits.infixOrderingOps
import java.util.concurrent.atomic.AtomicBoolean
import scala.concurrent.duration.*

/** Bounded parallel, durably-leased job dispatcher. Selection is driven by a disposable active-only
  * index; every claim and outcome still compares against the authoritative projected log state
  * under the runtime writer lock.
  *
  * Exact group keys serialize in-process, while distinct keys use up to `parallelism` lanes. Live
  * attempts durably renew their fence; a missed renewal makes the eventual outcome stale rather
  * than resurrecting expired ownership. Provider-idempotent effects re-fire with their stable
  * provider key after lease recovery; at-most-once effects whose prior provider outcome is unknown
  * park for reconciliation instead. Handler and lifecycle-hook reads are tracked against an
  * immutable snapshot; the outcome append validates those entity-map identities under the writer
  * lock before accepting any derived drafts. A conflict re-runs a generic job whole, but only the
  * local phase of a tracked effect: its completion or compensation is recomputed against current
  * state, finally under the writer lock, and its provider call is never repeated.
  */
final class JobWorker[Ports](
    runtime: Runtime[IO, ?, ?, Ports],
    handlers: Map[String, JobHandler[?, Ports, ?]],
    ports: Ports,
    workerId: String = JobWorker.newWorkerId(None),
    leaseMs: Long = JobWorker.DefaultLeaseMs,
    parallelism: Int = JobWorker.DefaultParallelism,
    heartbeatEveryMs: Long = JobWorker.DeriveHeartbeat,
    commitBufferSize: Int = 256,
    longestWait: FiniteDuration = JobWorker.DefaultLongestWait,
    clock: IO[Instant] = WallClock.now,
    sleep: FiniteDuration => IO[Unit] = duration => IO.sleep(duration),
    hooks: JobWorker.Hooks = JobWorker.Hooks.noop,
    drainGate: JobDrainGate = JobDrainGate.unsafe()
):

  require(workerId.trim.nonEmpty, "JobWorker workerId must be non-empty")
  require(leaseMs > 1L, "JobWorker leaseMs must exceed one millisecond")
  require(parallelism > 0, "JobWorker parallelism must be positive")
  require(
    heartbeatEveryMs == JobWorker.DeriveHeartbeat || heartbeatEveryMs > 0L,
    "JobWorker heartbeatEveryMs must be positive when provided"
  )
  require(commitBufferSize > 0, "JobWorker commitBufferSize must be positive")
  require(longestWait > Duration.Zero, "JobWorker longestWait must be positive")

  private val handledTypes = handlers.keySet
  private val storableNow: IO[Instant] = clock.map(EpochMillis.storable)
  private val heartbeatIntervalMs =
    if heartbeatEveryMs == JobWorker.DeriveHeartbeat then math.max(1L, leaseMs / 3L)
    else heartbeatEveryMs
  require(
    heartbeatIntervalMs < leaseMs,
    "JobWorker heartbeatEveryMs must be shorter than leaseMs"
  )
  private final case class WorkerState(
      generation: Long,
      index: Option[JobReadyIndex.State],
      activeGroups: Set[String]
  ):
    def replaceIndex(next: Option[JobReadyIndex.State]): WorkerState =
      copy(generation = generation + 1L, index = next)

  private val workerState =
    CatsRef.unsafe[IO, WorkerState](WorkerState(0L, None, Set.empty))

  // True while the commit-stream subscription that maintains the ready index is live.
  private val isSubscriptionLive = new AtomicBoolean(false)

  private enum InitialClaimResult:
    case Claimed, Stale
    case ActorRejected(message: String)
    case Rejected(rejection: CommandRejectedError)

  runtime.registerWorkerHandlers(handlers)

  def start: Resource[IO, Fiber[IO, Throwable, Unit]] =
    for
      wake <- Resource.eval(Queue.bounded[IO, Unit](1))
      initialized <- Resource.eval(Deferred[IO, Unit])
      supervisor <- Supervisor[IO]
      _ <- drainGate.registerWake(signal(wake))
      _ <- Resource.make(
        watchSubscription(wake, initialized)
          .handleErrorWith(recoverCommitStream(wake, initialized, _))
          .start
      )(_.cancel)
      _ <- Resource.eval(initialized.get)
      consumer <- Resource.make(consumeLoop(wake, supervisor).start)(_.cancel)
    yield consumer

  def tick: IO[Option[RefTo[TrackedJob]]] =
    tickOutcome.map:
      case JobWorker.TickOutcome.Ran(job, _) => Some(job.id)
      case _ => None

  /** [[tick]], keeping what the pass did. The commits are the unfiltered in-memory ones, so a
    * hand-driven caller sees ephemeral-entity events the durable store never holds.
    */
  private[marcel] def tickOutcome: IO[JobWorker.TickOutcome] =
    for
      _ <- ensureIndex
      now <- storableNow
      out <- IO.uncancelable { poll =>
        reserve(now).flatMap {
          case None => IO.pure(JobWorker.TickOutcome.NothingDue)
          case Some(row) =>
            CatsRef.of[IO, List[Commit]](Nil).flatMap { appendedCommits =>
              poll(dispatch(row, now, commit => appendedCommits.update(_ :+ commit)))
                .flatMap(won =>
                  appendedCommits.get.map(commits =>
                    if won then JobWorker.TickOutcome.Ran(row, commits)
                    else JobWorker.TickOutcome.ClaimLost(row)
                  )
                )
                .guarantee(releaseGroup(row.groupKey, None))
            }
        }
      }
    yield out

  /** Would [[tick]] have a job to dispatch right now? Reserves no group, claims no lease and runs
    * no handler, and ignores the drain gate and parallelism cap — neither binds a hand-driven
    * worker, which has the default open gate and ticks sequentially.
    */
  private[marcel] def hasDueJob: IO[Boolean] =
    for
      _ <- ensureIndex
      now <- storableNow
      selected <- workerState.modify { current =>
        current.index match
          case None => (current, None)
          case Some(index) =>
            val (promoted, selectable) = index.select(now, current.activeGroups)
            (current.replaceIndex(Some(promoted)), selectable)
      }
    yield selected.isDefined

  private[marcel] def queueMetrics: IO[JobReadyIndex.Metrics] =
    workerState.get.map(
      _.index.fold(JobReadyIndex.Metrics(0L, 0L, 0L))(_.metrics)
    )

  private[marcel] def activeLaneCount: IO[Int] = workerState.get.map(_.activeGroups.size)

  /** The index is current only while the commit-stream subscription maintains it; a hand-driven
    * worker has nothing applying commits between ticks, so it rebuilds before every selection.
    */
  private def ensureIndex: IO[Unit] = workerState.get.map(_.index).flatMap {
    case Some(_) if isSubscriptionLive.get() => IO.unit
    case _ => resyncIndex
  }

  private def resyncIndex: IO[Unit] =
    for
      observedGeneration <- workerState.get.map(_.generation)
      (active, cursor, bootRowsDecoded) <- runtime.activeJobsSnapshot
      replacement = JobReadyIndex.fromActiveSnapshot(active, cursor, handledTypes, bootRowsDecoded)
      _ <- hooks.afterResyncSnapshot
      installed <- workerState.modify { current =>
        if current.generation == observedGeneration then
          (current.replaceIndex(Some(replacement)), true)
        else (current, false)
      }
      // Snapshot IO is intentionally outside the atomic Ref update. If a streamed commit, local
      // selection, reservation, or invalidation won that race, never overwrite it. Retry from the
      // now-current active cache: the watcher may already have consumed the racing commit.
      _ <- if installed then IO.unit else IO.defer(resyncIndex)
    yield ()

  /** Selection and the group/capacity reservation are one atomic state transition. */
  private def reserve(now: Instant): IO[Option[TrackedJob]] =
    drainGate.tryEnter.flatMap {
      case false => IO.pure(None)
      case true =>
        workerState
          .modify { current =>
            if current.activeGroups.size >= parallelism then (current, None)
            else
              current.index match
                case None => (current, None)
                case Some(index) =>
                  val (next, selected) = index.select(now, current.activeGroups)
                  val indexed = current.replaceIndex(Some(next))
                  selected match
                    case None => (indexed, None)
                    case Some(job) =>
                      (
                        indexed.copy(activeGroups = current.activeGroups + job.groupKey),
                        Some(job)
                      )
          }
          .flatTap {
            case Some(_) => IO.unit
            case None => drainGate.leave
          }
    }

  private def releaseGroup(groupKey: String, wake: Option[Queue[IO, Unit]]): IO[Unit] =
    workerState.update(current => current.copy(activeGroups = current.activeGroups - groupKey)) *>
      drainGate.leave *> wake.fold(IO.unit)(signal)

  private def applyCommit(commit: Commit, wake: Queue[IO, Unit]): IO[Unit] =
    hooks.beforeCommitApply *> workerState
      .modify {
        case current @ WorkerState(_, Some(index), _) =>
          index.applyCommit(commit, handledTypes) match
            case Left(error) => (current, Left(new RuntimeException(error)))
            case Right(next) => (current.replaceIndex(Some(next)), Right(()))
        // Even without an installed index, consuming a commit advances the generation. A racing
        // resync must retry its older snapshot because this stream item will not be delivered again.
        case current => (current.replaceIndex(None), Right(()))
      }
      .flatMap(IO.fromEither) *> hooks.afterCommitApplied(commit) *> signal(wake)

  private def signal(wake: Queue[IO, Unit]): IO[Unit] = wake.tryOffer(()).void

  private def watch(commits: Stream[IO, Commit], wake: Queue[IO, Unit]): IO[Unit] =
    commits.evalMap(applyCommit(_, wake)).compile.drain *>
      IO.raiseError(new IllegalStateException("job worker commit stream ended"))

  /** Acquire the subscription before rebuilding the snapshot, and release that exact subscription
    * if applying it fails. The cursor guards make the snapshot/stream overlap idempotent.
    */
  private def watchSubscription(wake: Queue[IO, Unit], initialized: Deferred[IO, Unit]): IO[Unit] =
    runtime.subscribe(maxQueued = commitBufferSize).use { commits =>
      (IO(isSubscriptionLive.set(true)) *> resyncIndex *> signal(wake) *>
        initialized.complete(()).void *> watch(commits, wake))
        .guarantee(IO(isSubscriptionLive.set(false)))
    }

  /** A bounded recovery loop. Each cycle subscribes first, then replaces the ready index from the
    * runtime's active-only durable cache, so commits during recovery are replayed from the new
    * subscription and terminal history is never rescanned.
    */
  private def recoverCommitStream(
      wake: Queue[IO, Unit],
      initialized: Deferred[IO, Unit],
      cause: Throwable
  ): IO[Unit] =
    IO.println(s"[marcel] job worker commit stream restarting: ${formatThrown(cause)}") *>
      IO.sleep(100.millis) *>
      watchSubscription(wake, initialized).handleErrorWith(
        recoverCommitStream(wake, initialized, _)
      )

  private def launchReady(
      wake: Queue[IO, Unit],
      supervisor: Supervisor[IO]
  ): IO[Boolean] =
    workerState.get.map(_.activeGroups.size < parallelism).flatMap {
      case false => IO.pure(false)
      case true =>
        ensureIndex *> storableNow.flatMap { now =>
          IO.uncancelable { _ =>
            reserve(now).flatMap {
              case None => IO.pure(false)
              case Some(job) =>
                supervisor
                  .supervise(
                    dispatch(job, now).attempt
                      .flatMap {
                        case Left(err) =>
                          IO.println(
                            s"[marcel] job worker dispatch failed: ${formatThrown(err)}"
                          )
                        case Right(_) => IO.unit
                      }
                      .guarantee(releaseGroup(job.groupKey, Some(wake)))
                  )
                  .as(true)
            }
          }
        }
    }

  private def fillAvailable(wake: Queue[IO, Unit], supervisor: Supervisor[IO]): IO[Unit] =
    launchReady(wake, supervisor).flatMap {
      case true => IO.defer(fillAvailable(wake, supervisor))
      case false => IO.unit
    }

  private def consumeLoop(wake: Queue[IO, Unit], supervisor: Supervisor[IO]): IO[Unit] =
    fillAvailable(wake, supervisor).attempt.flatMap {
      case Left(err) =>
        IO.println(s"[marcel] job worker coordinator failed: ${formatThrown(err)}") *>
          IO.sleep(100.millis)
      case Right(_) =>
        workerState.get.flatMap { current =>
          if current.activeGroups.size >= parallelism then wake.take
          else
            for
              now <- storableNow
              indexDue = current.index.flatMap(_.nextDueAt)
              admissionDue <- drainGate.nextAdmissionAt
              nextDue = (indexDue.toList ++ admissionDue.toList).minOption
              _ <- nextDue match
                case Some(at) =>
                  IO.race(
                    wake.take,
                    IO.sleep(JobScheduling.waitBefore(at, now, longestWait))
                  ).void
                case None => wake.take
            yield ()
        }
    } *> IO.defer(consumeLoop(wake, supervisor))

  private def leaseFrom(start: Instant): Instant = EpochMillis.plusSaturating(start, leaseMs.millis)

  // The commit is durable; a cache failure must never cause a second write.
  private def refreshIndexAfter(commit: Commit): IO[Unit] =
    refreshIndex(commit).attempt.flatMap {
      case Right(_) => IO.unit
      case Left(error) =>
        IO.println(
          s"[marcel] job ready-index refresh failed after durable append; resyncing: " +
            formatThrown(error)
        ) *> workerState.update(_.replaceIndex(None))
    }

  private def refreshIndex(commit: Commit): IO[Unit] =
    hooks.beforeIndexRefresh *> runtime.activeJobsSnapshot.flatMap {
      // An older commit's index could overwrite rows the subscriber advanced.
      case (_, activeCursor, _) if activeCursor != commit.cursor =>
        workerState.update(_.replaceIndex(None))
      case _ =>
        workerState
          .modify {
            case current @ WorkerState(_, Some(index), _) =>
              index.applyDirectCommit(commit, handledTypes) match
                case Left(error) => (current, Left(new RuntimeException(error)))
                case Right(next) => (current.replaceIndex(Some(next)), Right(()))
            case current => (current.replaceIndex(None), Right(()))
          }
          .flatMap(IO.fromEither)
    }

  private def dispatch(
      job: TrackedJob,
      attemptedAt: Instant,
      recordCommit: Commit => IO[Unit] = _ => IO.unit
  ): IO[Boolean] =
    val initialLeaseUntil = leaseFrom(attemptedAt)
    val append =
      new InternalAppend(
        runtime,
        storableNow,
        commit => recordCommit(commit) *> refreshIndexAfter(commit)
      )
    for
      lifecycleMutex <- Mutex[IO]
      liveLease <- CatsRef.of[IO, Instant](initialLeaseUntil)
      attempt = new OwnedJobAttempt(
        job,
        job.attempts.size + 1,
        attemptedAt,
        workerId,
        liveLease,
        lifecycleMutex,
        append,
        resyncIndex
      )
      won <- StoredFileUploads.Ledger.scoped(runtime.uploadsInFlight, runtime.fileFields)(uploads =>
        dispatchAttempt(
          attempt,
          initialLeaseUntil,
          append,
          new EffectSettlement(
            runtime,
            append,
            storableNow,
            EffectSettlement.Seams(
              beforeAppend = hooks.beforeOutcomeAppend,
              beforeKnownSuccessFallback = hooks.beforeKnownProviderSuccessFallback
            )
          ),
          uploads
        )
      )
    yield won

  private def dispatchAttempt(
      attempt: OwnedJobAttempt,
      leaseUntil: Instant,
      append: InternalAppend,
      settlement: EffectSettlement,
      uploads: StoredFileUploads.Ledger
  ): IO[Boolean] =
    val job = attempt.job
    val attemptNumber = attempt.attemptNumber
    val attemptedAt = attempt.attemptedAt
    val handlerAny = handlers(job.jobType)
    val handler = handlerAny.asInstanceOf[JobHandler[Any, Ports, Any]]
    val ctx = JobCtx(job.id, attemptNumber, attemptedAt, job.principal, job.idempotencyKey)
    val effectJob = EffectJob.of(job)
    // Invocation-local evidence that this tick won the compare-and-append. Reading the final row
    // is insufficient: a concurrent losing tick can observe the winner's identical attempt.
    val claimWon = new AtomicBoolean(false)

    val attemptedDraft: EventDraft.JobAttempted =
      EventDraft.JobAttempted(
        trackedJobId = job.id,
        attemptNumber = attemptNumber,
        workerId = Some(workerId),
        startedAt = attemptedAt,
        leaseUntil = Some(leaseUntil)
      )

    def claimStillAvailable(raw: RawDb, now: Instant): Boolean =
      now < leaseUntil && attempt.currentJob(raw).contains(job) &&
        JobReadyIndex.dueAt(job).exists(_ <= now)

    /** The initial claim is the final authority boundary before app or provider code runs. Actor
      * validity is evaluated only after every ordinary admission fence passes, so a stale
      * selection/read snapshot remains stale rather than being converted into an actor failure.
      */
    def appendInitialClaim(
        drafts: List[EventDraft],
        principal: JobPrincipal,
        readFence: TrackingDb
    ): IO[InitialClaimResult] =
      append
        .when[InitialClaimResult, Unit](
          (db, now) =>
            drainGate.claimsAllowed(now).map { claimsAllowed =>
              val eligible =
                claimsAllowed && claimStillAvailable(db.rawDb, now) &&
                  !readFence.isStaleAgainst(db.rawDb)
              if !eligible then Left(InitialClaimResult.Stale)
              else
                Runtime
                  .asyncActorValidation(job.principal, db)
                  .left
                  .map(InitialClaimResult.ActorRejected(_))
                  .map(_ => drafts -> ())
            },
          causation = None,
          principal = principal
        )
        .flatMap {
          case Right(PreparedAppend(_, Right(_))) =>
            IO(claimWon.set(true)).as(InitialClaimResult.Claimed)
          case Right(PreparedAppend(_, Left(rejected))) =>
            IO.pure(InitialClaimResult.Rejected(rejected))
          case Left(InitialClaimResult.Stale) => resyncIndex.as(InitialClaimResult.Stale)
          case Left(notClaimed) => IO.pure(notClaimed)
        }

    def heartbeatLoop: IO[Unit] =
      sleep(heartbeatIntervalMs.millis) *> attempt.renew(leaseFrom).attempt.flatMap {
        case Right(true) => IO.defer(heartbeatLoop)
        case Right(false) => IO.unit
        case Left(error) =>
          IO.println(
            s"[marcel] job lease renewal failed; poisoning writes until restart: " +
              s"job=${job.id.value} attempt=$attemptNumber ${formatThrown(error)}"
          ) *> IO.raiseError(error)
      }

    def effectivePrincipal(db: TypedDb[Any]): JobPrincipal =
      if handler.preservesPersistedSystemScope then job.principal
      else job.principal.narrowedTo(handler.systemWriteScopeFromJson(job.payload, db))

    def permanentFromThrowable(t: Throwable): JobError.Permanent =
      JobError.Permanent(formatThrown(t), Some(t))

    def permanentFromRejection(rejected: CommandRejectedError): JobError.Permanent =
      JobError.Permanent(JobError.rejectionReason(rejected), Some(rejected))

    def writeFailedOnly(
        error: JobError,
        finishedAt: Instant,
        retryAt: Option[Instant]
    ): IO[Boolean] =
      attempt.appendLifecycle(
        List(
          EventDraft.JobFailed(
            job.id,
            attemptNumber,
            error.message,
            finishedAt,
            retryAt
          )
        ),
        JobPrincipal.unprivilegedSystem
      )

    // Read untracked so settlement, not the handler's fence, compares this row.
    def ownedEffect(tracking: TrackingDb): IO[ExpectedEffect] =
      IO.defer {
        val raw = TrackingDb.untracked(tracking.rawDb)
        effectJob.flatMap(carried => Carrier.effectRow(raw, carried.effect)) match
          case Some(row) => IO.pure(ExpectedEffect.of(raw, row))
          case None =>
            IO.raiseError(
              new IllegalStateException(s"job ${job.id.value} has no tracked effect to settle")
            )
      }

    def recordLocalFailureIncident(localFailure: LocalFailure): IO[Unit] =
      recordKnownSuccessIncident(localFailure.reason, localFailure.at)

    def recordKnownSuccessIncident(message: String, finishedAt: Instant): IO[Unit] =
      runtime.state.flatMap { rawDb =>
        IO(
          runtime.incidents.record(
            kind = "effect-local-completion",
            name = incidentName(job, effectJob, rawDb),
            message = message,
            at = finishedAt
          )
        )
      }

    def recordPreInvocationIncident(detail: String, at: Instant): IO[Unit] =
      runtime.state.flatMap { current =>
        IO(
          runtime.incidents.record(
            kind = "job",
            name = incidentName(job, effectJob, current),
            message = "The job stopped before it ran, and related framework work could not be " +
              "settled automatically.",
            detail = Some(s"job=${job.id.value} jobType=${job.jobType}; $detail"),
            at = at
          )
        )
      }

    def settleUninvoked(
        failure: PreInvocationFailure,
        tracking: TrackingDb,
        mandatoryStarted: List[EventDraft]
    ): IO[Unit] =
      storableNow.flatMap { finishedAt =>
        val jobFailed: EventDraft.JobFailed =
          EventDraft.JobFailed(job.id, attemptNumber, failure.error.message, finishedAt, None)
        def isActorRejected(db: TypedDb[Any]): Boolean =
          Runtime.asyncActorValidation(job.principal, db).isLeft
        val isFailureCurrent: TypedDb[Any] => Boolean = failure match
          case _: PreInvocationFailure.ActorRejected => isActorRejected
          case _: PreInvocationFailure.Unrunnable => db => !isActorRejected(db)
        val admits = (db: TypedDb[Any], now: Instant) =>
          drainGate
            .claimsAllowed(now)
            .map(
              _ && claimStillAvailable(db.rawDb, now) && !tracking.isStaleAgainst(db.rawDb) &&
                isFailureCurrent(db)
            )
        def claimWith(drafts: List[EventDraft]): IO[Unit] =
          append
            .when[Unit, Unit](
              (db, now) =>
                admits(db, now).map(Either.cond(_, (attemptedDraft :: drafts) -> (), ())),
              causation = None,
              principal = JobPrincipal.unprivilegedSystem
            )
            .flatMap {
              case Left(_) => resyncIndex
              case Right(PreparedAppend(_, Right(_))) => IO(claimWon.set(true))
              case Right(PreparedAppend(_, Left(rejected))) => IO.raiseError(rejected)
            }
        val settled: IO[Either[String, UninvokedSettlement]] =
          IO.blocking(
            handler.uninvokedSettlementFromJson(job.payload, ctx, failure, finishedAt, tracking.db)
          ).attempt
            .map {
              case Left(thrown) => Left(s"threw: ${formatThrown(thrown)}")
              case Right(Left(error)) => Left(s"failed: ${error.message}")
              case Right(Right(settlement)) => Right(settlement)
            }
        if mandatoryStarted.nonEmpty then claimWith(mandatoryStarted)
        else
          settled.flatMap {
            case Right(UninvokedSettlement.Bookkeeping(drafts)) =>
              claimWith(Carrier.closingJob(drafts, job.id, jobFailed))
            case Right(UninvokedSettlement.Outcome(outcome)) =>
              ownedEffect(tracking)
                .flatMap(
                  settlement.settleUninvoked(
                    outcome,
                    failure.skippedHookReason,
                    _,
                    UninvokedStart(attemptedDraft, jobFailed, admits)
                  )
                )
                .flatMap {
                  case Settlement.Settled(localFailure) =>
                    IO(claimWon.set(true)) *> localFailure.fold(IO.unit)(recordLocalFailureIncident)
                  case Settlement.Unsettled | Settlement.Stale => resyncIndex
                  case Settlement.Refused(localFailure, rejection) =>
                    recordPreInvocationIncident(localFailure.reason, finishedAt) *>
                      IO.raiseError(rejection)
                  case Settlement.Ambiguous(localFailure, cause) =>
                    recordPreInvocationIncident(localFailure.reason, finishedAt) *>
                      IO.raiseError(cause)
                }
            case Left(problem) =>
              claimWith(List(jobFailed)).flatMap(_ =>
                IO(claimWon.get()).flatMap(
                  if _ then
                    recordPreInvocationIncident(s"pre-invocation bookkeeping $problem", finishedAt)
                  else IO.unit
                )
              )
          }
      }

    def settleActorRejected(message: String): IO[Unit] =
      runtime.currentDb.flatMap(before =>
        settleUninvoked(PreInvocationFailure.ActorRejected(message), new TrackingDb(before), Nil)
      )

    val writeStarted: IO[Either[JobError, Unit]] =
      runtime.currentDb.flatMap { before =>
        val tracking = new TrackingDb(before)
        IO.blocking(handler.startedDraftsFromJson(job.payload, ctx, tracking.db))
          .attempt
          .map {
            case Left(t) => Left(permanentFromThrowable(t))
            case Right(Left(error)) => Left(error)
            case Right(Right(startedDrafts)) => Right(startedDrafts)
          }
          .flatMap {
            case Right(startedDrafts) =>
              IO.blocking(effectivePrincipal(tracking.db))
                .flatMap { principal =>
                  appendInitialClaim(
                    attemptedDraft :: startedDrafts,
                    principal = principal,
                    readFence = tracking
                  )
                }
                .flatMap {
                  case InitialClaimResult.Stale =>
                    IO.pure(Left(JobError.Permanent("job claim became stale")))
                  case InitialClaimResult.ActorRejected(message) =>
                    settleActorRejected(message).as(Left(JobError.Permanent(message)))
                  case InitialClaimResult.Claimed => IO.pure(Right(()))
                  case InitialClaimResult.Rejected(rejected) =>
                    val error = permanentFromRejection(rejected)
                    IO.blocking(handler.mandatoryStartedDrafts(startedDrafts, ctx))
                      .attempt
                      .flatMap(mandatory =>
                        settleUninvoked(
                          PreInvocationFailure.Unrunnable(error),
                          tracking,
                          mandatory.getOrElse(Nil)
                        )
                      )
                      .as(Left(error))
                }
            case Left(error) =>
              settleUninvoked(PreInvocationFailure.Unrunnable(error), tracking, Nil).as(Left(error))
          }
      }

    val writeAttempted: IO[Either[JobError, Unit]] =
      runtime.validateAsyncActor(job.principal).flatMap {
        case Right(_) => hooks.afterActorPrecheck *> writeStarted
        case Left(message) =>
          settleActorRejected(message).as(Left(JobError.Permanent(message)))
      }

    val invokeHandler: IO[(JobRun, TrackingDb)] =
      runtime.currentDb.flatMap { before =>
        val tracking = new TrackingDb(before)
        // Selecting the carrier's persisted prepared payload is framework bookkeeping, not an app
        // read. Keep it outside the tracked view so this attempt's own lease heartbeat remains an
        // equivalent state change. If app code explicitly reads TrackedJob, the ordinary read fence
        // still records it and no heartbeat exemption is granted.
        val tracked = attempt.currentJob(TrackingDb.untracked(tracking.rawDb)).getOrElse(job)
        IO.blocking {
          // Lease recovery re-runs jobs; grant only idempotent writes.
          given IdempotentWriteEffect = IdempotentWriteEffect(Some(job.idempotencyKey))
          def run = handler.handleTrackedFromJson(tracked, ctx, ports, tracking.db)
          if effectJob.isDefined then run
          else
            uploads
              .evaluate(run) {
                case JobRun.WholeJob(result) => result.fold(_.events, identity)
                case JobRun.ProviderPhase(_) | JobRun.Reconciliation(_) => Nil
              }
              .fold(
                refusal => JobRun.WholeJob(Left(permanentFromRejection(refusal.toRejection))),
                identity
              )
        }.map(_ -> tracking)
      }

    final case class PreparedFailure[A](bookkeeping: A, failure: Option[String])

    def failureBookkeeping[A](
        overridden: Option[Either[JobError, A]],
        computed: IO[Either[JobError, A]],
        mandatory: IO[Either[JobError, A]]
    ): IO[PreparedFailure[A]] =
      val prepared = overridden match
        case Some(result) => IO.pure(result)
        case None => hooks.beforeFailureBookkeeping *> computed
      prepared.attempt.flatMap {
        case Right(Right(bookkeeping)) => IO.pure(PreparedFailure(bookkeeping, None))
        case failed =>
          val reason = failed match
            case Right(Left(problem)) =>
              s"effect failure bookkeeping failed: ${problem.message}"
            case Left(problem) =>
              s"effect failure bookkeeping threw: ${formatThrown(problem)}"
            case _ => "effect failure bookkeeping failed"
          mandatory.attempt
            .flatMap {
              case Right(Right(bookkeeping)) => IO.pure(PreparedFailure(bookkeeping, Some(reason)))
              case Right(Left(problem)) =>
                IO.raiseError(
                  new IllegalStateException(
                    s"$reason; mandatory lifecycle fallback failed: ${problem.message}"
                  )
                )
              case Left(problem) =>
                IO.raiseError(
                  new IllegalStateException(
                    s"$reason; mandatory lifecycle fallback threw: ${formatThrown(problem)}",
                    problem
                  )
                )
            }
      }

    def failureDrafts(
        error: JobError,
        finishedAt: Instant,
        retryAt: Option[Instant],
        db: TypedDb[Any]
    ): IO[PreparedFailure[List[EventDraft]]] =
      failureBookkeeping(
        hooks.failureBookkeepingOverride.map(Left(_)),
        IO.blocking(
          handler.failedDraftsFromJson(job.payload, ctx, error, finishedAt, retryAt, db)
        ),
        IO.pure(Right(Nil))
      )

    val producedHere = attempt.carrierAttempt

    def effectFailure(
        error: JobError,
        finishedAt: Instant,
        retryAt: Option[Instant],
        db: TypedDb[Any]
    ): IO[EffectOutcome.Failed] =
      val closing = IO.blocking(
        handler.providerFailureClosingFromJson(job.payload, ctx, error, finishedAt, retryAt, db)
      )
      for
        prepared <- failureBookkeeping(
          hooks.failureBookkeepingOverride.map(Left(_)),
          closing,
          closing
        )
        failure <- IO(
          EffectOutcome.Failed(
            prepared.bookkeeping,
            error.message,
            finishedAt,
            prepared.failure,
            producedHere
          )
        )
      yield failure

    def terminalHook(
        run: => Either[JobError, List[EventDraft]]
    ): IO[Either[JobError, List[EventDraft]]] =
      hooks.terminalBookkeepingOverride match
        case Some(result) => IO.pure(result)
        case None => hooks.beforeTerminalBookkeeping *> IO.blocking(run)

    val readConflictMessage =
      "async state changed after this attempt read it; retrying against current state"

    def writeReadConflictRetry(finishedAt: Instant): IO[Boolean] =
      writeFailedOnly(
        JobError.Retryable(readConflictMessage),
        finishedAt,
        retryAt = Some(finishedAt)
      )

    def writeJobFailure(
        error: JobError,
        finishedAt: Instant,
        retryAt: Option[Instant],
        tracking: TrackingDb
    ): IO[Unit] =
      val jobFailed = EventDraft.JobFailed(
        job.id,
        attemptNumber,
        error.message,
        finishedAt,
        retryAt
      )
      for
        failurePrepared <- failureDrafts(error, finishedAt, retryAt, tracking.db)
        terminalDrafts <-
          if retryAt.isDefined then IO.pure(Nil)
          else
            JobError
              .terminalHookResult(
                terminalHook(
                  handler.terminalFailureDraftsFromJson(
                    job.payload,
                    ctx,
                    error,
                    finishedAt,
                    tracking.db
                  )
                )
              )
              .map(_.getOrElse(Nil))
        appAuthored = terminalDrafts ++ error.events
        principal <- IO.blocking(effectivePrincipal(tracking.db))
        _ <- hooks.beforeOutcomeAppend
        attempted <- attempt.appendFenced(
          jobFailed :: (failurePrepared.bookkeeping ++ appAuthored),
          (),
          principal,
          tracking
        )
        didSettleAsRequested <- attempted match
          case GuardedAppend.Appended(_) => IO.pure(true)
          case GuardedAppend.GuardLost => IO.pure(false)
          case GuardedAppend.NotPrepared(ReadConflict) =>
            writeReadConflictRetry(finishedAt).as(false)
          case GuardedAppend.Rejected(_, _) if appAuthored.nonEmpty =>
            attempt.appendLifecycle(
              jobFailed :: failurePrepared.bookkeeping,
              JobPrincipal.unprivilegedSystem
            )
          case GuardedAppend.Rejected(_, _) => writeFailedOnly(error, finishedAt, retryAt)
        _ <- recordTerminalIncident(didSettleAsRequested, error, finishedAt, retryAt)
      yield ()

    def recordSettlement(
        settled: Settlement,
        failedSettlementIncident: Option[String]
    )(
        whenDurable: Option[LocalFailure] => IO[Unit]
    ): IO[Unit] =
      def raiseAfterIncident(localFailure: LocalFailure, cause: Throwable): IO[Unit] =
        failedSettlementIncident.fold(IO.unit)(prefix =>
          recordKnownSuccessIncident(prefix + formatThrown(cause), localFailure.at)
        ) *> IO.raiseError(cause)
      settled match
        case Settlement.Settled(localFailure) =>
          whenDurable(localFailure) *> localFailure.fold(IO.unit)(recordLocalFailureIncident)
        case Settlement.Unsettled => IO.unit
        case Settlement.Stale => storableNow.flatMap(writeReadConflictRetry).void
        case Settlement.Refused(localFailure, rejection) =>
          raiseAfterIncident(localFailure, rejection)
        case Settlement.Ambiguous(localFailure, cause) => raiseAfterIncident(localFailure, cause)

    def writeEffectFailure(
        error: JobError,
        finishedAt: Instant,
        retryAt: Option[Instant],
        tracking: TrackingDb
    ): IO[Unit] =
      for
        failure <- effectFailure(error, finishedAt, retryAt, tracking.db)
        expected <- ownedEffect(tracking)
        principal <- IO.blocking(effectivePrincipal(tracking.db))
        settled <- settlement.settleFailed(
          failure,
          db => terminalHook(handler.closingHookFromJson(job.payload, ctx, failure.closing, db)),
          error.events,
          expected,
          EffectSettlement.Owner(attempt),
          principal
        )
        _ <- recordSettlement(settled, None)(_ =>
          failure.closing match
            case _: EffectOutcome.Failed.Closing.Reconcile => IO.unit
            case _: (EffectOutcome.Failed.Closing.Retry | EffectOutcome.Failed.Closing.Terminal |
                  EffectOutcome.Failed.Closing.Park | EffectOutcome.Failed.Closing.Found) =>
              recordTerminalIncident(true, error, finishedAt, retryAt)
        )
      yield ()

    def soleSuccess(
        successDrafts: List[EventDraft],
        finishedAt: Instant
    ): IO[EffectOutcome.Succeeded] =
      successDrafts match
        case List(success: EventDraft.EffectAttemptSucceeded) if success.carrierClose.isEmpty =>
          IO.pure(
            EffectOutcome.Succeeded(
              success.trackedEffectId,
              success.attemptNumber,
              finishedAt,
              producedHere
            )
          )
        case _ =>
          IO.raiseError(
            new IllegalStateException(
              s"expected exactly one EffectAttemptSucceeded, got: $successDrafts"
            )
          )

    def settleKnownSuccessFromTrackedAttempt(
        reason: String,
        finishedAt: Instant,
        tracking: TrackingDb
    ): IO[Unit] =
      IO.defer {
        val success = for
          carried <- effectJob
          effect <- Carrier.effectRow(tracking.rawDb, carried.effect)
          last <- effect.attempts.lastOption
        yield EffectOutcome.Succeeded(effect.id, last.attemptNumber, finishedAt, producedHere)

        success match
          case None =>
            IO.raiseError(
              new IllegalStateException(
                s"known provider success has no effect attempt to settle: " +
                  s"job=${job.id.value} attempt=$attemptNumber"
              )
            )
          case Some(success) =>
            ownedEffect(tracking)
              .flatMap(
                settlement
                  .settleOutcomeOnly(success, reason, _, Some(EffectSettlement.Owner(attempt)))
              )
              .flatMap(recordSettlement(_, None)(_ => IO.unit))
      }

    // An append error may hide a durable commit; never write a second outcome.
    def writeKnownProviderSuccess(
        local: LocalCompletion,
        finishedAt: Instant,
        tracking: TrackingDb
    ): IO[Unit] =
      successBookkeeping(finishedAt, tracking.db).flatMap {
        case Left(error) =>
          settleKnownSuccessFromTrackedAttempt(
            s"provider succeeded; framework success bookkeeping failed: ${error.message}",
            finishedAt,
            tracking
          )
        case Right(successDrafts) =>
          soleSuccess(successDrafts, finishedAt)
            .product(ownedEffect(tracking))
            .flatMap { (success, expected) =>
              settlement.settleSucceeded(
                success,
                local.drafts,
                expected,
                Some(EffectSettlement.Owner(attempt)),
                hooks.beforeKnownProviderSuccessAppend *>
                  IO.blocking(effectivePrincipal(tracking.db))
              )
            }
            .flatMap(
              recordSettlement(_, Some("provider succeeded; framework-only settlement failed: ")) {
                case None =>
                  hooks.afterKnownProviderSuccessAppend.attempt.flatMap {
                    case Right(_) => IO.unit
                    case Left(error) =>
                      recordKnownSuccessIncident(
                        s"provider success settled; post-append acknowledgement hook failed: " +
                          formatThrown(error),
                        finishedAt
                      )
                  }
                case Some(_) => IO.unit
              }
            )
      }

    def writeProviderSuccessWithLocalFailure(
        error: JobError.ProviderSucceededLocalFailure,
        finishedAt: Instant,
        tracking: TrackingDb
    ): IO[Unit] =
      IO.blocking(
        handler.succeededDraftsFromJson(
          job.payload,
          ctx,
          finishedAt,
          tracking.db
        )
      ).attempt
        .flatMap {
          case Right(Right(successDrafts)) =>
            soleSuccess(successDrafts, finishedAt).product(ownedEffect(tracking)).flatMap {
              (success, expected) =>
                hooks.beforeOutcomeAppend *>
                  settlement
                    .settleOutcomeOnly(
                      success,
                      error.message,
                      expected,
                      Some(EffectSettlement.Owner(attempt))
                    )
                    .flatMap(
                      recordSettlement(
                        _,
                        Some("provider succeeded; local-failure settlement failed: ")
                      )(_ => IO.unit)
                    )
            }
          case Right(Left(bookkeepingError)) =>
            settleKnownSuccessFromTrackedAttempt(
              s"provider succeeded; framework success bookkeeping failed: " +
                bookkeepingError.message,
              finishedAt,
              tracking
            )
          case Left(bookkeepingError) =>
            settleKnownSuccessFromTrackedAttempt(
              s"provider succeeded; framework success bookkeeping threw: " +
                formatThrown(bookkeepingError),
              finishedAt,
              tracking
            )
        }

    def recordTerminalIncident(
        isOutcomeDurable: Boolean,
        error: JobError,
        finishedAt: Instant,
        retryAt: Option[Instant]
    ): IO[Unit] =
      if isOutcomeDurable && retryAt.isEmpty then
        runtime.state.flatMap { rawDb =>
          IO(
            runtime.incidents.record(
              kind = "job",
              name = incidentName(job, effectJob, rawDb),
              message = error.message,
              at = finishedAt
            )
          )
        }
      else IO.unit

    def successBookkeeping(
        finishedAt: Instant,
        db: TypedDb[Any]
    ): IO[Either[JobError, List[EventDraft]]] =
      val bookkeeping = hooks.successBookkeepingOverride match
        case Some(result) => IO.pure(result)
        case None =>
          hooks.beforeSuccessBookkeeping *>
            IO.blocking(
              handler.succeededDraftsFromJson(job.payload, ctx, finishedAt, db)
            )
      bookkeeping.attempt.map(_.left.map(permanentFromThrowable).flatten)

    def retryAtFor(finishedAt: Instant, tracking: TrackingDb): IO[Option[Instant]] =
      IO.blocking(
        handler.retryAtFromJson(job.payload, ctx, finishedAt, tracking.db)
      ).attempt
        .map {
          case Left(_) => None
          case Right(Left(_)) => None
          case Right(Right(retryAt)) => retryAt
        }

    def writeReconciliation(
        step: ReconciliationStep,
        finishedAt: Instant,
        tracking: TrackingDb
    ): IO[Unit] =
      val liveOwner = EffectSettlement.Owner(attempt, decidedFrom = Some(tracking))
      val owner = Some(liveOwner)
      step match
        case ReconciliationStep.Found(success, completion) =>
          ownedEffect(tracking)
            .flatMap(
              settlement.settleSucceeded(
                success,
                completion,
                _,
                owner,
                IO.blocking(effectivePrincipal(tracking.db))
              )
            )
            .flatMap(
              recordSettlement(_, Some("reconciliation found success; settlement failed: "))(_ =>
                IO.unit
              )
            )
        case ReconciliationStep.Close(failure, incident) =>
          for
            expected <- ownedEffect(tracking)
            principal <- IO.blocking(effectivePrincipal(tracking.db))
            settled <- settlement.settleFailed(
              failure,
              db => IO.blocking(handler.closingHookFromJson(job.payload, ctx, failure.closing, db)),
              Nil,
              expected,
              liveOwner,
              principal
            )
            _ <- recordSettlement(settled, None)(_ => recordJobIncident(incident, finishedAt))
          yield ()
        case ReconciliationStep.SettleAlone(outcome, reason) =>
          ownedEffect(tracking)
            .flatMap(settlement.settleOutcomeOnly(outcome, reason, _, owner))
            .flatMap(recordSettlement(_, None)(_ => IO.unit))
        case ReconciliationStep.LookAgain(detail, retryAt) =>
          attempt
            .appendFenced(
              List(EventDraft.JobFailed(job.id, attemptNumber, detail, finishedAt, Some(retryAt))),
              (),
              JobPrincipal.unprivilegedSystem,
              tracking
            )
            .flatMap {
              case GuardedAppend.Appended(_) | GuardedAppend.GuardLost => IO.unit
              case GuardedAppend.NotPrepared(ReadConflict) =>
                writeReadConflictRetry(finishedAt).void
              case GuardedAppend.Rejected(_, rejected) => IO.raiseError(rejected)
            }

    def recordJobIncident(message: String, at: Instant): IO[Unit] =
      runtime.state.flatMap { rawDb =>
        IO(
          runtime.incidents.record(
            kind = "job",
            name = incidentName(job, effectJob, rawDb),
            message = message,
            at = at
          )
        )
      }

    def writeOutcome(run: JobRun, finishedAt: Instant, tracking: TrackingDb): IO[Unit] =
      run match
        case JobRun.WholeJob(result) => writeJobOutcome(result, finishedAt, tracking)
        case JobRun.Reconciliation(decide) =>
          IO(decide(finishedAt)).flatMap(writeReconciliation(_, finishedAt, tracking))
        case JobRun.ProviderPhase(Right(local)) =>
          writeKnownProviderSuccess(local, finishedAt, tracking)
        case JobRun.ProviderPhase(Left(error: JobError.ProviderSucceededLocalFailure)) =>
          writeProviderSuccessWithLocalFailure(error, finishedAt, tracking)
        case JobRun.ProviderPhase(
              Left(error: (JobError.Retryable | JobError.ProviderOutcomeUnknown))
            ) =>
          retryAtFor(finishedAt, tracking)
            .flatMap(writeEffectFailure(error, finishedAt, _, tracking))
        case JobRun.ProviderPhase(
              Left(
                error: (JobError.Permanent | JobError.KnownFailure | JobError.KeyedProviderAnswer |
                  JobError.NeedsReconciliation | JobError.RecoveryNeedsReconciliation)
              )
            ) =>
          writeEffectFailure(error, finishedAt, None, tracking)

    def writeJobOutcome(
        result: Either[JobError, List[EventDraft]],
        finishedAt: Instant,
        tracking: TrackingDb
    ): IO[Unit] =
      def appendDrafts(drafts: List[EventDraft], rejected: CommandRejectedError => JobError) =
        (hooks.beforeOutcomeAppend *>
          IO.blocking(effectivePrincipal(tracking.db)))
          .flatMap { principal =>
            attempt.appendFenced(drafts, (), principal, tracking)
          }
          .flatMap {
            case GuardedAppend.Appended(_) | GuardedAppend.GuardLost => IO.unit
            case GuardedAppend.NotPrepared(ReadConflict) => writeReadConflictRetry(finishedAt).void
            case GuardedAppend.Rejected(_, rejection) =>
              writeJobFailure(rejected(rejection), finishedAt, None, tracking)
          }
      def uploadThen(drafts: List[EventDraft])(write: List[EventDraft] => IO[Unit]) =
        uploads.perform(drafts, runtime.fileStorage).flatMap {
          case Right(rest) => write(rest)
          case Left(refusal) =>
            val rejected = refusal.toRejection
            refusal match
              case Refusal.WriteFailed(_) =>
                retryAtFor(finishedAt, tracking).flatMap(retryAt =>
                  writeJobFailure(
                    JobError.Retryable(JobError.rejectionReason(rejected), Some(rejected)),
                    finishedAt,
                    retryAt,
                    tracking
                  )
                )
              case Refusal.NotPerformed(_) | Refusal.StorageMissing | Refusal.Conflict =>
                writeJobFailure(permanentFromRejection(rejected), finishedAt, None, tracking)
        }
      def appendOutcome(drafts: List[EventDraft], rejected: CommandRejectedError => JobError) =
        uploadThen(drafts)(appendDrafts(_, rejected))
      result match
        case Right(emittedDrafts) if emittedDrafts.exists {
              case EventDraft.JobSkipped(trackedJobId, _, _) => trackedJobId == job.id
              case _ => false
            } =>
          appendOutcome(emittedDrafts, permanentFromRejection)
        case Right(emittedDrafts) =>
          successBookkeeping(finishedAt, tracking.db).flatMap {
            case Right(successDrafts) =>
              appendOutcome(
                EventDraft.JobSucceeded(job.id, attemptNumber, finishedAt) ::
                  (successDrafts ++ emittedDrafts),
                permanentFromRejection
              )
            case Left(error) => writeJobFailure(error, finishedAt, None, tracking)
          }
        case Left(error: (JobError.Retryable | JobError.ProviderOutcomeUnknown)) =>
          retryAtFor(finishedAt, tracking)
            .flatMap(retryAt => writeJobFailure(error, finishedAt, retryAt, tracking))
        case Left(error: JobError.Permanent) =>
          uploadThen(error.events)(events =>
            writeJobFailure(error.copy(events = events), finishedAt, None, tracking)
          )
        case Left(
              error: (JobError.KnownFailure | JobError.KeyedProviderAnswer |
                JobError.NeedsReconciliation | JobError.RecoveryNeedsReconciliation |
                JobError.ProviderSucceededLocalFailure)
            ) =>
          writeJobFailure(error, finishedAt, None, tracking)

    // An effect that settles after the claim closes this carrier with it.
    val isClosed: IO[Boolean] =
      runtime.state.map(attempt.currentJob(_).exists(_.status.isTerminal))

    val run: IO[Unit] =
      for
        evaluated <- hooks.beforeHandlerSnapshot *> invokeHandler
        _ <- hooks.afterHandlerReturned
        finishedAt <- storableNow
        (result, tracking) = evaluated
        _ <- writeOutcome(result, finishedAt, tracking)
      yield ()

    hooks.beforeClaim *> writeAttempted
      .flatMap {
        case Left(_) => IO.unit
        case Right(_) =>
          isClosed.flatMap {
            case true => hooks.afterClaimPersisted
            case false =>
              heartbeatLoop.start.bracket { _ =>
                hooks.afterClaimPersisted *> isClosed.flatMap(if _ then IO.unit else run)
              }(_.cancel)
          }
      }
      .map(_ => claimWon.get())

  /** The incident-feed name for a terminally-failed job. Effect-execution jobs all share one
    * generic jobType, so resolve the underlying TrackedEffect's `effectType` when possible — the
    * agent should read "sendEmail failed", not "the effect dispatcher failed". Best-effort: any
    * missing link falls back to the raw jobType.
    */
  private def incidentName(
      job: TrackedJob,
      effectJob: Option[EffectJob],
      state: RawDb
  ): String =
    effectJob
      .flatMap(carried => Carrier.effectRow(state, carried.effect))
      .fold(job.jobType)(effect => s"${job.jobType} (${effect.effectType})")

object JobWorker:
  val DefaultLeaseMs: Long = 30_000L

  val DefaultParallelism: Int = 4

  // IO.sleep stops while a host suspends the machine; the wall clock does not.
  val DefaultLongestWait: FiniteDuration = 10.seconds
  private[jobs] val DeriveHeartbeat: Long = -1L

  /** What one [[JobWorker.tickOutcome]] pass did. Three outcomes, not an `Option`: collapsing a
    * lost claim into "nothing was due" reads as quiescence with work still queued.
    */
  private[marcel] enum TickOutcome:
    case NothingDue
    case ClaimLost(job: TrackedJob)
    case Ran(job: TrackedJob, commits: List[Commit])

  final case class Hooks(
      beforeClaim: IO[Unit],
      afterClaimPersisted: IO[Unit],
      beforeIndexRefresh: IO[Unit],
      beforeCommitApply: IO[Unit],
      afterResyncSnapshot: IO[Unit] = IO.unit,
      afterCommitApplied: Commit => IO[Unit] = _ => IO.unit,
      afterActorPrecheck: IO[Unit] = IO.unit,
      beforeOutcomeAppend: IO[Unit] = IO.unit,
      beforeKnownProviderSuccessAppend: IO[Unit] = IO.unit,
      afterKnownProviderSuccessAppend: IO[Unit] = IO.unit,
      beforeKnownProviderSuccessFallback: IO[Unit] = IO.unit,
      beforeFailureBookkeeping: IO[Unit] = IO.unit,
      failureBookkeepingOverride: Option[JobError] = None,
      beforeTerminalBookkeeping: IO[Unit] = IO.unit,
      terminalBookkeepingOverride: Option[Either[JobError, List[EventDraft]]] = None,
      beforeSuccessBookkeeping: IO[Unit] = IO.unit,
      successBookkeepingOverride: Option[Either[JobError, List[EventDraft]]] = None,
      afterHandlerReturned: IO[Unit] = IO.unit,
      beforeHandlerSnapshot: IO[Unit] = IO.unit
  )

  object Hooks:
    val noop: Hooks = Hooks(IO.unit, IO.unit, IO.unit, IO.unit)

  def newWorkerId(appId: Option[String]): String =
    val app = appId.filter(_.nonEmpty).getOrElse("local")
    s"$app:${ProcessHandle.current().pid()}:${UUID.randomUUID()}"
