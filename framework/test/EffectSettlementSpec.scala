package marcel.test

import java.nio.file.{Files, Path}
import java.time.Instant
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicLong}

import cats.effect.std.Mutex
import cats.effect.{IO, Ref as CatsRef}
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import marcel.async.*
import marcel.auth.FrameworkPrincipal
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.forms.FileContent
import marcel.entity.*
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.test.ProviderPhase.withConstantCompletion
import munit.CatsEffectSuite

class EffectSettlementSpec extends CatsEffectSuite:

  case class SettledAccount(
      id: RefTo[SettledAccount],
      createdAt: Instant,
      updatedAt: Instant,
      label: String
  ) extends Entity[SettledAccount] derives MarcelCodec, MarcelEntity

  case class SettledReceipt(
      id: RefTo[SettledReceipt],
      createdAt: Instant,
      updatedAt: Instant,
      file: StoredFileRef
  ) extends Entity[SettledReceipt] derives MarcelCodec, MarcelEntity

  case class SettleRequested(account: RefTo[SettledAccount]) extends EffectRequested[TestRefusal]
      derives MarcelCodec
  given EffectRequestedMeta[SettleRequested] =
    EffectRequested.captured[SettleRequested](EffectDeliveryMode.ProviderIdempotent)

  case class SettleOnceRequested(account: RefTo[SettledAccount])
      extends EffectRequested[TestRefusal] derives MarcelCodec
  given EffectRequestedMeta[SettleOnceRequested] =
    EffectRequested.captured[SettleOnceRequested](EffectDeliveryMode.AtMostOnce)

  private class SettleHandler[R <: EffectRequested[TestRefusal]: EffectRequestedMeta]
      extends EffectHandler[Any, Unit, R, TestRefusal]:
    def callProvider(req: R, ctx: EffectCtx, ports: Unit)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
      withConstantCompletion(Right(Nil))
    def onTerminalFailure(
        req: R,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using db: TypedDb[Any]): List[EventDraft] = Nil
    def onNeedsManualReconciliation(
        req: R,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using db: TypedDb[Any]): List[EventDraft] = Nil

  private val workerId = "settlement-spec-worker"
  private val leaseMs = 30_000L
  private val ghost = EventDraft.EntityCreated(EntityName("ghost"), Map.empty)

  private final case class Requests(
      runtime: Runtime[IO, ?, ?, Unit],
      append: InternalAppend,
      clock: AtomicLong,
      leaseUntil: Instant
  ):
    def request[R <: EffectRequested[TestRefusal]: EffectRequestedMeta](
        requested: R
    ): IO[(RefTo[TrackedEffect], TrackedJob)] =
      for
        before <- runtime.state
        known = before.getOrElse(EntityName("trackedEffect"), Map.empty).keySet
        _ <- runtime.appendInternalWithDrafts(
          Nil,
          List(EffectRequested.toDraft(requested)),
          principal = JobPrincipal.anonymous
        )
        after <- runtime.state
        effect = RefTo[TrackedEffect](
          (after.getOrElse(EntityName("trackedEffect"), Map.empty).keySet -- known).head.value
        )
        carrier = after.trackedJobs.all
          .find(Carrier.carriedBy(_).contains(effect))
          .get
      yield effect -> carrier

    def claim(effect: RefTo[TrackedEffect], carrier: TrackedJob): IO[TrackedJob] =
      val startedAt = Instant.ofEpochMilli(clock.get())
      for
        opened <- append.lifecycleWhen(
          (_, _) => IO.pure(true),
          List(
            EventDraft.JobAttempted(carrier.id, 1, Some(workerId), startedAt, Some(leaseUntil)),
            EventDraft.EffectAttempted(effect, 1, carrier.id, 1, startedAt)
          ),
          causation = None,
          principal = JobPrincipal.unprivilegedSystem
        )
        _ = assert(opened)
        claimed <- runtime.state.map(_.trackedJobs.all.find(_.id == carrier.id).get)
      yield claimed

  private final case class OpenAttempt(
      requests: Requests,
      runtime: Runtime[IO, ?, ?, Unit],
      dbPath: Path,
      clock: AtomicLong,
      expireLeaseAfterNextAppend: AtomicBoolean,
      append: InternalAppend,
      account: RefTo[SettledAccount],
      effect: RefTo[TrackedEffect],
      job: TrackedJob,
      leaseUntil: Instant
  ):
    val now: IO[Instant] = IO(Instant.ofEpochMilli(clock.get()))

    def succeeded: EffectOutcome.Succeeded = succeededAttempt(1)

    def succeededAttempt(
        attemptNumber: Int,
        producer: CarrierAttempt = carrierAttempt
    ): EffectOutcome.Succeeded =
      val at = Instant.ofEpochMilli(clock.get())
      EffectOutcome.Succeeded(effect, attemptNumber, at, producer)

    def failed(bookkeepingFailure: Option[String] = None): EffectOutcome.Failed =
      val at = Instant.ofEpochMilli(clock.get())
      EffectOutcome.Failed(
        EffectOutcome.Failed.Closing.Terminal(
          EventDraft.EffectAttemptFailed(effect, 1, "declined", at, None, false),
          Some(declinedFailure)
        ),
        "declined",
        at,
        bookkeepingFailure,
        (carrierAttempt)
      )

    val carrierAttempt: CarrierAttempt = CarrierAttempt(job.id, 1)

    def settlement(seams: EffectSettlement.Seams = EffectSettlement.Seams()): EffectSettlement =
      new EffectSettlement(runtime, append, now, seams)

    def expected(status: EffectStatus = EffectStatus.Attempting): ExpectedEffect =
      ExpectedEffect(
        effect,
        status,
        ExecutionLink.Attempting(carrierAttempt),
        isCarrierActive = true
      )

    def liveOwner: IO[EffectSettlement.Owner] =
      ownedAttempt(job, leaseUntil).map(EffectSettlement.Owner(_))

    def owner: IO[Option[EffectSettlement.Owner]] = liveOwner.map(Some(_))

    def ownedAttempt(
        carrierJob: TrackedJob,
        carrierLease: Instant,
        via: InternalAppend = append
    ): IO[OwnedJobAttempt] =
      for
        lease <- CatsRef.of[IO, Instant](carrierLease)
        mutex <- Mutex[IO]
      yield new OwnedJobAttempt(
        carrierJob,
        1,
        carrierJob.attempts.lastOption.fold(carrierLease)(_.startedAt),
        workerId,
        lease,
        mutex,
        via,
        IO.unit
      )

    def request[R <: EffectRequested[TestRefusal]: EffectRequestedMeta](
        requested: R
    ): IO[(RefTo[TrackedEffect], TrackedJob)] = requests.request(requested)

    def claim(effect: RefTo[TrackedEffect], carrier: TrackedJob): IO[TrackedJob] =
      requests.claim(effect, carrier)

    def effectState(id: RefTo[TrackedEffect]): IO[TrackedEffect] =
      runtime.state.map(
        _.getOrElse(EntityName("trackedEffect"), Map.empty)
          .get(id.toRef)
          .flatMap(TrackedEffectCodec.decodeFromMap(_).toOption)
          .get
      )

    def jobState(id: RefTo[TrackedJob]): IO[TrackedJob] =
      runtime.state.map(_.trackedJobs.all.find(_.id == id).get)

    def stateOf: IO[(TrackedEffect, TrackedJob, String)] =
      for
        effectRow <- effectState(effect)
        jobRow <- jobState(job.id)
        label <- runtime.state.map(state =>
          TypedDb.detached[Any](state).view[SettledAccount].find(account).get.label
        )
      yield (effectRow, jobRow, label)

    def relabelDraft(label: String): IO[EventDraft] =
      runtime.state.map { state =>
        val found = TypedDb.detached[Any](state).view[SettledAccount].find(account).get
        found.update(_.copy(label = label)).draft
      }

  private def options(path: Path) =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(()),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = io.circe.Encoder.encodeUnit,
      dbPath = path,
      entities = List(MarcelEntity.of[SettledAccount], MarcelEntity.of[SettledReceipt]),
      ports = (),
      handlers = Nil,
      effectHandlers =
        List(new SettleHandler[SettleRequested], new SettleHandler[SettleOnceRequested]),
      startJobWorker = false,
      fileStorage = Some(new InMemoryFileStorage)
    )

  private def withOpenAttempt[A](test: OpenAttempt => IO[A]): IO[A] =
    withOpenAttemptOn(identity)(test)

  private def withOpenAttemptOn[A](
      configure: RuntimeOptions[Unit, Unit, Unit] => RuntimeOptions[Unit, Unit, Unit]
  )(test: OpenAttempt => IO[A]): IO[A] =
    IO(Files.createTempFile("effect-settlement-spec-", ".db")).flatMap { path =>
      Runtime.create(configure(options(path))).use { runtime =>
        val clock = new AtomicLong(System.currentTimeMillis())
        val expireLease = new AtomicBoolean(false)
        val append = new InternalAppend(
          runtime,
          IO {
            val at = Instant.ofEpochMilli(clock.get())
            if expireLease.getAndSet(false) then clock.addAndGet(leaseMs + 1L): Unit
            at
          },
          _ => IO.unit
        )
        val leaseUntil = Instant.ofEpochMilli(clock.get()).plusMillis(leaseMs)
        for
          created <- runtime.append(
            EventDraft.EntityCreated(EntityName("settledAccount"), Map("label" -> "before".asJson))
          )
          account = RefTo[SettledAccount](created.asInstanceOf[Event.EntityCreated].ref.value)
          requests = Requests(runtime, append, clock, leaseUntil)
          (effect, carrier) <- requests.request(SettleRequested(account))
          claimed <- requests.claim(effect, carrier)
          result <- test(
            OpenAttempt(
              requests,
              runtime,
              path,
              clock,
              expireLease,
              append,
              account,
              effect,
              claimed,
              leaseUntil
            )
          )
        yield result
      }
    }

  private def stampLabel(attempt: OpenAttempt, runs: AtomicInteger)(
      db: TypedDb[Any]
  ): List[EventDraft] =
    runs.incrementAndGet()
    val account = db.view[SettledAccount].find(attempt.account).get
    List(account.update(_.copy(label = s"${account.label}|sent")).draft)

  private def relabel(attempt: OpenAttempt, label: String): IO[Unit] =
    attempt.relabelDraft(label).flatMap(attempt.runtime.append(_)).void

  private val principal = IO.pure(JobPrincipal.anonymous)

  private def reasonOf(settled: Settlement): Option[String] = settled match
    case Settlement.Settled(localFailure) => localFailure.map(_.reason)
    case other => fail(s"expected a settled outcome, got $other")

  private val ghostReason = "UNKNOWN_ENTITY: Unknown entity ghost"

  private val receiptPicture =
    FileContent("receipt.png", Some("image/png"), Vector[Byte](1, 2, 3))

  private val storeReceipt: TypedDb[Any] => List[EventDraft] = _ =>
    val upload = StoredFileRef.upload(receiptPicture)
    List(
      upload.draft,
      EventDraft.EntityCreated(
        MarcelEntity.of[SettledReceipt].name,
        Map("file" -> upload.file.asJson)
      )
    )

  /** Opens attempt 2 of `attempt`'s carrier the way provider-idempotent recovery does. */
  private def recover(attempt: OpenAttempt): IO[Instant] =
    val at = Instant.ofEpochMilli(attempt.clock.get())
    attempt.append
      .lifecycleWhen(
        (_, _) => IO.pure(true),
        List(
          EventDraft
            .JobAttempted(attempt.job.id, 2, Some(workerId), at, Some(at.plusMillis(leaseMs))),
          EventDraft.EffectAttemptFailed(attempt.effect, 1, "outcome unknown", at, Some(at), true),
          EventDraft.EffectAttempted(attempt.effect, 2, attempt.job.id, 2, at)
        ),
        causation = None,
        principal = JobPrincipal.unprivilegedSystem
      )
      .map { recovered =>
        assert(recovered)
        at
      }

  private def jobClosings(events: List[Event]): List[Event] = events.collect {
    case closed: Event.JobSucceeded => closed
    case closed: Event.JobFailed => closed
    case closed: Event.JobCancelled => closed
  }

  test("a settlement closes the carrier in the outcome's own event, and the app boots after"):
    val runs = new AtomicInteger(0)
    for
      (path, success, settled, carrierAttempt, effect, job, label, events) <- withOpenAttempt {
        attempt =>
          val success = attempt.succeeded
          for
            settled <- attempt
              .settlement()
              .settleSucceeded(
                success,
                stampLabel(attempt, runs),
                attempt.expected(),
                None,
                principal
              )
            (effect, job, label) <- attempt.stateOf
            events <- EventStore.readAll(attempt.dbPath)
          yield (
            attempt.dbPath,
            success,
            settled,
            attempt.carrierAttempt,
            effect,
            job,
            label,
            events
          )
      }
      rebooted <- Runtime.create(options(path)).use(_.state.map(rowsInMemory))
    yield
      assertEquals(settled, Settlement.Settled(None))
      assert(effect.status.isSent, effect.status.toString)
      assertEquals(label, "before|sent")
      assertEquals(runs.get(), 1)
      assertEquals(job.status, JobStatus.Succeeded(success.at))
      val succeeded = events.collect { case event: Event.EffectAttemptSucceeded => event }
      val relabeled = events.collect { case event: Event.FieldUpdated => event }
      assertEquals(
        succeeded.map(_.carrierClose),
        List(Some(CarrierClose.ProducedBy(carrierAttempt)))
      )
      assertEquals(jobClosings(events), Nil)
      assertEquals(relabeled.map(_.envelope.txn), succeeded.map(_.envelope.txn))
      assertEquals(
        rebooted.trackedJobs.all.find(_.id == job.id).map(_.status),
        Some(job.status)
      )

  test("a claim that does not hold at the snapshot runs no completion and writes nothing"):
    withOpenAttempt { attempt =>
      val runs = new AtomicInteger(0)
      for
        before <- EventStore.readAll(attempt.dbPath)
        settled <- attempt
          .settlement()
          .settleSucceeded(
            attempt.succeeded,
            stampLabel(attempt, runs),
            attempt.expected(EffectStatus.Queued),
            None,
            principal
          )
        after <- EventStore.readAll(attempt.dbPath)
        (effect, job, label) <- attempt.stateOf
      yield
        assertEquals(settled, Settlement.Unsettled)
        assertEquals(runs.get(), 0)
        assertEquals(after.size, before.size)
        assertEquals(effect.status, EffectStatus.Attempting)
        assert(job.status.isAttempting, job.status.toString)
        assertEquals(label, "before")
    }

  test("a claim on an attempt that recovery replaced runs no completion and writes nothing"):
    withOpenAttempt { attempt =>
      val runs = new AtomicInteger(0)
      val stale = attempt.expected()
      for
        _ <- recover(attempt)
        before <- EventStore.readAll(attempt.dbPath)
        settled <- attempt
          .settlement()
          .settleSucceeded(attempt.succeeded, stampLabel(attempt, runs), stale, None, principal)
        after <- EventStore.readAll(attempt.dbPath)
        (effect, job, label) <- attempt.stateOf
      yield
        assertEquals(settled, Settlement.Unsettled)
        assertEquals(runs.get(), 0)
        assertEquals(after.size, before.size)
        assertEquals(effect.execution, ExecutionLink.Attempting(CarrierAttempt(job.id, 2)))
        assert(job.status.isAttempting, job.status.toString)
        assertEquals(label, "before")
    }

  test("a recovered success credits the carrier attempt that observed it, without the lease"):
    for
      (path, settled, carrierAttempt, job, events) <- withOpenAttempt { attempt =>
        for
          at <- recover(attempt)
          state <- attempt.runtime.state
          recovered <- attempt.effectState(attempt.effect)
          success = EffectOutcome.Succeeded(attempt.effect, 2, at, attempt.carrierAttempt)
          settled <- attempt
            .settlement()
            .settleSucceeded(
              success,
              _ => Nil,
              ExpectedEffect.of(state, recovered),
              None,
              principal
            )
          (_, job, _) <- attempt.stateOf
          events <- EventStore.readAll(attempt.dbPath)
        yield (attempt.dbPath, settled, attempt.carrierAttempt, job, events)
      }
      rebooted <- Runtime.create(options(path)).use(_.state.map(rowsInMemory))
    yield
      assertEquals(settled, Settlement.Settled(None))
      assert(job.status.isSucceeded, job.status.toString)
      assertEquals(
        job.attempts.map(attempt => attempt.attemptNumber -> attempt.outcome.map(_.getClass)),
        List(
          1 -> Some(classOf[JobAttemptOutcome.Succeeded]),
          2 -> Some(classOf[JobAttemptOutcome.Superseded])
        )
      )
      val succeeded = events.collect { case event: Event.EffectAttemptSucceeded => event }
      assertEquals(
        succeeded.map(_.carrierClose),
        List(Some(CarrierClose.ProducedBy(carrierAttempt)))
      )
      assertEquals(jobClosings(events), Nil)
      assertEquals(
        rebooted.trackedJobs.all.find(_.id == job.id).map(_.status),
        Some(job.status)
      )

  test("a claim broken between the snapshot and the lock commits nothing"):
    withOpenAttempt { attempt =>
      val runs = new AtomicInteger(0)
      for
        (claimed, carrier) <- attempt.request(SettleRequested(attempt.account))
        _ <- attempt.claim(claimed, carrier)
        expected <- attempt
          .effectState(claimed)
          .map(row => ExpectedEffect(claimed, row.status, row.execution, true))
        at = Instant.ofEpochMilli(attempt.clock.get())
        concurrentPark = attempt.append
          .lifecycleWhen(
            (_, _) => IO.pure(true),
            List(
              EventDraft
                .JobAttempted(carrier.id, 2, Some(workerId), at, Some(at.plusMillis(leaseMs))),
              EventDraft.EffectNeedsManualReconciliation(
                claimed,
                1,
                ManualParkReason.Unconsultable(ParkCause.CrashedMidAttempt),
                "recovered",
                at,
                Some(CarrierClose.ProducedBy(CarrierAttempt(carrier.id, 2)))
              )
            ),
            causation = None,
            principal = JobPrincipal.unprivilegedSystem
          )
          .void
        success = EffectOutcome.Succeeded(claimed, 1, at, CarrierAttempt(carrier.id, 1))
        settled <- attempt
          .settlement(EffectSettlement.Seams(beforeAppend = concurrentPark))
          .settleSucceeded(success, stampLabel(attempt, runs), expected, None, principal)
        effect <- attempt.effectState(claimed)
        (_, _, label) <- attempt.stateOf
      yield
        assertEquals(settled, Settlement.Unsettled)
        assertEquals(runs.get(), 1)
        assertEquals(label, "before")
        assert(effect.status.isParkedForReconciliation, effect.status.toString)
    }

  test("an outcome the writer refuses is refused and commits nothing"):
    withOpenAttempt { attempt =>
      for
        at <- attempt.now
        contradictory = EffectOutcome.Failed(
          EffectOutcome.Failed.Closing.Terminal(
            EventDraft.EffectAttemptFailed(
              attempt.effect,
              1,
              "declined",
              at,
              None,
              outcomeUnknown = true,
              knownError = Some(Json.fromString("declined"))
            ),
            Some(declinedFailure)
          ),
          "declined",
          at,
          None,
          attempt.carrierAttempt
        )
        owner <- attempt.liveOwner
        settled <- attempt
          .settlement()
          .settleFailed(
            contradictory,
            _ => IO.pure(Right(Nil)),
            Nil,
            attempt.expected(),
            owner,
            JobPrincipal.anonymous
          )
        (effect, job, _) <- attempt.stateOf
      yield
        settled match
          case Settlement.Refused(localFailure, rejection) =>
            assertEquals(localFailure.reason, JobError.rejectionReason(rejection))
          case other => fail(s"expected a refused outcome, got $other")
        assertEquals(effect.status, EffectStatus.Attempting)
        assertEquals(effect.localCompletionFailure, None)
        assert(job.status.isAttempting, job.status.toString)
    }

  test("a settlement re-runs the completion after a concurrent write"):
    withOpenAttempt { attempt =>
      val runs = new AtomicInteger(0)
      val rounds = new AtomicInteger(0)
      val writeOnce = IO.defer {
        if rounds.incrementAndGet() == 1 then relabel(attempt, "after") else IO.unit
      }
      for
        settled <- attempt
          .settlement(EffectSettlement.Seams(beforeAppend = writeOnce))
          .settleSucceeded(
            attempt.succeeded,
            stampLabel(attempt, runs),
            attempt.expected(),
            None,
            principal
          )
        (effect, job, label) <- attempt.stateOf
      yield
        assertEquals(settled, Settlement.Settled(None))
        assertEquals(runs.get(), 2)
        assertEquals(label, "after|sent")
        assert(effect.status.isSent, effect.status.toString)
        assert(job.status.isSucceeded, job.status.toString)
    }

  /** `runs` counts the completions of `settling`, which waits behind a relabel's open upload. */
  private final case class QueuedSettlement(
      attempt: OpenAttempt,
      shipper: HeldShipper,
      runs: IO[Int],
      settling: IO[Settlement]
  )

  private def withQueuedSettlement[A](test: QueuedSettlement => IO[A]): IO[A] =
    val runs = new AtomicInteger(0)
    HeldShipper.create.flatMap { shipper =>
      withOpenAttemptOn(shipper.holding) { attempt =>
        for
          _ <- shipper.pend(relabel(attempt, "renamed"))
          settling <- attempt
            .settlement()
            .settleSucceeded(
              attempt.succeeded,
              stampLabel(attempt, runs),
              attempt.expected(),
              None,
              principal
            )
            .start
          _ <- shipper.awaitQueued
          result <- test(
            QueuedSettlement(attempt, shipper, IO(runs.get()), settling.joinWithNever)
          )
        yield result
      }
    }

  test("a completion runs only after the commits before it are confirmed"):
    withQueuedSettlement { queued =>
      for
        runsWhilePending <- queued.runs
        _ <- queued.shipper.release
        settled <- queued.settling
        runs <- queued.runs
        (_, _, label) <- queued.attempt.stateOf
      yield assertEquals(
        (runsWhilePending, settled, runs, label),
        (0, Settlement.Settled(None), 1, "renamed|sent")
      )
    }

  test("a completion never runs when an upload before it fails, and the effect stays open"):
    val refused = RuntimeException("S3 refused the upload")
    withQueuedSettlement { queued =>
      for
        _ <- queued.shipper.fail(refused)
        settled <- queued.settling.attempt
        runs <- queued.runs
        (effect, job, label) <- queued.attempt.stateOf
      yield
        assertEquals(settled.left.map(_.getCause), Left(refused))
        assertEquals(runs, 0)
        assertEquals(effect.status, EffectStatus.Attempting)
        assert(job.status.isAttempting, job.status.toString)
        assertEquals(label, "before")
    }

  test("each settlement call uploads under its own ledger"):
    withOpenAttempt { attempt =>
      val settlement = attempt.settlement()
      for
        (second, secondJob) <- attempt.request(SettleRequested(attempt.account))
        secondClaimed <- attempt.claim(second, secondJob)
        first <- settlement
          .settleSucceeded(attempt.succeeded, storeReceipt, attempt.expected(), None, principal)
        secondSettled <- settlement.settleSucceeded(
          EffectOutcome
            .Succeeded(second, 1, attempt.succeeded.at, CarrierAttempt(secondClaimed.id, 1)),
          storeReceipt,
          ExpectedEffect(
            second,
            EffectStatus.Attempting,
            ExecutionLink.Attempting(CarrierAttempt(secondClaimed.id, 1)),
            true
          ),
          None,
          principal
        )
        files <- attempt.runtime.state.map(
          _.getOrElse(MarcelEntity.of[SettledReceipt].name, Map.empty).values.flatMap(_.get("file"))
        )
      yield
        assertEquals(List(first, secondSettled), List.fill(2)(Settlement.Settled(None)))
        assertEquals(files.toList.distinct.size, 2, files.toString)
    }

  test("rejected drafts settle the outcome alone with a repair mark"):
    withOpenAttempt { attempt =>
      for
        settled <- attempt
          .settlement()
          .settleSucceeded(attempt.succeeded, _ => List(ghost), attempt.expected(), None, principal)
        (effect, job, _) <- attempt.stateOf
        state <- attempt.runtime.state
      yield
        assertEquals(reasonOf(settled), Some(ghostReason))
        assert(effect.status.isSent, effect.status.toString)
        assert(job.status.isSucceeded, job.status.toString)
        assertEquals(effect.localCompletionFailure.map(_.reason), Some(ghostReason))
        assert(!state.contains(EntityName("ghost")))
    }

  test("a late success on a marked park replaces the park's mark with its own"):
    withOpenAttempt { attempt =>
      for
        (parkedId, carrier) <- attempt.request(SettleOnceRequested(attempt.account))
        _ <- attempt.claim(parkedId, carrier)
        at = Instant.ofEpochMilli(attempt.clock.get())
        parked <- attempt.append.lifecycleWhen(
          (_, _) => IO.pure(true),
          List(
            EventDraft
              .JobAttempted(carrier.id, 2, Some(workerId), at, Some(at.plusMillis(leaseMs))),
            EventDraft.EffectNeedsManualReconciliation(
              parkedId,
              1,
              ManualParkReason.Unconsultable(ParkCause.NoAnswer),
              "outcome unknown",
              at,
              Some(CarrierClose.ProducedBy(CarrierAttempt(carrier.id, 2)))
            ),
            EventDraft.EffectLocalCompletionRejected(parkedId, 1, "hook rejected", at)
          ),
          causation = None,
          principal = JobPrincipal.unprivilegedSystem
        )
        _ = assert(parked)
        parkedState <- attempt.effectState(parkedId)
        success = EffectOutcome.Succeeded(parkedId, 1, at, CarrierAttempt(carrier.id, 1))
        settled <- attempt
          .settlement()
          .settleSucceeded(
            success,
            _ => List(ghost),
            ExpectedEffect(parkedId, parkedState.status, ExecutionLink.Idle, false),
            None,
            principal
          )
        effect <- attempt.effectState(parkedId)
      yield
        assertEquals(settled, Settlement.Settled(Some(LocalFailure(ghostReason, at))))
        assert(effect.status.isSent, effect.status.toString)
        assertEquals(effect.localCompletionFailure.map(_.reason), Some(ghostReason))
    }

  test("a decision whose park gains a repair mark before it commits settles with its hook"):
    withOpenAttempt { attempt =>
      val runs = new AtomicInteger(0)
      val rounds = new AtomicInteger(0)
      for
        (parkedId, carrier) <- attempt.request(SettleOnceRequested(attempt.account))
        _ <- attempt.claim(parkedId, carrier)
        at = Instant.ofEpochMilli(attempt.clock.get())
        parked <- attempt.append.lifecycleWhen(
          (_, _) => IO.pure(true),
          List(
            EventDraft.EffectNeedsManualReconciliation(
              parkedId,
              1,
              ManualParkReason.Unconsultable(ParkCause.NoAnswer),
              "outcome unknown",
              at,
              Some(CarrierClose.ProducedBy(CarrierAttempt(carrier.id, 1)))
            )
          ),
          causation = None,
          principal = JobPrincipal.unprivilegedSystem
        )
        _ = assert(parked)
        parkedState <- attempt.effectState(parkedId)
        markOnce = IO.defer {
          if rounds.incrementAndGet() == 1 then
            attempt.append
              .lifecycleWhen(
                (_, _) => IO.pure(true),
                List(EventDraft.EffectLocalCompletionRejected(parkedId, 1, "hook rejected", at)),
                causation = None,
                principal = JobPrincipal.unprivilegedSystem
              )
              .void
          else IO.unit
        }
        decision = OperatorDecision.Resolved(
          EventDraft.EffectReconciliationResolved(
            parkedId,
            EffectReconciliationResolution.ConfirmedSucceeded,
            "checked",
            FrameworkPrincipal.SupervisorAdmin,
            at
          ),
          Some(1)
        )
        settled <- attempt
          .settlement(EffectSettlement.Seams(beforeAppend = markOnce))
          .settleDecision(
            decision,
            DecisionHook.Completion(stampLabel(attempt, runs)),
            ExpectedEffect(parkedId, parkedState.status, ExecutionLink.Idle, false),
            JobPrincipal.anonymous
          )
        effect <- attempt.effectState(parkedId)
        (_, _, label) <- attempt.stateOf
      yield
        assertEquals(settled, Settlement.Settled(None))
        assertEquals(runs.get(), 2)
        assertEquals(label, "before|sent")
        assert(!effect.status.isParkedForReconciliation, effect.status.toString)
        assertEquals(effect.localCompletionFailure, None)
    }

  test("a late success naming a carrier attempt that did not make the parked attempt is unsettled"):
    withOpenAttempt { attempt =>
      val runs = new AtomicInteger(0)
      for
        (parkedId, carrier) <- attempt.request(SettleOnceRequested(attempt.account))
        _ <- attempt.claim(parkedId, carrier)
        at = Instant.ofEpochMilli(attempt.clock.get())
        parked <- attempt.append.lifecycleWhen(
          (_, _) => IO.pure(true),
          List(
            EventDraft
              .JobAttempted(carrier.id, 2, Some(workerId), at, Some(at.plusMillis(leaseMs))),
            EventDraft.EffectNeedsManualReconciliation(
              parkedId,
              1,
              ManualParkReason.Unconsultable(ParkCause.NoAnswer),
              "outcome unknown",
              at,
              Some(CarrierClose.ProducedBy(CarrierAttempt(carrier.id, 2)))
            )
          ),
          causation = None,
          principal = JobPrincipal.unprivilegedSystem
        )
        _ = assert(parked)
        parkedState <- attempt.effectState(parkedId)
        before <- EventStore.readAll(attempt.dbPath)
        settled <- attempt
          .settlement()
          .settleSucceeded(
            EffectOutcome.Succeeded(parkedId, 1, at, CarrierAttempt(carrier.id, 2)),
            stampLabel(attempt, runs),
            ExpectedEffect(parkedId, parkedState.status, ExecutionLink.Idle, false),
            None,
            principal
          )
        after <- EventStore.readAll(attempt.dbPath)
        effect <- attempt.effectState(parkedId)
        (_, _, label) <- attempt.stateOf
      yield
        assertEquals(settled, Settlement.Unsettled)
        assertEquals(runs.get(), 0)
        assertEquals(after.size, before.size)
        assertEquals(effect, parkedState)
        assertEquals(label, "before")
    }

  test("a completion that throws settles the success alone without running it again"):
    withOpenAttempt { attempt =>
      val runs = new AtomicInteger(0)
      def throwsOnce(db: TypedDb[Any]): List[EventDraft] =
        if runs.get() == 0 then
          runs.incrementAndGet()
          throw new IllegalStateException("completion crashed")
        else stampLabel(attempt, runs)(db)
      for
        owner <- attempt.owner
        settled <- attempt
          .settlement()
          .settleSucceeded(attempt.succeeded, throwsOnce, attempt.expected(), owner, principal)
        (effect, job, label) <- attempt.stateOf
      yield
        val reason =
          "provider succeeded, but its local completion threw: " +
            "IllegalStateException: completion crashed"
        assertEquals(reasonOf(settled), Some(reason))
        assertEquals(runs.get(), 1)
        assertEquals(label, "before")
        assert(effect.status.isSent, effect.status.toString)
        assertEquals(effect.localCompletionFailure.map(_.reason), Some(reason))
        assert(job.status.isSucceeded, job.status.toString)
    }

  test("a failed completion keeps its reason when the carrier lease already expired"):
    withOpenAttempt { attempt =>
      for
        owner <- attempt.owner
        _ <- IO(attempt.clock.addAndGet(leaseMs + 1L))
        settled <- attempt
          .settlement()
          .settleSucceeded(
            attempt.succeeded,
            _ => throw new IllegalStateException("completion crashed"),
            attempt.expected(),
            owner,
            principal
          )
        (effect, job, _) <- attempt.stateOf
      yield
        val reason =
          "provider succeeded, but its local completion threw: " +
            "IllegalStateException: completion crashed"
        assertEquals(reasonOf(settled), Some(reason))
        assertEquals(effect.localCompletionFailure.map(_.reason), Some(reason))
        assert(effect.status.isSent, effect.status.toString)
        assert(job.status.isSucceeded, job.status.toString)
    }

  test("a failed completion is marked at the time read before the fallback starts"):
    withOpenAttempt { attempt =>
      val success = attempt.succeeded
      val markedAt = success.at.plusMillis(5L)
      val advance = IO(attempt.clock.addAndGet(60_000L)).void
      for
        _ <- IO(attempt.clock.set(markedAt.toEpochMilli))
        owner <- attempt.owner
        settled <- attempt
          .settlement(EffectSettlement.Seams(beforeKnownSuccessFallback = advance))
          .settleSucceeded(success, _ => List(ghost), attempt.expected(), owner, principal)
        (effect, _, _) <- attempt.stateOf
      yield
        assertEquals(settled, Settlement.Settled(Some(LocalFailure(ghostReason, markedAt))))
        assertEquals(effect.localCompletionFailure.map(_.at), Some(markedAt))
    }

  test("an outcome settled alone is marked at its own time"):
    withOpenAttempt { attempt =>
      val success = attempt.succeeded
      for
        _ <- IO(attempt.clock.addAndGet(5_000L))
        owner <- attempt.owner
        settled <- attempt
          .settlement()
          .settleOutcomeOnly(success, "bookkeeping failed", attempt.expected(), owner)
        (effect, job, _) <- attempt.stateOf
      yield
        assertEquals(
          settled,
          Settlement.Settled(Some(LocalFailure("bookkeeping failed", success.at)))
        )
        assertEquals(effect.localCompletionFailure.map(_.at), Some(success.at))
        assert(job.status.isSucceeded, job.status.toString)
    }

  test("an owned carrier settles the outcome with its completion while it owns the lease"):
    withOpenAttempt { attempt =>
      val runs = new AtomicInteger(0)
      for
        owner <- attempt.owner
        settled <- attempt
          .settlement()
          .settleSucceeded(
            attempt.succeeded,
            stampLabel(attempt, runs),
            attempt.expected(),
            owner,
            principal
          )
        (effect, job, label) <- attempt.stateOf
      yield
        assertEquals(settled, Settlement.Settled(None))
        assert(effect.status.isSent, effect.status.toString)
        assert(job.status.isSucceeded, job.status.toString)
        assertEquals(label, "before|sent")
    }

  test("a decision whose hook's read changed reruns the hook and settles with it"):
    withOpenAttempt { attempt =>
      val runs = new AtomicInteger(0)
      val rounds = new AtomicInteger(0)
      val writeOnce = IO.defer {
        if rounds.incrementAndGet() == 1 then relabel(attempt, "after") else IO.unit
      }
      for
        owner <- attempt.owner
        decision <- attempt.runtime.currentDb.map(new TrackingDb(_))
        _ = decision.db.view[SettledReceipt].all
        settled <- attempt
          .settlement(EffectSettlement.Seams(beforeAppend = writeOnce))
          .settleSucceeded(
            attempt.succeeded,
            stampLabel(attempt, runs),
            attempt.expected(),
            owner.map(_.copy(decidedFrom = Some(decision))),
            principal
          )
        (effect, job, label) <- attempt.stateOf
      yield
        assertEquals(settled, Settlement.Settled(None))
        assertEquals(runs.get(), 2)
        assertEquals(label, "after|sent")
        assert(effect.status.isSent, effect.status.toString)
        assert(job.status.isSucceeded, job.status.toString)
    }

  test("a decision whose hook keeps losing its reads settles with it under the writer lock"):
    withOpenAttempt { attempt =>
      val runs = new AtomicInteger(0)
      val rounds = new AtomicInteger(0)
      val writeEachOptimisticRound = IO.defer {
        val round = rounds.incrementAndGet()
        if round <= Runtime.MaxOptimisticRounds then relabel(attempt, s"after-$round")
        else IO.unit
      }
      for
        owner <- attempt.owner
        decision <- attempt.runtime.currentDb.map(new TrackingDb(_))
        _ = decision.db.view[SettledReceipt].all
        settled <- attempt
          .settlement(EffectSettlement.Seams(beforeAppend = writeEachOptimisticRound))
          .settleSucceeded(
            attempt.succeeded,
            stampLabel(attempt, runs),
            attempt.expected(),
            owner.map(_.copy(decidedFrom = Some(decision))),
            principal
          )
        (effect, job, label) <- attempt.stateOf
      yield
        assertEquals(settled, Settlement.Settled(None))
        assertEquals(runs.get(), Runtime.MaxOptimisticRounds + 1)
        assertEquals(label, s"after-${Runtime.MaxOptimisticRounds}|sent")
        assert(effect.status.isSent, effect.status.toString)
        assert(job.status.isSucceeded, job.status.toString)
    }

  test("a decision whose own read changed is stale and commits nothing"):
    withOpenAttempt { attempt =>
      val runs = new AtomicInteger(0)
      val rounds = new AtomicInteger(0)
      val writeOnce = IO.defer {
        if rounds.incrementAndGet() == 1 then relabel(attempt, "after") else IO.unit
      }
      for
        owner <- attempt.owner
        decision <- attempt.runtime.currentDb.map(new TrackingDb(_))
        _ = decision.db.view[SettledAccount].find(attempt.account)
        settled <- attempt
          .settlement(EffectSettlement.Seams(beforeAppend = writeOnce))
          .settleSucceeded(
            attempt.succeeded,
            stampLabel(attempt, runs),
            attempt.expected(),
            owner.map(_.copy(decidedFrom = Some(decision))),
            principal
          )
        (effect, job, label) <- attempt.stateOf
      yield
        assertEquals(settled, Settlement.Stale)
        assertEquals(runs.get(), 1)
        assertEquals(label, "after")
        assertEquals(effect.status, EffectStatus.Attempting)
        assert(job.status.isAttempting, job.status.toString)
    }

  test("an owned carrier settles the provider outcome alone once its lease expired"):
    withOpenAttempt { attempt =>
      val runs = new AtomicInteger(0)
      val fallbacks = new AtomicInteger(0)
      val countFallback = IO(fallbacks.incrementAndGet()).void
      for
        owner <- attempt.owner
        _ <- IO(attempt.clock.addAndGet(leaseMs + 1L))
        settled <- attempt
          .settlement(EffectSettlement.Seams(beforeKnownSuccessFallback = countFallback))
          .settleSucceeded(
            attempt.succeeded,
            stampLabel(attempt, runs),
            attempt.expected(),
            owner,
            principal
          )
        (effect, job, label) <- attempt.stateOf
      yield
        val reason =
          "provider succeeded after carrier ownership was lost; local completion requires repair"
        assertEquals(reasonOf(settled), Some(reason))
        assert(effect.status.isSent, effect.status.toString)
        assertEquals(effect.localCompletionFailure.map(_.reason), Some(reason))
        assert(job.status.isSucceeded, job.status.toString)
        assertEquals(label, "before")
        assertEquals(fallbacks.get(), 1)
    }

  test("a compensation that throws still commits the always drafts with a repair mark"):
    withOpenAttempt { attempt =>
      val failure = attempt.failed()
      for
        owner <- attempt.liveOwner
        always <- attempt.relabelDraft("compensated")
        settled <- attempt
          .settlement()
          .settleFailed(
            failure,
            _ => IO.raiseError(new IllegalStateException("hook crashed")),
            List(always),
            attempt.expected(),
            owner,
            JobPrincipal.anonymous
          )
        (effect, job, label) <- attempt.stateOf
      yield
        val reason = "terminal or reconciliation hook threw: IllegalStateException: hook crashed"
        assertEquals(settled, Settlement.Settled(Some(LocalFailure(reason, failure.at))))
        assertEquals(label, "compensated")
        assert(effect.status.isFailed, effect.status.toString)
        assertEquals(effect.localCompletionFailure.map(_.reason), Some(reason))
        assert(job.status.isFailed, job.status.toString)
    }

  test("rejected compensation then a lost lease settles nothing, for recovery to decide"):
    withOpenAttempt { attempt =>
      val failure = attempt.failed(bookkeepingFailure = Some("bookkeeping failed"))
      val compensation =
        (_: TypedDb[Any]) => IO(attempt.expireLeaseAfterNextAppend.set(true)).as(Right(List(ghost)))
      for
        owner <- attempt.liveOwner
        settled <- attempt
          .settlement()
          .settleFailed(
            failure,
            compensation,
            Nil,
            attempt.expected(),
            owner,
            JobPrincipal.anonymous
          )
        (effect, job, _) <- attempt.stateOf
        state <- attempt.runtime.state
      yield
        assertEquals(settled, Settlement.Unsettled)
        assertEquals(effect.status, EffectStatus.Attempting)
        assertEquals(effect.localCompletionFailure, None)
        assert(job.status.isAttempting, job.status.toString)
        assert(!state.contains(EntityName("ghost")))
    }

  test("the carrier and the repair mark close at the outcome's time"):
    withOpenAttempt { attempt =>
      val closedAt = Instant.ofEpochMilli(attempt.clock.get()).plusSeconds(10L)
      val success = EffectOutcome.Succeeded(attempt.effect, 1, closedAt, attempt.carrierAttempt)
      for
        owner <- attempt.owner
        settled <- attempt
          .settlement()
          .settleSucceeded(success, _ => List(ghost), attempt.expected(), owner, principal)
        (effect, job, _) <- attempt.stateOf
      yield
        assertEquals(settled, Settlement.Settled(Some(LocalFailure(ghostReason, closedAt))))
        assertEquals(job.status, JobStatus.Succeeded(closedAt))
        assertEquals(effect.localCompletionFailure.map(_.at), Some(closedAt))
    }

  test("a park's repair mark is never earlier than the park's detection"):
    withOpenAttempt { attempt =>
      for
        (onceId, onceJob) <- attempt.request(SettleOnceRequested(attempt.account))
        claimed <- attempt.claim(onceId, onceJob)
        decidedAt = Instant.ofEpochMilli(attempt.clock.get())
        detectedAt = decidedAt.plusSeconds(10L)
        parked: EventDraft.EffectNeedsManualReconciliation = EventDraft
          .EffectNeedsManualReconciliation(
            onceId,
            1,
            ManualParkReason.Unconsultable(ParkCause.NoAnswer),
            "outcome unknown",
            detectedAt,
            None
          )
        failure = EffectOutcome.Failed(
          EffectOutcome.Failed.Closing.Park(None, parked),
          "outcome unknown",
          decidedAt,
          Some("bookkeeping failed"),
          CarrierAttempt(claimed.id, 1)
        )
        owner <- attempt
          .ownedAttempt(claimed, attempt.leaseUntil)
          .map(EffectSettlement.Owner(_))
        settled <- attempt
          .settlement()
          .settleFailed(
            failure,
            _ => IO.pure(Right(Nil)),
            Nil,
            ExpectedEffect(
              onceId,
              EffectStatus.Attempting,
              ExecutionLink.Attempting(CarrierAttempt(claimed.id, 1)),
              true
            ),
            owner,
            JobPrincipal.anonymous
          )
        effect <- attempt.effectState(onceId)
        job <- attempt.jobState(claimed.id)
      yield
        assertEquals(
          settled,
          Settlement.Settled(Some(LocalFailure("bookkeeping failed", detectedAt)))
        )
        assertEquals(effect.localCompletionFailure.map(_.at), Some(detectedAt))
        assertEquals(job.status, JobStatus.Failed("outcome unknown", detectedAt))
    }

  test("a retrying failure keeps its carrier, runs no compensation and leaves no repair mark"):
    withOpenAttempt { attempt =>
      val at = Instant.ofEpochMilli(attempt.clock.get())
      val retryAt = at.plusSeconds(60L)
      val runs = new AtomicInteger(0)
      val failure = EffectOutcome.Failed(
        EffectOutcome.Failed.Closing.Retry(
          EventDraft.EffectAttemptFailed(attempt.effect, 1, "busy", at, Some(retryAt), false),
          retryAt
        ),
        "busy",
        at,
        Some("bookkeeping failed"),
        attempt.carrierAttempt
      )
      for
        owner <- attempt.liveOwner
        settled <- attempt
          .settlement()
          .settleFailed(
            failure,
            _ => IO(runs.incrementAndGet()).as(Right(List(ghost))),
            Nil,
            attempt.expected(),
            owner,
            JobPrincipal.anonymous
          )
        (effect, job, _) <- attempt.stateOf
        events <- EventStore.readAll(attempt.dbPath)
      yield
        assertEquals(settled, Settlement.Settled(Some(LocalFailure("bookkeeping failed", at))))
        assertEquals(runs.get(), 0)
        assertEquals(effect.localCompletionFailure, None)
        assertEquals(job.status, JobStatus.Retrying(retryAt))
        assertEquals(
          events.collect { case failed: Event.EffectAttemptFailed => failed.carrierClose },
          List(None)
        )
    }

  test("a failure settled alone whose append may have committed is ambiguous"):
    withOpenAttempt { attempt =>
      val failure = attempt.failed()
      val lostAck = new IllegalStateException("commit acknowledgement lost")
      val raising = new InternalAppend(attempt.runtime, attempt.now, _ => IO.raiseError(lostAck))
      for
        owner <- attempt
          .ownedAttempt(attempt.job, attempt.leaseUntil, raising)
          .map(EffectSettlement.Owner(_))
        settled <- new EffectSettlement(attempt.runtime, raising, attempt.now)
          .settleFailed(
            failure,
            _ => IO.pure(Right(List(ghost))),
            Nil,
            attempt.expected(),
            owner,
            JobPrincipal.anonymous
          )
        (effect, _, _) <- attempt.stateOf
      yield
        assertEquals(settled, Settlement.Ambiguous(LocalFailure(ghostReason, failure.at), lostAck))
        assert(effect.status.isFailed, effect.status.toString)
    }

  test("a rejection raised after the outcome committed is ambiguous, never refused"):
    withOpenAttempt { attempt =>
      val failure = attempt.failed()
      val raised = CommandRejectedError(Nil)
      val raising = new InternalAppend(attempt.runtime, attempt.now, _ => IO.raiseError(raised))
      for
        owner <- attempt
          .ownedAttempt(attempt.job, attempt.leaseUntil, raising)
          .map(EffectSettlement.Owner(_))
        settled <- new EffectSettlement(attempt.runtime, raising, attempt.now)
          .settleFailed(
            failure,
            _ => IO.pure(Right(List(ghost))),
            Nil,
            attempt.expected(),
            owner,
            JobPrincipal.anonymous
          )
        (effect, _, _) <- attempt.stateOf
      yield
        assertEquals(settled, Settlement.Ambiguous(LocalFailure(ghostReason, failure.at), raised))
        assert(effect.status.isFailed, effect.status.toString)
    }

  test("a failure closing names its drafts, and only a closing that runs a hook can be repaired"):
    val at = Instant.EPOCH
    val retryAt = at.plusSeconds(60L)
    val effect = RefTo[TrackedEffect]("effect-a")
    val producerAttempt = CarrierAttempt(RefTo[TrackedJob]("job-a"), 1)
    val carrierClose = CarrierClose.ProducedBy(producerAttempt)
    def attemptFailed(retryAt: Option[Instant]): EventDraft.EffectAttemptFailed =
      EventDraft.EffectAttemptFailed(effect, 1, "declined", at, retryAt, false)
    val parked: EventDraft.EffectNeedsManualReconciliation =
      EventDraft.EffectNeedsManualReconciliation(
        effect,
        1,
        ManualParkReason.Unconsultable(ParkCause.CannotRunHandler),
        "declined",
        at,
        None
      )
    def failed(closing: EffectOutcome.Failed.Closing) =
      EffectOutcome.Failed(closing, "declined", at, None, producerAttempt)

    val retrying = failed(EffectOutcome.Failed.Closing.Retry(attemptFailed(Some(retryAt)), retryAt))
    val terminal =
      failed(EffectOutcome.Failed.Closing.Terminal(attemptFailed(None), Some(declinedFailure)))
    val terminalWithoutHook =
      failed(EffectOutcome.Failed.Closing.Terminal(attemptFailed(None), None))
    val parkedAfterFailure =
      failed(EffectOutcome.Failed.Closing.Park(Some(attemptFailed(None)), parked))
    val parkedAlone = failed(EffectOutcome.Failed.Closing.Park(None, parked))
    assertEquals(retrying.retryAt, Some(retryAt))
    assertEquals(retrying.repairTarget, None)
    assertEquals(terminal.retryAt, None)
    assertEquals(terminal.repairTarget, Some(RepairTarget.of(attemptFailed(None))))
    assertEquals(terminalWithoutHook.repairTarget, None)
    assertEquals(terminalWithoutHook.repairMark("its hook did not run", at), None)
    assertEquals(
      terminal.repairMark("its hook did not run", at),
      Some(
        EventDraft.EffectLocalCompletionRejected(
          effect,
          1,
          "its hook did not run",
          at
        ): EventDraft.EffectLocalCompletionRejected
      )
    )
    assertEquals(parkedAfterFailure.effect, effect)
    assertEquals(parkedAfterFailure.repairTarget, Some(RepairTarget.of(parked)))
    assertEquals(parkedAlone.repairTarget, Some(RepairTarget.of(parked)))
    assertEquals(retrying.drafts(carrierClose), List(attemptFailed(Some(retryAt))))
    assertEquals(
      terminal.drafts(carrierClose),
      List(attemptFailed(None).copy(carrierClose = Some(carrierClose)))
    )
    assertEquals(
      parkedAfterFailure.drafts(carrierClose),
      List(attemptFailed(None).copy(carrierClose = Some(carrierClose)), parked)
    )
    assertEquals(
      parkedAlone.drafts(carrierClose),
      List(parked.copy(carrierClose = Some(carrierClose)))
    )
    val closedTerminal = EffectOutcome.Failed.Closing.Terminal(
      attemptFailed(None).copy(carrierClose = Some(carrierClose)),
      Some(declinedFailure)
    )
    intercept[IllegalArgumentException](
      EffectOutcome.Failed(closedTerminal, "declined", at, None, producerAttempt)
    ): Unit

  private val skippedHook = "its hook did not run: account gone"

  private val declinedFailure: TerminalFailure[Json] =
    TerminalFailure.Known(Json.fromString("declined"))(1)

  private def uninvokedPark(
      attempt: OpenAttempt,
      isAdmitted: Boolean
  ): IO[(Settlement, TrackedEffect, TrackedJob)] =
    for
      _ <- IO(attempt.clock.addAndGet(leaseMs + 1L))
      at <- attempt.now
      park = EffectOutcome.Failed(
        EffectOutcome.Failed.Closing.Park(
          None,
          EventDraft.EffectNeedsManualReconciliation(
            attempt.effect,
            1,
            ManualParkReason.Unconsultable(ParkCause.RetriesEndedAfterNoAnswer),
            "account gone",
            at
          )
        ),
        "account gone",
        at,
        None,
        CarrierAttempt(attempt.job.id, 2)
      )
      start = UninvokedStart(
        EventDraft
          .JobAttempted(attempt.job.id, 2, Some(workerId), at, Some(at.plusMillis(leaseMs))),
        EventDraft.JobFailed(attempt.job.id, 2, "account gone", at, None),
        (_, _) => IO.pure(isAdmitted)
      )
      settled <- attempt.settlement().settleUninvoked(park, skippedHook, attempt.expected(), start)
      (effect, job, _) <- attempt.stateOf
    yield (settled, effect, job)

  test("an attempt that cannot run its handler claims, parks and marks in one write"):
    withOpenAttempt { attempt =>
      (for
        before <- EventStore.readAll(attempt.dbPath)
        (settled, effect, job) <- uninvokedPark(attempt, isAdmitted = true)
        after <- EventStore.readAll(attempt.dbPath)
      yield (settled, effect, job, after.drop(before.size))).map {
        (settled, effect, job, written) =>
          val claim = written.collect {
            case claimed: Event.JobAttempted if claimed.attemptNumber == 2 => claimed.envelope.txn
          }
          val park = written.collect { case parked: Event.EffectNeedsManualReconciliation =>
            parked.envelope.txn
          }
          val mark = written.collect { case marked: Event.EffectLocalCompletionRejected =>
            marked.envelope.txn
          }
          assertEquals(claim.size, 1)
          assertEquals(park, claim)
          assertEquals(mark, claim)
          assertEquals(reasonOf(settled), Some(skippedHook))
          effect.status match
            case EffectStatus.NeedsManualReconciliation(parkReason, _, _) =>
              assertEquals(
                parkReason,
                ManualParkReason.Unconsultable(ParkCause.RetriesEndedAfterNoAnswer)
              )
            case other => fail(s"expected NeedsManualReconciliation, got $other")
          assertEquals(effect.localCompletionFailure.map(_.reason), Some(skippedHook))
          assertEquals(effect.execution, ExecutionLink.Idle)
          assertEquals(job.attempts.map(_.attemptNumber), List(1, 2))
          assert(job.status.isInstanceOf[JobStatus.Failed], job.status.toString)
      }
    }

  test("an attempt that cannot run its handler and is no longer admitted writes nothing"):
    withOpenAttempt { attempt =>
      uninvokedPark(attempt, isAdmitted = false).map { (settled, effect, job) =>
        assertEquals(settled, Settlement.Unsettled)
        assertEquals(effect.status, EffectStatus.Attempting)
        assertEquals(effect.localCompletionFailure, None)
        assertEquals(job.attempts.map(_.attemptNumber), List(1))
      }
    }

  test("a claim that does not name one effect and its carrier raises before writing"):
    withOpenAttempt { attempt =>
      for
        (second, secondJob) <- attempt.request(SettleRequested(attempt.account))
        secondClaimed <- attempt.claim(second, secondJob)
        own <- attempt.ownedAttempt(attempt.job, attempt.leaseUntil)
        generic <- attempt.ownedAttempt(attempt.job.copy(jobType = "generic"), attempt.leaseUntil)
        before <- EventStore.readAll(attempt.dbPath)
        crossing = EffectOutcome.Succeeded(second, 1, attempt.succeeded.at, attempt.carrierAttempt)
        crossed = ExpectedEffect(
          second,
          EffectStatus.Attempting,
          ExecutionLink.Attempting(CarrierAttempt(secondClaimed.id, 1)),
          true
        )
        foreignCarrier =
          ExpectedEffect(
            attempt.effect,
            EffectStatus.Attempting,
            ExecutionLink.Attempting(CarrierAttempt(secondClaimed.id, 1)),
            true
          )
        settlement = attempt.settlement()
        results <- List(
          settlement.settleSucceeded(
            crossing,
            _ => Nil,
            crossed,
            Some(EffectSettlement.Owner(own)),
            principal
          ),
          settlement.settleOutcomeOnly(
            crossing,
            "bookkeeping failed",
            crossed,
            Some(EffectSettlement.Owner(own))
          ),
          settlement.settleOutcomeOnly(
            attempt.succeeded,
            "bookkeeping failed",
            attempt.expected(),
            Some(EffectSettlement.Owner(generic))
          ),
          settlement.settleOutcomeOnly(crossing, "bookkeeping failed", attempt.expected(), None),
          settlement
            .settleOutcomeOnly(
              attempt.succeeded,
              "bookkeeping failed",
              foreignCarrier,
              Some(EffectSettlement.Owner(own))
            )
        ).traverse(_.attempt.map(_.left.map(_.getMessage)))
        after <- EventStore.readAll(attempt.dbPath)
        (effect, job, _) <- attempt.stateOf
        secondEffect <- attempt.effectState(second)
        secondJobState <- attempt.jobState(secondClaimed.id)
      yield
        assertEquals(
          results,
          List(
            Left(s"carrier of effect ${attempt.effect.value} cannot settle effect ${second.value}"),
            Left(s"carrier of effect ${attempt.effect.value} cannot settle effect ${second.value}"),
            Left(s"job ${attempt.job.id.value} is not an effect execution"),
            Left(s"settlement expected effect ${attempt.effect.value}, not ${second.value}"),
            Left(
              s"job ${attempt.job.id.value} is not the carrier of " +
                s"${ExecutionLink.Attempting(CarrierAttempt(secondClaimed.id, 1))}"
            )
          )
        )
        assertEquals(after.size, before.size)
        assertEquals(effect.status, EffectStatus.Attempting)
        assert(job.status.isAttempting, job.status.toString)
        assertEquals(secondEffect.status, EffectStatus.Attempting)
        assert(secondJobState.status.isAttempting, secondJobState.toString)
    }

  test("the writer rejects closing an effect without closing its active carrier"):
    withOpenAttempt { attempt =>
      for
        closed <- attempt.append
          .lifecycleWhen(
            (_, _) => IO.pure(true),
            List(
              EventDraft.EffectAttemptSucceeded(attempt.effect, 1, attempt.succeeded.at)
            ),
            causation = None,
            principal = JobPrincipal.unprivilegedSystem
          )
          .attempt
        (effect, job, _) <- attempt.stateOf
      yield
        closed match
          case Left(rejected: CommandRejectedError) =>
            assert(
              JobError
                .rejectionReason(rejected)
                .contains("must name the carrier attempt that produced it"),
              JobError.rejectionReason(rejected)
            )
          case other => fail(s"expected the writer to reject the batch, got $other")
        assertEquals(effect.status, EffectStatus.Attempting)
        assert(job.status.isAttempting, job.status.toString)
    }
