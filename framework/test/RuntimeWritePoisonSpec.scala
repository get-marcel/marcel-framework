package marcel.test

import java.time.Instant

import cats.effect.{Deferred, IO, Ref, Resource}
import fs2.Stream
import io.circe.Json
import io.circe.syntax.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.db.EntityTables
import marcel.runtime.store.{EventStore, LoggedEvents, Shipper}
import marcel.server.*
import marcel.jobs.*
import marcel.effects.CommandPortRegistry
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}
import scala.concurrent.duration.*

class RuntimeWritePoisonSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 30.seconds

  private val member = EntityDef[Json](
    EntityName("member"),
    Map("name" -> FieldDef.Str(required = true))
  )
  private val pulse = EntityDef[Json](
    EntityName("pulse"),
    Map("value" -> FieldDef.Str(required = true)),
    ephemeral = true
  )

  final case class PoisonJob(value: String) derives MarcelCodec

  private def opts(path: java.nio.file.Path): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      dbPath = path,
      entities = List(member, pulse),
      commandPorts = CommandPortRegistry(()),
      ports = (),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = io.circe.Encoder.encodeUnit,
      startJobWorker = false
    )

  private def createMember(name: String): EventDraft =
    EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString(name)))

  private def createPulse(value: String): EventDraft =
    EventDraft.EntityCreated(EntityName("pulse"), Map("value" -> Json.fromString(value)))

  private def requestJob(value: String): EventDraft =
    EventDraft.JobRequested(
      jobType = "PoisonJob",
      payload = PoisonJob(value).asJson,
      context = Nil,
      runAt = Instant.EPOCH,
      groupKey = value
    )

  private type SeqRange = Option[(Long, Long)]

  private def appending(durableStore: EventStore)(answer: SeqRange => IO[SeqRange]): EventStore =
    new EventStore:
      private[marcel] def readAdminPage(
          durableCursor: EventId,
          query: Runtime.OperatorEventLogQuery
      ) = IO.pure(Nil)
      def readAll = durableStore.readAll
      def eventsSince(cursor: EventId) = durableStore.eventsSince(cursor)
      private[marcel] def readRecordHistory[E](
          entityDef: EntityDef[E],
          ref: RefTo[E],
          cursor: EventId
      ) = durableStore.readRecordHistory(entityDef, ref, cursor)
      private[marcel] def readCommand(id: ClientReqId) = durableStore.readCommand(id)
      private[marcel] def positionOf(cursor: EventId) = durableStore.positionOf(cursor)
      private[marcel] def rowWrites(row: RowKey, afterSeq: Long, lastSeq: Long) =
        durableStore.rowWrites(row, afterSeq, lastSeq)
      private[marcel] def transactionsOf(ids: List[ClientReqId]) = durableStore.transactionsOf(ids)
      private[marcel] def writesToDeleted(entity: EntityName, afterSeq: Long, limit: Int) =
        durableStore.writesToDeleted(entity, afterSeq, limit)
      private[marcel] def eventCount = durableStore.eventCount
      private[marcel] def readPage(afterSeq: Long, limit: Int) =
        durableStore.readPage(afterSeq, limit)
      def replaceAfter(seq: Long, events: Stream[IO, Event]) =
        durableStore.replaceAfter(seq, events)
      private[marcel] def entityTables(tables: EntityTables) = durableStore.entityTables(tables)
      private[marcel] def tableReads = durableStore.tableReads
      def append(events: List[Event]) = durableStore.append(events).flatMap(answer)

  test("durable-before-ack append error poisons without state advance; restart replays once"):
    for
      path <- IO(JFiles.createTempFile("runtime-poison-append-", ".db"))
      failed = new AtomicBoolean(false)
      first <- EventStore.open(path).use { durableStore =>
        val ambiguous = appending(durableStore)(range =>
          IO.raiseWhen(failed.compareAndSet(false, true))(
            new RuntimeException("ack lost after durable commit")
          ).as(range)
        )
        for
          fatal <- Deferred[IO, Throwable]
          observed <- Runtime
            .create(
              opts(path).copy(
                eventStoreOverride = Some(ambiguous),
                fatalWriteSignal = Some(fatal)
              )
            )
            .use { runtime =>
              for
                firstWrite <- runtime.append(createMember("first")).attempt
                signaled <- fatal.get.timeout(2.seconds)
                inMemory <- runtime.writerDb.map(db => rowsInMemory(db.rawDb))
                later <- runtime.append(createMember("forbidden")).attempt
                persisted <- durableStore.readAll
              yield (firstWrite, signaled, inMemory, later, persisted)
            }
        yield observed
      }
      _ = assert(first._1.isLeft)
      _ = assertEquals(first._2.getMessage, "ack lost after durable commit")
      _ = assertEquals(first._3.getOrElse(EntityName("member"), Map.empty).size, 0)
      _ = assert(first._4.left.exists(_.isInstanceOf[Runtime.WritePoisonedException]))
      _ = assertEquals(first._5.count(_.isInstanceOf[Event.EntityCreated]), 1)
      _ <- Runtime.create(opts(path)).use { restarted =>
        for
          replayed <- restarted.state
          _ = assertEquals(replayed.getOrElse(EntityName("member"), Map.empty).size, 1)
          _ <- restarted.append(createMember("after-restart"))
          after <- restarted.state
        yield assertEquals(after.getOrElse(EntityName("member"), Map.empty).size, 2)
      }
    yield ()

  test("a logged range that does not fit its events is never shipped and stops the writer"):
    for
      path <- IO(JFiles.createTempFile("runtime-poison-range-", ".db"))
      isWidening <- Ref.of[IO, Boolean](false)
      shippedNames <- Ref.of[IO, List[Json]](Nil)
      shipper = new Shipper:
        def ship(logged: LoggedEvents) =
          shippedNames.update(_ ++ logged.events.collect { case created: Event.EntityCreated =>
            created.data("name")
          })
      writes <- EventStore.open(path).use { durableStore =>
        val widening = appending(durableStore)(range =>
          isWidening.get.map(if _ then range.map((first, last) => (first, last + 1)) else range)
        )
        Runtime
          .create(
            opts(path).copy(eventStoreOverride = Some(widening), shipperOverride = Some(shipper))
          )
          .use { runtime =>
            for
              fitting <- runtime.append(createMember("fitting")).attempt
              _ <- isWidening.set(true)
              widened <- runtime.append(createMember("widened")).attempt
              later <- runtime.append(createMember("later")).attempt
            yield (fitting, widened, later)
          }
      }
      shipped <- shippedNames.get
    yield
      val (fitting, widened, later) = writes
      assert(fitting.isRight)
      assert(widened.left.exists(_.isInstanceOf[IllegalStateException]), widened)
      assert(later.left.exists(_.isInstanceOf[Runtime.WritePoisonedException]), later)
      assertEquals(shipped, List(Json.fromString("fitting")))

  test("post-fsync handoff error poisons and a later write cannot create a second local batch"):
    val boom = new RuntimeException("handoff failed after fsync")
    for
      path <- IO(JFiles.createTempFile("runtime-poison-handoff-", ".db"))
      fatal <- Deferred[IO, Throwable]
      result <- Runtime
        .create(
          opts(path).copy(
            beforeShipQueueHandoff = IO.raiseError(boom),
            fatalWriteSignal = Some(fatal)
          )
        )
        .use { runtime =>
          for
            first <- runtime.append(createMember("durable")).attempt
            signaled <- fatal.get.timeout(2.seconds)
            second <- runtime.append(createMember("must-not-append")).attempt
          yield (first, signaled, second)
        }
      persisted <- EventStore.open(path).use(_.readAll)
    yield
      assert(result._1.isLeft)
      assertEquals(result._2, boom)
      assert(result._3.left.exists(_.isInstanceOf[Runtime.WritePoisonedException]))
      assertEquals(persisted.count(_.isInstanceOf[Event.EntityCreated]), 1)

  test("ship failure poisons before admission reopens and blocks a later local batch"):
    val boom = new RuntimeException("S3 fence lost")
    val shipper = new Shipper:
      def ship(logged: LoggedEvents) = IO.raiseError(boom)
    for
      path <- IO(JFiles.createTempFile("runtime-poison-ship-", ".db"))
      fatal <- Deferred[IO, Throwable]
      writes <- Runtime
        .create(
          opts(path).copy(shipperOverride = Some(shipper), fatalWriteSignal = Some(fatal))
        )
        .use { runtime =>
          for
            first <- runtime.append(createMember("first")).attempt
            _ <- fatal.get.timeout(2.seconds)
            second <- runtime.append(createMember("second")).attempt.timeout(2.seconds)
          yield (first, second)
        }
      persisted <- EventStore.open(path).use(_.readAll)
    yield
      assert(writes._1.isLeft)
      assert(writes._2.left.exists(_.isInstanceOf[Runtime.WritePoisonedException]))
      assertEquals(persisted.count(_.isInstanceOf[Event.EntityCreated]), 1)

  test("writer blocked on the sole ship admission permit is promptly cancelable without a leak"):
    for
      shipStarted <- Deferred[IO, Unit]
      releaseShip <- Deferred[IO, Unit]
      secondAtAdmission <- Deferred[IO, Unit]
      shipCount <- Ref.of[IO, Int](0)
      admissionCount <- Ref.of[IO, Int](0)
      path <- IO(JFiles.createTempFile("runtime-poison-admission-cancel-", ".db"))
      shipper = new Shipper:
        def ship(logged: LoggedEvents) =
          shipCount.updateAndGet(_ + 1).flatMap {
            case 1 => shipStarted.complete(()).void *> releaseShip.get
            case _ => IO.unit
          }
      admissionHook = admissionCount.updateAndGet(_ + 1).flatMap {
        case 2 => secondAtAdmission.complete(()).void
        case _ => IO.unit
      }
      _ <- Runtime
        .create(
          opts(path).copy(
            shipperOverride = Some(shipper),
            shipQueueMaxInflight = 1,
            beforeShipQueueAdmission = admissionHook
          )
        )
        .use { runtime =>
          for
            first <- runtime.append(createMember("holds-permit")).start
            _ <- shipStarted.get.timeout(2.seconds)
            blocked <- runtime.append(createMember("cancelled")).start
            // The barrier runs inside ShipQueue.admit immediately before poll(admission.acquire).
            // The first batch still holds the only permit, so the next raw operation is the
            // cancelable wait being exercised — no timing sleep is needed.
            _ <- secondAtAdmission.get.timeout(2.seconds)
            cancelledPromptly <- blocked.cancel.as(true).timeoutTo(500.millis, IO.pure(false))
            _ <- releaseShip.complete(())
            _ <- first.joinWithNever.timeout(2.seconds)
            blockedOutcome <- blocked.join.timeout(2.seconds)
            _ <- runtime.append(createMember("after-cancel")).timeout(2.seconds)
            state <- runtime.state
          yield
            assert(cancelledPromptly, "a writer waiting for admission must remain cancelable")
            assert(blockedOutcome.isCanceled)
            assertEquals(
              state.getOrElse(EntityName("member"), Map.empty).size,
              2,
              "cancellation must not leak the sole permit or commit the canceled write"
            )
        }
    yield ()

  test("cancellation during the masked ship admission handoff releases the acquired permit"):
    for
      shipStarted <- Deferred[IO, Unit]
      releaseShip <- Deferred[IO, Unit]
      secondAcquired <- Deferred[IO, Unit]
      releaseHandoff <- Deferred[IO, Unit]
      cancelStarted <- Deferred[IO, Unit]
      cancelFinished <- Deferred[IO, Unit]
      shipCount <- Ref.of[IO, Int](0)
      rawAdmissionCount <- Ref.of[IO, Int](0)
      path <- IO(JFiles.createTempFile("runtime-poison-admission-handoff-cancel-", ".db"))
      shipper = new Shipper:
        def ship(logged: LoggedEvents) =
          shipCount.updateAndGet(_ + 1).flatMap {
            case 1 => shipStarted.complete(()).void *> releaseShip.get
            case _ => IO.unit
          }
      rawAdmissionHook = rawAdmissionCount.updateAndGet(_ + 1).flatMap {
        case 2 => secondAcquired.complete(()).void *> releaseHandoff.get
        case _ => IO.unit
      }
      _ <- Runtime
        .create(
          opts(path).copy(
            shipperOverride = Some(shipper),
            afterRawShipQueueAdmission = rawAdmissionHook
          )
        )
        .use { runtime =>
          for
            first <- runtime.append(createMember("releases-permit")).start
            _ <- shipStarted.get.timeout(2.seconds)
            canceled <- runtime.append(createMember("canceled-at-handoff")).start
            _ <- releaseShip.complete(())
            _ <- first.joinWithNever.timeout(2.seconds)
            _ <- secondAcquired.get.timeout(2.seconds)
            canceler <- (cancelStarted.complete(()).void *> canceled.cancel <*
              cancelFinished.complete(()).void).start
            _ <- cancelStarted.get *> IO.cede
            stillMasked <- cancelFinished.tryGet
            _ <- releaseHandoff.complete(())
            _ <- canceler.joinWithNever.timeout(2.seconds)
            canceledOutcome <- canceled.join.timeout(2.seconds)
            _ <- runtime.append(createMember("after-handoff-cancel")).timeout(2.seconds)
            state <- runtime.state
          yield
            assertEquals(stillMasked, None, "cancellation must wait for the masked handoff")
            assert(canceledOutcome.isCanceled)
            assertEquals(
              state.getOrElse(EntityName("member"), Map.empty).size,
              2,
              "the bracket finalizer must recover the permit after a pending cancellation"
            )
        }
    yield ()

  test("ship poison wins the writer lock before an already-admitted second writer appends"):
    val boom = new RuntimeException("ship A lost its fence")
    for
      shipStarted <- Deferred[IO, Unit]
      failShip <- Deferred[IO, Unit]
      secondAdmitted <- Deferred[IO, Unit]
      releaseSecond <- Deferred[IO, Unit]
      admissionCount <- Ref.of[IO, Int](0)
      fatal <- Deferred[IO, Throwable]
      path <- IO(JFiles.createTempFile("runtime-poison-linearization-", ".db"))
      shipper = new Shipper:
        def ship(logged: LoggedEvents) =
          shipStarted.complete(()).void *> failShip.get *> IO.raiseError(boom)
      admissionHook = admissionCount.updateAndGet(_ + 1).flatMap {
        case 2 => secondAdmitted.complete(()).void *> releaseSecond.get
        case _ => IO.unit
      }
      outcomes <- Runtime
        .create(
          opts(path).copy(
            shipperOverride = Some(shipper),
            fatalWriteSignal = Some(fatal),
            shipQueueMaxInflight = 2,
            afterShipQueueAdmission = admissionHook
          )
        )
        .use { runtime =>
          for
            first <- runtime.append(createMember("A")).attempt.start
            _ <- shipStarted.get.timeout(2.seconds)
            second <- runtime.append(createMember("B")).attempt.start
            _ <- secondAdmitted.get.timeout(2.seconds)
            _ <- failShip.complete(())
            _ <- fatal.get.timeout(2.seconds)
            _ <- releaseSecond.complete(())
            a <- first.joinWithNever
            b <- second.joinWithNever
          yield (a, b)
        }
      persisted <- EventStore.open(path).use(_.readAll)
    yield
      assert(outcomes._1.isLeft)
      assert(outcomes._2.left.exists(_.isInstanceOf[Runtime.WritePoisonedException]))
      assertEquals(
        persisted.count(_.isInstanceOf[Event.EntityCreated]),
        1,
        "writer B passed queue admission but poison won before its EventStore.append"
      )

  test("ship poison also fences an already-admitted ephemeral-only state advance"):
    for
      shipStarted <- Deferred[IO, Unit]
      failShip <- Deferred[IO, Unit]
      ephemeralAdmitted <- Deferred[IO, Unit]
      releaseEphemeral <- Deferred[IO, Unit]
      admissions <- Ref.of[IO, Int](0)
      path <- IO(JFiles.createTempFile("runtime-poison-ephemeral-", ".db"))
      shipper = new Shipper:
        def ship(logged: LoggedEvents) =
          shipStarted.complete(()).void *> failShip.get *>
            IO.raiseError(new RuntimeException("ship failed before ephemeral writer lock"))
      hook = admissions.updateAndGet(_ + 1).flatMap {
        case 2 => ephemeralAdmitted.complete(()).void *> releaseEphemeral.get
        case _ => IO.unit
      }
      outcome <- Runtime
        .create(
          opts(path).copy(
            shipperOverride = Some(shipper),
            shipQueueMaxInflight = 2,
            afterShipQueueAdmission = hook
          )
        )
        .use { runtime =>
          for
            durable <- runtime.append(createMember("durable")).attempt.start
            _ <- shipStarted.get.timeout(2.seconds)
            ephemeral <- runtime.append(createPulse("must-not-project")).attempt.start
            _ <- ephemeralAdmitted.get.timeout(2.seconds)
            _ <- failShip.complete(())
            first <- durable.joinWithNever
            _ <- releaseEphemeral.complete(())
            second <- ephemeral.joinWithNever
            state <- runtime.writerDb.map(_.rawDb)
          yield (first, second, state)
        }
    yield
      assert(outcome._1.isLeft)
      assert(outcome._2.left.exists(_.isInstanceOf[Runtime.WritePoisonedException]))
      assertEquals(outcome._3.getOrElse(EntityName("pulse"), Map.empty).size, 0)

  test("deterministic pre-append validation rejection does not poison the runtime"):
    for
      path <- IO(JFiles.createTempFile("runtime-poison-validation-", ".db"))
      fatal <- Deferred[IO, Throwable]
      result <- Runtime
        .create(opts(path).copy(fatalWriteSignal = Some(fatal)))
        .use { runtime =>
          for
            rejected <- runtime
              .append(EventDraft.EntityCreated(EntityName("member"), Map.empty))
              .attempt
            signal <- fatal.tryGet
            written <- runtime.append(createMember("valid"))
          yield (rejected, signal, written)
        }
    yield
      assert(result._1.left.exists(_.isInstanceOf[CommandRejectedError]))
      assertEquals(result._2, None)
      assert(result._3.isInstanceOf[Event.EntityCreated])

  test("poison blocks a queued job claim before JobAttempted or handler execution"):
    val calls = new AtomicInteger(0)
    val handler = new SingleStepJobHandler[Any, Unit, PoisonJob]("PoisonJob"):
      def handle(job: PoisonJob, ctx: JobCtx, ports: Unit)(using
          db: TypedDb[Any],
          cap: marcel.effects.IdempotentWriteEffect
      ) =
        calls.incrementAndGet()
        Right(Nil)
    for
      ships <- Ref.of[IO, Int](0)
      path <- IO(JFiles.createTempFile("runtime-poison-claim-", ".db"))
      shipper = new Shipper:
        def ship(logged: LoggedEvents) =
          ships.updateAndGet(_ + 1).flatMap { n =>
            if n == 2 then IO.raiseError(new RuntimeException("canonical ship failed"))
            else IO.unit
          }
      _ <- Runtime
        .create(opts(path).copy(jobHandlers = List(handler), shipperOverride = Some(shipper)))
        .use { runtime =>
          for
            _ <- runtime.append(requestJob("claim")) // durable and visible in the ready index
            _ <- runtime.append(createMember("poison")).attempt // next ship poisons the runtime
            worker = new JobWorker[Unit](runtime, Map("PoisonJob" -> handler), ())
            claimed <- worker.tick.attempt.timeout(2.seconds)
            state <- runtime.writerDb.map(_.rawDb)
          yield
            assert(claimed.isLeft)
            assertEquals(calls.get(), 0)
            val jobs = state
              .getOrElse(EntityName("trackedJob"), Map.empty)
              .values
              .flatMap(TrackedJobCodec.decodeFromMap(_).toOption)
            assert(jobs.forall(_.attempts.isEmpty))
        }
    yield ()

  test("poisoned runtime rejects a live job heartbeat after an earlier ship failure"):
    val started = new CountDownLatch(1)
    val release = new CountDownLatch(1)
    val calls = new AtomicInteger(0)
    val handler = new SingleStepJobHandler[Any, Unit, PoisonJob]("PoisonJob"):
      def handle(job: PoisonJob, ctx: JobCtx, ports: Unit)(using
          db: TypedDb[Any],
          cap: marcel.effects.IdempotentWriteEffect
      ) =
        calls.incrementAndGet()
        started.countDown()
        if release.await(5L, TimeUnit.SECONDS) then Right(Nil)
        else Left(JobError.Permanent("release timed out"))
    for
      shipCount <- Ref.of[IO, Int](0)
      fatal <- Deferred[IO, Throwable]
      path <- IO(JFiles.createTempFile("runtime-poison-heartbeat-", ".db"))
      shipper = new Shipper:
        def ship(logged: LoggedEvents) =
          shipCount.updateAndGet(_ + 1).flatMap { n =>
            if n == 3 then IO.raiseError(new RuntimeException("third ship fails")) else IO.unit
          }
      _ <- Runtime
        .create(
          opts(path).copy(
            jobHandlers = List(handler),
            shipperOverride = Some(shipper),
            fatalWriteSignal = Some(fatal)
          )
        )
        .use { runtime =>
          val worker = new JobWorker[Unit](
            runtime,
            Map("PoisonJob" -> handler),
            (),
            leaseMs = 600L,
            heartbeatEveryMs = 150L
          )
          for
            _ <- runtime.append(requestJob("live")) // ship 1: request
            running <- worker.tick.start // ship 2: claim, then handler blocks
            didStart <- IO.blocking(started.await(2L, TimeUnit.SECONDS))
            _ = assert(didStart, "handler did not start")
            failed <- runtime.append(requestJob("poison")).attempt // ship 3 fails
            _ = assert(failed.isLeft)
            _ <- fatal.get.timeout(2.seconds)
            before <- EventStore.open(path).use(_.readAll)
            _ <- IO.sleep(450.millis) // at least three heartbeat opportunities
            after <- EventStore.open(path).use(_.readAll)
            _ <- IO(release.countDown())
            _ <- running.cancel
          yield
            assertEquals(calls.get(), 1)
            assertEquals(
              after.count(_.isInstanceOf[Event.JobLeaseRenewed]),
              before.count(_.isInstanceOf[Event.JobLeaseRenewed]),
              "no heartbeat may append after the runtime is poisoned"
            )
        }
    yield ()

  test("AppRunner fatal supervision releases the server resource and returns the fatal error"):
    val boom = new RuntimeException("fatal write poison")
    for
      fatal <- Deferred[IO, Throwable]
      released <- Ref.of[IO, Boolean](false)
      server = Resource.make(IO.unit)(_ => released.set(true))
      running <- AppRunner.useUntilFatal(server, fatal).attempt.start
      _ <- fatal.complete(boom)
      outcome <- running.joinWithNever
      didRelease <- released.get
    yield
      assertEquals(outcome, Left(boom))
      assert(didRelease, "fatal signal must release the acquired server before IOApp failure")
