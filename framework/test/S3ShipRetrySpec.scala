package marcel.test

import cats.effect.testkit.TestControl
import cats.effect.{Deferred, IO, Ref, Resource}
import cats.syntax.all.*
import io.circe.parser.decode
import io.circe.{Codec, Encoder, Json}
import marcel.boot.*
import marcel.core.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.*
import marcel.server.*
import marcel.effects.{Clock, CommandPortRegistry}
import munit.CatsEffectSuite

import java.nio.file.{Files as JFiles, Path}
import scala.concurrent.duration.*

import FaultyS3Ops.{Call, Fault}

class S3ShipRetrySpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val uuid = "33333333-3333-3333-3333-333333333333"

  private val memberDef = EntityDef[Json](
    name = EntityName("member"),
    fields = Map("name" -> FieldDef.Str(required = true))
  )

  private def member(name: String): EventDraft =
    EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString(name)))

  final case class AddMemberArgs(name: String) derives Codec.AsObject

  private class AddMemberSpec(
      override val name: CommandName,
      val access: AccessRule[Any, Unit, AddMemberArgs, Unit]
  ) extends CommandSpec[Any, Unit, AddMemberArgs, Unit]:
    def validate(args: AddMemberArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: AddMemberArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  private class AddMemberHandler(command: AddMemberSpec)
      extends CommandHandler[Any, Unit, Any, AddMemberArgs, Unit](command):
    def handle(args: AddMemberArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] = Right(List(member(args.name)))

  private val addMemberHandler =
    AddMemberHandler(AddMemberSpec(CommandName("add_member"), AccessRule.public))
  private val addFirstMemberHandler = AddMemberHandler(
    AddMemberSpec(
      CommandName("add_first_member"),
      AccessRule.when((_, context) => !context.db.rawDb.get(memberDef.name).exists(_.nonEmpty))
    )
  )

  private val twoEvents: List[Event] = List("1", "2").map(id =>
    Event.CommandInvoked(
      EventEnvelope(EventId(id), java.time.Instant.EPOCH, TxnId(id)),
      CommandName("X"),
      Map.empty,
      None,
      ClientReqId("r")
    )
  )

  private val down = FaultyS3Ops.down
  private val accessDenied: S3Failure.Rejected = S3Failure.Rejected(403, "AccessDenied")
  private val headKey = s"$uuid/HEAD"

  private final case class Fixture(
      canonical: S3EventLog,
      s3: InMemoryS3Ops,
      seen: S3EventLog,
      faults: Ref[IO, Call => IO[Fault]],
      calls: Ref[IO, List[Call]]
  ):
    def fail(when: Call => Boolean, failure: S3Failure = down): IO[Unit] =
      faults.set(call => IO.pure(if when(call) then Fault.Fail(failure) else Fault.Pass))
    def heal: IO[Unit] = faults.set(_ => IO.pure(Fault.Pass))

    def holdHeadPuts: IO[Deferred[IO, Unit]] =
      Deferred[IO, Unit].flatTap(gate =>
        faults.set(call =>
          if call == Call.Put(headKey) then gate.get.as(Fault.Pass) else IO.pure(Fault.Pass)
        )
      )

    def callCount(matching: Call => Boolean): IO[Int] = calls.get.map(_.count(matching))

    def answerInTurn(matching: Call => Boolean)(faultOnTurn: Int => Fault): IO[Unit] =
      Ref.of[IO, Int](0).flatMap { count =>
        faults.set(call =>
          if matching(call) then count.updateAndGet(_ + 1).map(faultOnTurn)
          else IO.pure(Fault.Pass)
        )
      }

    def headLastSeq: IO[Long] =
      s3.stored(headKey).map { stored =>
        val (bytes, _) = stored.getOrElse(sys.error("HEAD is missing"))
        usableHead(bytes).lastSeq
      }

    def segmentKeys: IO[List[String]] = s3.list("").map(_.filter(_.contains("/seg-")))

    def lease: IO[LeaseBody] =
      s3.stored(s"$uuid/LEASE").map { stored =>
        val (bytes, _) = stored.getOrElse(sys.error("LEASE is missing"))
        decode[LeaseBody](String(bytes, "UTF-8")).toTry.get
      }

    def leaseEtag: IO[String] = s3.stored(s"$uuid/LEASE").map(_.map(_._2).getOrElse(""))

    def members: IO[List[String]] =
      canonical
        .readContiguousTail(uuid)
        .map(_.collect { case created: Event.EntityCreated =>
          created.data("name").asString.getOrElse("")
        })

    def acquireByAnother: IO[AcquireOutcome] =
      IO.realTime.flatMap(now => canonical.acquireOrFail(uuid, "another", now.toMillis, 30_000L))

    def claim(epoch: Long, durableTailSeq: Long = 0L): IO[Head] =
      canonical.claimHeadAt(uuid, epoch, durableTailSeq).map(_.toOption.get)

    def shipperFrom(
        head: Head,
        retry: ShipRetryPolicy = ShipRetryPolicy.Default,
        capacity: HeadCapacity = NoHeadCapacity
    ): IO[S3EventLogShipper] =
      Ref.of[IO, Head](head).map(S3EventLogShipper(uuid, _, IO.pure(retry), seen, capacity))

  private def newFixture: IO[Fixture] =
    for
      (canonical, s3) <- InMemoryS3Ops.fresh
      faults <- Ref.of[IO, Call => IO[Fault]](_ => IO.pure(Fault.Pass))
      calls <- Ref.of[IO, List[Call]](Nil)
      seen = FaultyS3Ops.over(s3)(call => calls.update(call :: _) *> faults.get.flatMap(_(call)))
    yield Fixture(canonical, s3, seen, faults, calls)

  private val freshPath: IO[Path] = IO(JFiles.createTempFile("s3-ship-retry-", ".db"))

  private def writer(
      fixture: Fixture,
      path: Path,
      fatal: Option[Deferred[IO, Throwable]] = None,
      leaseConfig: S3EventLogConfig = S3EventLogConfig(),
      afterCommitAttempt: IO[Unit] = IO.unit
  ): Resource[IO, Runtime[IO, Unit, Unit, Unit]] =
    Runtime.create(
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = Encoder.encodeUnit,
        dbPath = path,
        entities = List(memberDef),
        ports = (),
        handlers = List(addMemberHandler, addFirstMemberHandler),
        appId = Some(uuid),
        s3EventLog = Some(fixture.seen),
        s3LeaseConfig = Some(leaseConfig),
        fatalWriteSignal = fatal,
        afterCommitAttempt = afterCommitAttempt
      )
    )

  private def addMember(
      runtime: Runtime[IO, Unit, Unit, Unit],
      name: String,
      clientReqId: String
  ): IO[List[Event]] =
    runtime.invoke(addMemberHandler, AddMemberArgs(name), clientReqId = ClientReqId(clientReqId))

  private val isHeadPut: Call => Boolean = _ == Call.Put(headKey)

  private val tenSeconds = ShipRetryPolicy(10.seconds, 1.second, 1.second, 1.second)

  test("S3 down for 10 s: the command commits once and the writer keeps writing"):
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        path <- freshPath
        outcome <- writer(fixture, path).use { runtime =>
          for
            startedAt <- IO.monotonic
            _ <- fixture.faults.set(_ =>
              IO.monotonic.map(now =>
                if now - startedAt < 10.seconds then Fault.Fail(down) else Fault.Pass
              )
            )
            first <- addMember(runtime, "A", "request-a")
            elapsed <- IO.monotonic.map(_ - startedAt)
            segmentsAfterOutage <- fixture.segmentKeys
            headAfterOutage <- fixture.headLastSeq
            _ <- addMember(runtime, "B", "request-b")
            headAfterNextWrite <- fixture.headLastSeq
          yield (first.size, elapsed, segmentsAfterOutage.size, headAfterOutage, headAfterNextWrite)
        }
        members <- fixture.members
      yield
        val (firstEvents, elapsed, segments, headAfterOutage, headAfterNextWrite) = outcome
        assertEquals(firstEvents, 2)
        assert(elapsed >= 10.seconds, s"the command returned during the outage, after $elapsed")
        assertEquals(segments, 0)
        assertEquals(headAfterOutage, 2L)
        assertEquals(headAfterNextWrite, 4L)
        assertEquals(members, List("A", "B"))
    )

  test(
    "a HEAD write that lands but answers with an error commits once, and a resend appends nothing"
  ):
    for
      fixture <- newFixture
      path <- freshPath
      outcome <- writer(fixture, path).use { runtime =>
        for
          _ <- fixture.answerInTurn(isHeadPut)(turn =>
            if turn == 1 then Fault.ApplyThenFail(down) else Fault.Pass
          )
          first <- addMember(runtime, "A", "request-a")
          headAfterFirst <- fixture.headLastSeq
          resent <- addMember(runtime, "A", "request-a")
          headAfterResend <- fixture.headLastSeq
          segments <- fixture.segmentKeys
        yield (first, resent, headAfterFirst, headAfterResend, segments.size)
      }
      members <- fixture.members
    yield
      val (first, resent, headAfterFirst, headAfterResend, segments) = outcome
      assertEquals(resent, first)
      assertEquals(headAfterFirst, 2L)
      assertEquals(headAfterResend, 2L)
      assertEquals(segments, 0)
      assertEquals(members, List("A"))

  test("a retry waits for the original publication before applying its changed access rule"):
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        path <- freshPath
        registered <- Deferred[IO, Unit]
        _ <- writer(fixture, path, afterCommitAttempt = registered.complete(()).void).use {
          runtime =>
            def addFirst = runtime.invoke(
              addFirstMemberHandler,
              AddMemberArgs("A"),
              clientReqId = ClientReqId("first-member")
            )
            for
              gate <- fixture.holdHeadPuts
              _ <- (for
                original <- addFirst.start
                _ <- registered.get
                retry <- addFirst.attempt.start
                early <- retry.joinWithNever.map(Option(_)).timeoutTo(1.second, IO.pure(None))
                before <- runtime.publishedState
                _ <- gate.complete(())
                events <- original.joinWithNever
                pendingRetry <- retry.joinWithNever
                settledRetry <- addFirst.attempt
                after <- runtime.publishedState
                members <- fixture.members
              yield
                assertEquals(early, None)
                assertEquals(before.rows.getOrElse(memberDef.name, Map.empty).size, 0)
                assertEquals(events.size, 2)
                List(pendingRetry, settledRetry).foreach {
                  case Left(CommandRejectedError(errors)) =>
                    assertEquals(errors.map(OperationError.code), List("FORBIDDEN"))
                  case other =>
                    fail(s"expected the changed access rule to deny the retry, got $other")
                }
                assertEquals(after.position.revision, before.position.revision.next)
                assertEquals(members, List("A"))
              ).guarantee(gate.complete(()).void)
            yield ()
        }
      yield ()
    )

  private def testInHeadAndInSegment(name: String)(body: HeadCapacity => IO[Unit]): Unit =
    test(s"$name, in HEAD")(body(HeadCapacity.Default))
    test(s"$name, in a segment")(body(NoHeadCapacity))

  private def takeoverStopsAtOnce(claimedSeq: Long, expected: String): IO[Unit] =
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        path <- freshPath
        fatal <- Deferred[IO, Throwable]
        outcome <- writer(fixture, path, Some(fatal)).use { runtime =>
          for
            _ <- addMember(runtime, "A", "request-a")
            _ <- fixture.fail(isHeadPut)
            pending <- addMember(runtime, "B", "request-b").attempt.start
            _ <- IO.sleep(20.seconds)
            _ <- fixture.canonical.claimHeadAt(uuid, epoch = 2L, durableTailSeq = claimedSeq)
            _ <- fixture.heal
            healedAt <- IO.monotonic
            signal <- fatal.get
            stoppedAfter <- IO.monotonic.map(_ - healedAt)
            write <- pending.joinWithNever
          yield (signal.getMessage, stoppedAfter, write.left.map(_.getMessage))
        }
      yield
        val (signal, stoppedAfter, write) = outcome
        assertEquals(signal, s"[ship] $uuid seq 3..4 $expected")
        assertEquals(write, Left(signal))
        assert(stoppedAfter <= 5.seconds, s"the writer kept retrying for $stoppedAfter")
    )

  test("a takeover leaving HEAD below the batch stops the writer at its next try"):
    takeoverStopsAtOnce(
      claimedSeq = 0L,
      "did not commit: HEAD belongs to epoch 2 at seq 2; this writer holds 1"
    )

  test("a takeover moving HEAD past the batch stops the writer at its next try"):
    takeoverStopsAtOnce(
      claimedSeq = 9L,
      "may have committed: HEAD belongs to epoch 2 at seq 9; this writer holds 1"
    )

  testInHeadAndInSegment("a takeover is NotCommitted below the batch and Unknown at or past it"):
    capacity =>
      def shipAfterTakeover(claimedSeq: Long): IO[CommitOutcome] =
        for
          fixture <- newFixture
          head <- fixture.claim(epoch = 1L)
          shipper <- fixture.shipperFrom(head, capacity = capacity)
          _ <- fixture.claim(epoch = 2L, durableTailSeq = claimedSeq)
          outcome <- shipper.commit(logged(1L, twoEvents))
        yield outcome
      for
        below <- shipAfterTakeover(claimedSeq = 1L)
        atBatchEnd <- shipAfterTakeover(claimedSeq = 2L)
      yield
        assertEquals(
          below,
          CommitOutcome.NotCommitted(
            ShipStop.HeadTakenOver(
              1L,
              Head(HeadBody.ofSegments(2L, 1L, SegmentEncoding.Gzip), "etag-3")
            )
          )
        )
        assertEquals(
          atBatchEnd,
          CommitOutcome.Unknown(
            ShipStop.HeadTakenOver(
              1L,
              Head(HeadBody.ofSegments(2L, 2L, SegmentEncoding.Gzip), "etag-3")
            )
          )
        )

  testInHeadAndInSegment("a missing HEAD stops the ship as not committed"): capacity =>
    for
      fixture <- newFixture
      head <- fixture.claim(epoch = 1L)
      shipper <- fixture.shipperFrom(head, capacity = capacity)
      _ <- fixture.s3.deleteAll(List(headKey))
      outcome <- shipper.commit(logged(1L, twoEvents))
    yield assertEquals(outcome, CommitOutcome.NotCommitted(ShipStop.HeadMissing))

  testInHeadAndInSegment("HEAD moved elsewhere on our own epoch leaves the ship unknown"):
    capacity =>
      for
        fixture <- newFixture
        head <- fixture.claim(epoch = 1L)
        shipper <- fixture.shipperFrom(head, capacity = capacity)
        moved <- fixture.canonical.advanceHead(uuid, head, lastSeq = 5L).map(_.toOption.get)
        outcome <- shipper.commit(logged(1L, twoEvents))
      yield assertEquals(outcome, CommitOutcome.Unknown(ShipStop.HeadMoved(head, moved)))

  test("a local HEAD short of the chain stops the ship before any S3 call"):
    for
      fixture <- newFixture
      head <- fixture.claim(epoch = 1L)
      shipper <- fixture.shipperFrom(head)
      outcome <- shipper.commit(logged(3L, twoEvents))
      calls <- fixture.callCount(_ => true)
    yield
      assertEquals(outcome, CommitOutcome.NotCommitted(ShipStop.HeadBehindChain(0L, 2L)))
      assertEquals(calls, 0)

  testInHeadAndInSegment(
    "HEAD write conflicts while HEAD keeps its ETag are retried until the ship commits"
  ): capacity =>
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        head <- fixture.claim(epoch = 1L)
        shipper <- fixture.shipperFrom(head, tenSeconds, capacity)
        _ <- fixture.answerInTurn(isHeadPut)(turn =>
          if turn <= 2 then Fault.Fail(S3Failure.Conflict) else Fault.Pass
        )
        outcome <- shipper.commit(logged(1L, twoEvents))
        headPuts <- fixture.callCount(isHeadPut)
        headLastSeq <- fixture.headLastSeq
      yield
        outcome match
          case CommitOutcome.Committed(committed) => assertEquals(committed.lastSeq, 2L)
          case other => fail(s"the ship ended $other")
        assertEquals(headPuts, 3)
        assertEquals(headLastSeq, 2L)
    )

  testInHeadAndInSegment(
    "a HEAD write without an answer leaves the ship unknown, and may land after the budget"
  ): capacity =>
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        head <- fixture.claim(epoch = 1L)
        shipper <- fixture.shipperFrom(head, tenSeconds, capacity)
        _ <- fixture.answerInTurn(isHeadPut)(turn =>
          if turn == 1 then Fault.FailThenApply(down, after = 20.seconds) else Fault.Fail(down)
        )
        outcome <- shipper.commit(logged(1L, twoEvents))
        headAtStop <- fixture.headLastSeq
        _ <- IO.sleep(15.seconds)
        headLater <- fixture.headLastSeq
      yield
        assertEquals(outcome, CommitOutcome.Unknown(ShipStop.OutOfTime(10.seconds, down)))
        assertEquals((headAtStop, headLater), (0L, 2L))
    )

  testInHeadAndInSegment(
    "a call still running at the deadline ends there, leaving its HEAD write unknown"
  ): capacity =>
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        head <- fixture.claim(epoch = 1L)
        shipper <- fixture.shipperFrom(head, tenSeconds, capacity)
        _ <- fixture.faults.set(call =>
          IO.pure(if isHeadPut(call) then Fault.Slow(by = 1.minute) else Fault.Pass)
        )
        startedAt <- IO.monotonic
        outcome <- shipper.commit(logged(1L, twoEvents))
        elapsed <- IO.monotonic.map(_ - startedAt)
        headReads <- fixture.callCount(_ == Call.Get(headKey))
      yield
        assertEquals(
          outcome,
          CommitOutcome.Unknown(ShipStop.OutOfTime(10.seconds, FaultyS3Ops.timedOut))
        )
        assertEquals((elapsed, headReads), (10.seconds, 0))
    )

  testInHeadAndInSegment(
    "a refused HEAD write stops the ship at once, even when HEAD cannot be read"
  ): capacity =>
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        head <- fixture.claim(epoch = 1L)
        shipper <- fixture.shipperFrom(head, tenSeconds, capacity)
        _ <- fixture.faults.set(call =>
          IO.pure(
            if isHeadPut(call) then Fault.Fail(accessDenied)
            else if call == Call.Get(headKey) then Fault.Fail(down)
            else Fault.Pass
          )
        )
        startedAt <- IO.monotonic
        outcome <- shipper.commit(logged(1L, twoEvents))
        elapsed <- IO.monotonic.map(_ - startedAt)
      yield
        assertEquals(outcome, CommitOutcome.NotCommitted(ShipStop.Refused(accessDenied)))
        assertEquals(elapsed, Duration.Zero)
    )

  testInHeadAndInSegment(
    "a refusal after an unanswered HEAD write of the same ship leaves it unknown"
  ): capacity =>
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        head <- fixture.claim(epoch = 1L)
        shipper <- fixture.shipperFrom(head, tenSeconds, capacity)
        headPuts <- Ref.of[IO, Int](0)
        _ <- fixture.faults.set {
          case call if isHeadPut(call) =>
            headPuts
              .updateAndGet(_ + 1)
              .map(turn => if turn == 1 then Fault.Fail(down) else Fault.Fail(accessDenied))
          case Call.Get(key) if key == headKey =>
            headPuts.get.map(turn => if turn >= 2 then Fault.Fail(down) else Fault.Pass)
          case _ => IO.pure(Fault.Pass)
        }
        outcome <- shipper.commit(logged(1L, twoEvents))
      yield assertEquals(outcome, CommitOutcome.Unknown(ShipStop.Refused(accessDenied)))
    )

  testInHeadAndInSegment(
    "a HEAD that does not decode after a failed HEAD write leaves the ship unknown"
  ): capacity =>
    for
      fixture <- newFixture
      head <- fixture.claim(epoch = 1L)
      shipper <- fixture.shipperFrom(head, capacity = capacity)
      _ <- fixture.s3.put(headKey, "not json".getBytes("UTF-8"), Precondition.IfMatch(head.etag))
      outcome <- shipper.commit(logged(1L, twoEvents))
    yield outcome match
      case CommitOutcome.Unknown(ShipStop.HeadUnreadable(_)) => ()
      case other => fail(s"the ship ended $other")

  test("lowering a HEAD past the chain is tried once, and its failure is not retried"):
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        _ <- fixture.claim(epoch = 1L)
        ahead <- fixture.claim(epoch = 1L, durableTailSeq = 5L)
        shipper <- fixture.shipperFrom(ahead, tenSeconds)
        _ <- fixture.fail(isHeadPut)
        outcome <- shipper.commit(logged(3L, twoEvents))
        headPuts <- fixture.callCount(isHeadPut)
      yield
        assertEquals(outcome, CommitOutcome.NotCommitted(ShipStop.HeadNotLowered(ahead, 2L, down)))
        assertEquals(headPuts, 1)
    )

  test("a HEAD past the chain that holds events is never lowered"):
    for
      fixture <- newFixture
      head <- fixture.claim(epoch = 1L)
      first <- fixture.shipperFrom(head, capacity = HeadCapacity.Default)
      committed <- first.commit(logged(1L, twoEvents))
      ahead <- fixture.claim(epoch = 1L)
      shipper <- fixture.shipperFrom(ahead)
      outcome <- shipper.commit(logged(2L, twoEvents))
      headLastSeq <- fixture.headLastSeq
    yield
      assert(committed.isInstanceOf[CommitOutcome.Committed], committed)
      assertEquals(
        outcome,
        CommitOutcome.NotCommitted(
          ShipStop.HeadNotLowered(ahead, 1L, S3Failure.HeadHoldsEvents(ahead))
        )
      )
      assertEquals(headLastSeq, 2L)

  private val longWaits = ShipRetryPolicy(10.seconds, 4.seconds, 4.seconds, 1.second)

  private def shipThroughOutage(endsAt: FiniteDuration): IO[(CommitOutcome, FiniteDuration, Int)] =
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        head <- fixture.claim(epoch = 1L)
        shipper <- fixture.shipperFrom(head, longWaits)
        startedAt <- IO.monotonic
        _ <- fixture.faults.set(call =>
          IO.monotonic.map(now =>
            if call.isSegment && now - startedAt < endsAt then Fault.Fail(down) else Fault.Pass
          )
        )
        outcome <- shipper.commit(logged(1L, twoEvents))
        elapsed <- IO.monotonic.map(_ - startedAt)
        segmentPuts <- fixture.callCount(_.isSegment)
      yield (outcome, elapsed, segmentPuts)
    )

  test("the last try starts with one attempt bound of the budget left, and no try follows it"):
    shipThroughOutage(endsAt = 1.minute).map { (outcome, elapsed, segmentPuts) =>
      assertEquals(outcome, CommitOutcome.NotCommitted(ShipStop.OutOfTime(10.seconds, down)))
      assertEquals((elapsed, segmentPuts), (9.seconds, 4))
    }

  test("an outage that ends before the shortened last wait commits on the last try"):
    shipThroughOutage(endsAt = 8500.millis).map { (outcome, elapsed, segmentPuts) =>
      outcome match
        case CommitOutcome.Committed(committed) => assertEquals(committed.lastSeq, 2L)
        case other => fail(s"the ship ended $other")
      assertEquals((elapsed, segmentPuts), (9.seconds, 4))
    }

  test("once the segment is stored, a retry writes HEAD without repeating the segment PUT"):
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        head <- fixture.claim(epoch = 1L)
        shipper <- fixture.shipperFrom(head, tenSeconds)
        segmentPuts <- Ref.of[IO, Int](0)
        headPuts <- Ref.of[IO, Int](0)
        _ <- fixture.faults.set {
          case call if call.isSegment =>
            segmentPuts
              .updateAndGet(_ + 1)
              .map(turn => if turn == 1 then Fault.Pass else Fault.Fail(down))
          case call if isHeadPut(call) =>
            headPuts
              .updateAndGet(_ + 1)
              .map(turn => if turn == 1 then Fault.Fail(S3Failure.Conflict) else Fault.Pass)
          case _ => IO.pure(Fault.Pass)
        }
        outcome <- shipper.commit(logged(1L, twoEvents))
        segmentPutCount <- segmentPuts.get
        headPutCount <- headPuts.get
        headLastSeq <- fixture.headLastSeq
      yield
        outcome match
          case CommitOutcome.Committed(committed) => assertEquals(committed.lastSeq, 2L)
          case other => fail(s"the ship ended $other")
        assertEquals((segmentPutCount, headPutCount, headLastSeq), (1, 2, 2L))
    )

  test("after a HEAD write that landed unseen, a retry settles from HEAD while segment PUTs fail"):
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        head <- fixture.claim(epoch = 1L)
        shipper <- fixture.shipperFrom(head, tenSeconds)
        segmentPuts <- Ref.of[IO, Int](0)
        headGets <- Ref.of[IO, Int](0)
        _ <- fixture.faults.set {
          case call if call.isSegment =>
            segmentPuts
              .updateAndGet(_ + 1)
              .map(turn => if turn == 1 then Fault.Pass else Fault.Fail(down))
          case call if isHeadPut(call) => IO.pure(Fault.ApplyThenFail(down))
          case Call.Get(key) if key == headKey =>
            headGets
              .updateAndGet(_ + 1)
              .map(turn => if turn == 1 then Fault.Fail(down) else Fault.Pass)
          case _ => IO.pure(Fault.Pass)
        }
        outcome <- shipper.commit(logged(1L, twoEvents))
        segmentPutCount <- segmentPuts.get
      yield
        outcome match
          case CommitOutcome.Committed(committed) => assertEquals(committed.lastSeq, 2L)
          case other => fail(s"the ship ended $other")
        assertEquals(segmentPutCount, 1)
    )

  testInHeadAndInSegment("a repeated ship after a HEAD write that landed unanswered stays unknown"):
    capacity =>
      TestControl.executeEmbed(
        for
          fixture <- newFixture
          head <- fixture.claim(epoch = 1L)
          shipper <- fixture.shipperFrom(head, tenSeconds, capacity)
          _ <- fixture.faults.set(call =>
            IO.pure(
              if call == Call.Get(headKey) then Fault.Fail(down)
              else if isHeadPut(call) then Fault.ApplyThenFail(down)
              else Fault.Pass
            )
          )
          first <- shipper.commit(logged(1L, twoEvents))
          _ <- fixture.answerInTurn(_ == Call.Get(headKey))(_ => Fault.Fail(down))
          second <- shipper.commit(logged(1L, twoEvents))
          headLastSeq <- fixture.headLastSeq
        yield
          assertEquals(first, CommitOutcome.Unknown(ShipStop.OutOfTime(10.seconds, down)))
          assertEquals(second, CommitOutcome.Unknown(ShipStop.OutOfTime(10.seconds, down)))
          assertEquals(headLastSeq, 2L)
      )

  test("a ship that finds its segment already stored is not committed when S3 refuses HEAD"):
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        head <- fixture.claim(epoch = 1L)
        shipper <- fixture.shipperFrom(head, tenSeconds)
        segmentPuts <- Ref.of[IO, Int](0)
        _ <- fixture.faults.set {
          case call if call.isSegment =>
            segmentPuts
              .updateAndGet(_ + 1)
              .map(turn => if turn == 1 then Fault.ApplyThenFail(down) else Fault.Pass)
          case call if isHeadPut(call) => IO.pure(Fault.Fail(accessDenied))
          case _ => IO.pure(Fault.Pass)
        }
        outcome <- shipper.commit(logged(1L, twoEvents))
        segmentPutCount <- segmentPuts.get
        events <- fixture.canonical.readContiguousTail(uuid)
      yield
        assertEquals(outcome, CommitOutcome.NotCommitted(ShipStop.Refused(accessDenied)))
        assertEquals((segmentPutCount, events), (2, Nil))
    )

  testInHeadAndInSegment("a ship repeated after it committed commits its events once"): capacity =>
    for
      fixture <- newFixture
      head <- fixture.claim(epoch = 1L)
      shipper <- fixture.shipperFrom(head, capacity = capacity)
      outcomes <- List.fill(2)(shipper.commit(logged(1L, twoEvents))).sequence
      events <- fixture.canonical.readContiguousTail(uuid)
    yield
      assertEquals(
        outcomes.collect { case CommitOutcome.Committed(committed) => committed.lastSeq },
        List(2L, 2L)
      )
      assertEquals(events, twoEvents)

  testInHeadAndInSegment(
    "a repeated ship after an unanswered HEAD write stays unknown when S3 refuses HEAD"
  ): capacity =>
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        head <- fixture.claim(epoch = 1L)
        shipper <- fixture.shipperFrom(head, tenSeconds, capacity)
        _ <- fixture.faults.set(call =>
          IO.pure(
            if isHeadPut(call) then Fault.FailThenApply(down, after = 1.minute) else Fault.Pass
          )
        )
        first <- shipper.commit(logged(1L, twoEvents))
        _ <- fixture.fail(isHeadPut, accessDenied)
        second <- shipper.commit(logged(1L, twoEvents))
        _ <- IO.sleep(2.minutes)
        headLater <- fixture.headLastSeq
      yield
        assertEquals(first, CommitOutcome.Unknown(ShipStop.OutOfTime(10.seconds, down)))
        assertEquals(second, CommitOutcome.Unknown(ShipStop.Refused(accessDenied)))
        assertEquals(headLater, 2L)
    )

  test("a repeated ship commits from HEAD when S3 refuses a HEAD write that already landed"):
    for
      fixture <- newFixture
      head <- fixture.claim(epoch = 1L)
      shipper <- fixture.shipperFrom(head)
      _ <- fixture.canonical.seedSegment(uuid, epoch = 1L, firstSeq = 1L, lastSeq = 2L, twoEvents)
      landed <- fixture.canonical.advanceHead(uuid, head, lastSeq = 2L).map(_.toOption.get)
      _ <- fixture.fail(isHeadPut, accessDenied)
      outcome <- shipper.commit(logged(1L, twoEvents))
    yield assertEquals(outcome, CommitOutcome.Committed(landed))

  testInHeadAndInSegment(
    "a HEAD write refused as stale while HEAD cannot be read leaves the ship unknown"
  ): capacity =>
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        head <- fixture.claim(epoch = 1L)
        shipper <- fixture.shipperFrom(head, tenSeconds, capacity)
        _ <- fixture.claim(epoch = 2L, durableTailSeq = 9L)
        _ <- fixture.fail(_ == Call.Get(headKey))
        outcome <- shipper.commit(logged(1L, twoEvents))
      yield assertEquals(outcome, CommitOutcome.Unknown(ShipStop.OutOfTime(10.seconds, down)))
    )

  test("a refusal on the ship path stops the writer without retrying"):
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        path <- freshPath
        fatal <- Deferred[IO, Throwable]
        outcome <- writer(fixture, path, Some(fatal)).use { runtime =>
          for
            _ <- fixture.fail(isHeadPut, accessDenied)
            startedAt <- IO.monotonic
            write <- addMember(runtime, "A", "request-a").attempt
            elapsed <- IO.monotonic.map(_ - startedAt)
            signal <- fatal.get
          yield (write.left.map(_.getMessage), elapsed, signal.getMessage)
        }
      yield
        val (write, elapsed, signal) = outcome
        assertEquals(
          signal,
          s"[ship] $uuid seq 1..2 did not commit: S3 rejected the request (403 AccessDenied)"
        )
        assertEquals(write, Left(signal))
        assert(elapsed < 1.second, s"the writer retried a refusal for $elapsed")
    )

  test("an outage past the budget stops the writer within it, and a fresh boot applies once"):
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        path <- freshPath
        fatal <- Deferred[IO, Throwable]
        stopped <- writer(fixture, path, Some(fatal)).use { runtime =>
          for
            _ <- fixture.fail(_ => true)
            startedAt <- IO.monotonic
            write <- addMember(runtime, "A", "request-a").attempt
            elapsed <- IO.monotonic.map(_ - startedAt)
            signal <- fatal.get
          yield (write.isLeft, elapsed, signal.getMessage)
        }
        _ <- fixture.heal
        resent <- writer(fixture, path).use(runtime =>
          addMember(runtime, "A", "request-a") *> addMember(runtime, "A", "request-a")
        )
        members <- fixture.members
      yield
        val (isRefused, elapsed, signal) = stopped
        assert(isRefused, "the write was acknowledged without reaching S3")
        assertEquals(
          signal,
          s"[ship] $uuid seq 1..2 may have committed: S3 still failed when the 5 minutes retry budget ran out: " +
            "S3 call inconclusive: S3 is down"
        )
        assertEquals(elapsed, 5.minutes - ShipRetryPolicy.Default.attemptBound)
        assertEquals(resent.size, 2)
        assertEquals(members, List("A"))
    )

  test("an app does not start on segments without a HEAD, and frees the lease"):
    for
      fixture <- newFixture
      _ <- freshPath.flatMap(
        writer(fixture, _, leaseConfig = S3EventLogConfig(headCapacity = NoHeadCapacity))
          .use(addMember(_, "A", "request-a"))
      )
      segment <- fixture.segmentKeys.map(_.head)
      _ <- fixture.s3.deleteAll(List(headKey))
      boot <- freshPath.flatMap(writer(fixture, _).use_.attempt)
      head <- fixture.s3.stored(headKey)
      now <- IO.realTime.map(_.toMillis)
      next <- fixture.canonical.acquireOrFail(uuid, "next", now, ttlMs = 1_000L)
    yield
      assertEquals(
        boot.left.map(_.getMessage),
        Left(
          s"claimHead of $uuid under epoch 2 failed: " +
            S3Failure.SegmentsWithoutHead(headKey, segment)
        )
      )
      assertEquals(head, None)
      next match
        case AcquireOutcome.Acquired(lease) => assertEquals(lease.epoch, 3L)
        case other => fail(s"the lease is not free: $other")

  private def startedAt(
      found: Either[S3Failure, BucketLocation]
  ): IO[(Either[String, Unit], List[String])] =
    for
      fixture <- newFixture
      bucket = new S3Ops:
        export fixture.s3.{deleteAll, get, list, put}
        def location = IO.pure(found)
        def until(deadline: RetryDeadline) = this
      path <- freshPath
      boot <- writer(fixture.copy(seen = S3EventLog.over(bucket)), path).use_.attempt
      keys <- fixture.s3.list("")
    yield (boot.left.map(_.getMessage), keys)

  test("an app does not start on a bucket that is not strongly consistent, and writes nothing"):
    startedAt(Right(BucketLocation.EventuallyConsistentAcrossRegions("iad,sjc"))).map {
      (boot, keys) =>
        assertEquals(
          boot,
          Left(
            "MARCEL_S3_EVENT_LOG_BUCKET names a bucket with the location iad,sjc, where a " +
              "machine in another region can read an old log and lose confirmed events. Stop " +
              "every machine of the app, give the bucket a single region with npx " +
              "@tigrisdata/cli buckets set-locations BUCKET --locations REGION, and start the " +
              "app in the region where it ran last"
          )
        )
        assertEquals(keys, Nil)
    }

  test("an app starts when S3 does not tell the location of the bucket"):
    startedAt(Left(accessDenied)).map((boot, _) => assertEquals(boot, Right(())))

  test("unquiesce raises when S3 refuses the HEAD claim"):
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        path <- freshPath
        refused <- writer(fixture, path).use { runtime =>
          for
            _ <- addMember(runtime, "A", "request-a")
            _ <- runtime.quiesce
            _ <- fixture.fail(isHeadPut, accessDenied)
            refused <- runtime.unquiesce.attempt
          yield refused.left.map(_.getMessage)
        }
      yield assertEquals(
        refused,
        Left(s"claimHead of $uuid under epoch 2 failed: S3 rejected the request (403 AccessDenied)")
      )
    )

  test("unquiesce stays quiesced when HEAD belongs to a later epoch"):
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        path <- freshPath
        resumed <- writer(fixture, path).use { runtime =>
          for
            _ <- addMember(runtime, "A", "request-a")
            _ <- runtime.quiesce
            _ <- fixture.canonical.claimHead(uuid, epoch = 9L)
            resumed <- runtime.unquiesce
          yield resumed
        }
      yield assert(!resumed)
    )

  test("a quiesce cancelled while a batch is held releases the lease once the batch commits"):
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        path <- freshPath
        outcome <- writer(fixture, path).use { runtime =>
          for
            _ <- fixture.fail(isHeadPut)
            pending <- addMember(runtime, "A", "request-a").start
            _ <- IO.sleep(1.second)
            quiescing <- runtime.quiesce.start
            _ <- IO.sleep(1.second)
            cancelling <- quiescing.cancel.start
            _ <- IO.sleep(45.seconds)
            leaseWhileHeld <- fixture.acquireByAnother
            headGate <- fixture.holdHeadPuts
            _ <- IO.sleep(10.seconds)
            leaseWhileHeadHeld <- fixture.acquireByAnother
            _ <- headGate.complete(())
            _ <- cancelling.joinWithNever
            _ <- pending.joinWithNever
            headAtRelease <- fixture.headLastSeq
            leaseAfter <- fixture.acquireByAnother
          yield (leaseWhileHeld, leaseWhileHeadHeld, headAtRelease, leaseAfter)
        }
      yield
        val (leaseWhileHeld, leaseWhileHeadHeld, headAtRelease, leaseAfter) = outcome
        assert(leaseWhileHeld.isInstanceOf[AcquireOutcome.Held], s"lease was $leaseWhileHeld")
        assert(
          leaseWhileHeadHeld.isInstanceOf[AcquireOutcome.Held],
          s"lease was $leaseWhileHeadHeld while the HEAD write was held"
        )
        assertEquals(headAtRelease, 2L)
        leaseAfter match
          case AcquireOutcome.Acquired(acquired) => assertEquals(acquired.epoch, 2L)
          case other => fail(s"the cancelled quiesce left the lease held: $other")
    )

  test("a quiesce cancelled while it releases the lease still releases it"):
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        path <- freshPath
        acquired <- writer(fixture, path).use { runtime =>
          for
            _ <- addMember(runtime, "A", "request-a")
            _ <- fixture.faults.set(call =>
              IO.pure(if call.isLease then Fault.Slow(by = 1.second) else Fault.Pass)
            )
            quiescing <- runtime.quiesce.start
            _ <- IO.sleep(500.millis)
            _ <- quiescing.cancel
            _ <- fixture.heal
            acquired <- fixture.acquireByAnother
          yield acquired
        }
      yield acquired match
        case AcquireOutcome.Acquired(lease) => assertEquals(lease.holder, "another")
        case other => fail(s"the cancelled quiesce left the lease held: $other")
    )

  private val renewingLease = S3EventLogConfig(ttlMs = 2_000L, renewMs = 50L)

  private def leaseRotatesAndQuiesceReleases(
      fixture: Fixture,
      faultsSettled: IO[Unit]
  ): IO[(String, String, LeaseBody, AcquireOutcome)] =
    freshPath.flatMap(path =>
      writer(fixture, path, leaseConfig = renewingLease).use { runtime =>
        for
          _ <- faultsSettled
          etagAfterFaults <- fixture.leaseEtag
          _ <- IO.sleep(300.millis)
          etagLater <- fixture.leaseEtag
          lease <- fixture.lease
          _ <- runtime.quiesce
          next <- fixture.acquireByAnother
        yield (etagAfterFaults, etagLater, lease, next)
      }
    )

  // Renewal is sequential: a LEASE PUT starting means the one before returned.
  private def leasePutStarting(
      fixture: Fixture,
      awaitedTurn: Int,
      faultOnTurn: Int => Fault
  ): IO[Deferred[IO, Unit]] =
    for
      count <- Ref.of[IO, Int](0)
      started <- Deferred[IO, Unit]
      _ <- fixture.faults.set {
        case Call.Put(key) if key == s"$uuid/LEASE" =>
          count
            .updateAndGet(_ + 1)
            .flatTap(turn => IO.whenA(turn == awaitedTurn)(started.complete(()).void))
            .map(faultOnTurn)
        case _ => IO.pure(Fault.Pass)
      }
    yield started

  private def assertRotatedAndReleased(
      outcome: (String, String, LeaseBody, AcquireOutcome)
  ): Unit =
    val (etagAfterFaults, etagLater, lease, next) = outcome
    assertNotEquals(etagLater, etagAfterFaults)
    assertEquals((lease.epoch, lease.holder.startsWith(s"$uuid@pid")), (1L, true))
    next match
      case AcquireOutcome.Acquired(acquired) => assertEquals(acquired.epoch, 2L)
      case other => fail(s"quiesce left the lease held: $other")

  test("quiesce waits for a renewal in flight and releases the lease it renewed"):
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        path <- freshPath
        acquired <- writer(fixture, path, leaseConfig = renewingLease).use { runtime =>
          for
            renewing <- leasePutStarting(fixture, awaitedTurn = 1, _ => Fault.Slow(by = 1.second))
            _ <- renewing.get
            _ <- runtime.quiesce
            acquired <- fixture.acquireByAnother
          yield acquired
        }
      yield acquired match
        case AcquireOutcome.Acquired(lease) =>
          assertEquals((lease.holder, lease.epoch), ("another", 2L))
        case other => fail(s"quiesce left the renewed lease held: $other")
    )

  test("a LEASE write that lands but answers with an error is adopted, renewed, and released"):
    for
      fixture <- newFixture
      renewedAfterAdoption <- leasePutStarting(
        fixture,
        awaitedTurn = 4,
        turn => if turn == 2 then Fault.ApplyThenFail(down) else Fault.Pass
      )
      outcome <- leaseRotatesAndQuiesceReleases(fixture, renewedAfterAdoption.get)
    yield assertRotatedAndReleased(outcome)

  test("a renewal that fails twice and then succeeds keeps the lease rotating"):
    for
      fixture <- newFixture
      renewedAfterRecovery <- leasePutStarting(
        fixture,
        awaitedTurn = 5,
        turn => if turn == 2 || turn == 3 then Fault.Fail(down) else Fault.Pass
      )
      outcome <- leaseRotatesAndQuiesceReleases(fixture, renewedAfterRecovery.get)
    yield assertRotatedAndReleased(outcome)

  test("quiesce keeps renewing the lease through a held batch and releases it once it commits"):
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        path <- freshPath
        outcome <- writer(fixture, path).use { runtime =>
          for
            _ <- fixture.fail(isHeadPut)
            request <- addMember(runtime, "A", "request-a").start
            _ <- IO.sleep(1.second)
            _ <- request.cancel
            isQuiesced <- Ref.of[IO, Boolean](false)
            quiescing <- (runtime.quiesce *> isQuiesced.set(true)).start
            _ <- IO.sleep(45.seconds)
            wasQuiescedWhileHeld <- isQuiesced.get
            leaseWhileHeld <- fixture.acquireByAnother
            headGate <- fixture.holdHeadPuts
            _ <- IO.sleep(10.seconds)
            wasQuiescedWhileHeadHeld <- isQuiesced.get
            leaseWhileHeadHeld <- fixture.acquireByAnother
            _ <- headGate.complete(())
            _ <- quiescing.joinWithNever
            headAtRelease <- fixture.headLastSeq
            leaseAfter <- fixture.acquireByAnother
          yield (
            wasQuiescedWhileHeld || wasQuiescedWhileHeadHeld,
            List(leaseWhileHeld, leaseWhileHeadHeld),
            headAtRelease,
            leaseAfter
          )
        }
      yield
        val (wasQuiescedWhileHeld, leasesWhileHeld, headAtRelease, leaseAfter) = outcome
        assert(!wasQuiescedWhileHeld, "quiesce finished while a batch was held")
        assert(
          leasesWhileHeld.forall(_.isInstanceOf[AcquireOutcome.Held]),
          s"leases were $leasesWhileHeld"
        )
        assertEquals(headAtRelease, 2L)
        leaseAfter match
          case AcquireOutcome.Acquired(acquired) => assertEquals(acquired.epoch, 2L)
          case other => fail(s"quiesce left the lease held: $other")
    )
