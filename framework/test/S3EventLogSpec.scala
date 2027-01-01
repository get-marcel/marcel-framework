package marcel.test

import cats.data.NonEmptyList
import cats.effect.{IO, Ref}
import cats.syntax.all.*
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.core.*
import marcel.runtime.*
import marcel.codec.Codecs.given
import marcel.runtime.store.*
import munit.CatsEffectSuite
import software.amazon.awssdk.awscore.exception.AwsErrorDetails
import software.amazon.awssdk.core.exception.SdkClientException
import software.amazon.awssdk.services.s3.model.S3Exception

import java.io.EOFException
import java.net.SocketException
import scala.concurrent.duration.*

class S3EventLogSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 15.seconds

  private def freshLog: IO[(S3EventLog, InMemoryS3Ops)] = InMemoryS3Ops.fresh

  private val uuid = "00000000-0000-0000-0000-000000000000"

  private def evt(id: String): Event =
    decode[Event](
      s"""{"kind":"command.invoked","id":"$id","t":1,"txn":"$id","causation":null,"name":"X","args":{},"actor":null,"clientReqId":"c"}"""
    ).fold(e => throw new RuntimeException(e.toString), identity)

  private def coverWithHead(log: S3EventLog, lastSeq: Long): IO[Unit] =
    log.claimHeadAt(uuid, epoch = 1, durableTailSeq = lastSeq).void

  // pure logic

  private def s3Error(status: Int, errorCode: String): Throwable =
    S3Exception
      .builder()
      .statusCode(status)
      .awsErrorDetails(AwsErrorDetails.builder().errorCode(errorCode).build())
      .build()

  test(
    "S3Failure.of: conditional answers, refusals the SDK would not retry, and the rest retryable"
  ):
    val timeout = SdkClientException.create("Read timed out")
    val retriedBySdk = List(
      s3Error(500, "InternalError"),
      s3Error(503, "SlowDown"),
      s3Error(400, "RequestTimeout"),
      s3Error(408, "RequestTimeout"),
      s3Error(429, "TooManyRequests"),
      s3Error(403, "RequestTimeTooSkewed")
    )
    def conditional(error: Throwable) = S3Failure.of(error, isConditional = true)
    def plain(error: Throwable) = S3Failure.of(error, isConditional = false)
    assertEquals(conditional(s3Error(412, "PreconditionFailed")), S3Failure.PreconditionFailed)
    assertEquals(conditional(s3Error(409, "ConditionalRequestConflict")), S3Failure.Conflict)
    assertEquals(
      plain(s3Error(409, "OperationAborted")),
      S3Failure.Rejected(409, "OperationAborted")
    )
    assertEquals(
      plain(s3Error(412, "PreconditionFailed")),
      S3Failure.Rejected(412, "PreconditionFailed")
    )
    assertEquals(
      conditional(s3Error(403, "AccessDenied")),
      S3Failure.Rejected(403, "AccessDenied")
    )
    assertEquals(plain(s3Error(404, "NoSuchBucket")), S3Failure.Rejected(404, "NoSuchBucket"))
    assertEquals(conditional(s3Error(404, "NoSuchKey")), S3Failure.Rejected(404, "NoSuchKey"))
    assertEquals(
      conditional(s3Error(404, "NoSuchBucket")),
      S3Failure.Rejected(404, "NoSuchBucket")
    )
    assertEquals(conditional(timeout), S3Failure.Inconclusive(timeout))
    assertEquals(retriedBySdk.map(conditional), retriedBySdk.map(S3Failure.Inconclusive(_)))

  test("S3Failure and ShipStop render the reason an operator reads, with any cause"):
    val reset = SocketException("Connection reset")
    val unnamed = EOFException()
    val head =
      Head(HeadBody.ofSegments(epoch = 1L, segmentsEnd = 2L, SegmentEncoding.Gzip), etag = "etag-2")
    val refused: S3Failure.Rejected = S3Failure.Rejected(403, "AccessDenied")
    val rendered = List(
      S3Failure.Inconclusive(reset) -> "S3 call inconclusive: Connection reset",
      S3Failure.Inconclusive(unnamed) -> "S3 call inconclusive: java.io.EOFException",
      S3Failure.PreconditionFailed -> "S3 precondition failed (412)",
      S3Failure.Conflict -> "S3 conditional-write conflict (409)",
      S3Failure.HeadOwnedByLaterEpoch(1L, head.copy(head.body.claimedBy(3L))) ->
        "HEAD belongs to epoch 3 at seq 2, later than epoch 1",
      S3Failure.HeadHoldsEvents(
        Head(
          HeadBody(1L, segmentsEnd = 2L, EventLines.of(eventsOf(3 to 4)), SegmentEncoding.Gzip),
          "etag-4"
        )
      ) -> "HEAD alone holds the events from seq 3 to 4",
      S3Failure.SegmentsWithoutHead("app/HEAD", "app/1/seg-1-2.ndjson.gz") ->
        ("the object app/HEAD is missing from S3, but events of this app are still there, such as " +
          "app/1/seg-1-2.ndjson.gz. Put back the last version of app/HEAD that the app wrote: with " +
          "an older one, the app loses the events written after it. Do not delete the app's " +
          "other objects: they hold its events"),
      refused -> "S3 rejected the request (403 AccessDenied)",
      S3Failure.DeadlinePassed -> "S3 request not sent: the retry deadline passed",
      ShipStop.HeadTakenOver(1L, head.copy(head.body.claimedBy(2L))) ->
        "HEAD belongs to epoch 2 at seq 2; this writer holds 1",
      ShipStop.HeadMissing -> "HEAD is missing",
      ShipStop.HeadMoved(head, Head(HeadBody.ofSegments(1L, 5L, SegmentEncoding.Gzip), "etag-5")) ->
        "HEAD moved to seq 5 on epoch 1; expected seq 2",
      ShipStop.HeadBehindChain(2L, 4L) -> "HEAD covers seq 2, short of seq 4",
      ShipStop.HeadNotLowered(head, 1L, S3Failure.Inconclusive(reset)) ->
        "HEAD covers seq 2, past seq 1, and lowering it failed: S3 call inconclusive: Connection reset",
      ShipStop.HeadUnreadable(unnamed) -> "HEAD could not be read: java.io.EOFException",
      ShipStop.Refused(refused) -> "S3 rejected the request (403 AccessDenied)",
      ShipStop.OutOfTime(5.minutes, S3Failure.Inconclusive(reset)) ->
        "S3 still failed when the 5 minutes retry budget ran out: S3 call inconclusive: Connection reset"
    )
    val causes = List(
      S3Failure.Inconclusive(reset).cause,
      refused.cause,
      ShipStop.HeadNotLowered(head, 1L, S3Failure.Inconclusive(reset)).cause,
      ShipStop.HeadUnreadable(unnamed).cause,
      ShipStop.OutOfTime(5.minutes, S3Failure.Conflict).cause,
      ShipStop.HeadMissing.cause
    )
    assertEquals(rendered.map(_._1.toString), rendered.map(_._2))
    assertEquals(causes, List(Some(reset), None, Some(reset), Some(unnamed), None, None))
    assertEquals(
      (refused.raised("claim HEAD").getMessage, refused.raised("claim HEAD").getCause),
      ("claim HEAD failed: S3 rejected the request (403 AccessDenied)", null)
    )
    assertEquals(
      List(
        ShipStoppedException("app", 1L, 2L, CommitOutcome.NotCommitted(ShipStop.HeadMissing)),
        ShipStoppedException("app", 1L, 2L, CommitOutcome.Unknown(ShipStop.HeadMissing))
      ).map(_.getMessage),
      List(
        "[ship] app seq 1..2 did not commit: HEAD is missing",
        "[ship] app seq 1..2 may have committed: HEAD is missing"
      )
    )

  test("S3Failure tells a request that may have applied from one that lost its condition"):
    val head =
      Head(HeadBody.ofSegments(epoch = 2L, segmentsEnd = 0L, SegmentEncoding.Gzip), etag = "etag-1")
    val failures = List(
      S3Failure.Inconclusive(SocketException("Connection reset")),
      S3Failure.PreconditionFailed,
      S3Failure.Conflict,
      S3Failure.HeadOwnedByLaterEpoch(1L, head),
      S3Failure.HeadHoldsEvents(head),
      S3Failure.SegmentsWithoutHead("app/HEAD", "app/1/seg-1-2.ndjson.gz"),
      S3Failure.Rejected(403, "AccessDenied"),
      S3Failure.DeadlinePassed
    )
    assertEquals(failures.filter(_.isInconclusive), failures.take(1))
    assertEquals(failures.filter(_.isConditionLost), failures.slice(1, 4))

  test("RetryDeadline leaves no usable time under one millisecond, the SDK timer's unit"):
    val deadline = RetryDeadline(10.seconds)
    assertEquals(
      List(8.seconds, 10.seconds - 1.millisecond, 10.seconds - 999.micros, 10.seconds, 11.seconds)
        .map(deadline.usableTimeAt),
      List(Some(2.seconds), Some(1.millisecond), None, None, None)
    )

  test("ShipRetryPolicy.delayBefore doubles from the first delay up to the cap"):
    val policy = ShipRetryPolicy(
      budget = 5.minutes,
      firstDelay = 250.millis,
      maxDelay = 5.seconds,
      attemptBound = 5.seconds
    )
    assertEquals(
      List(1, 2, 3, 4, 5, 6, 7, 1000).map(policy.delayBefore),
      List(250.millis, 500.millis, 1.second, 2.seconds, 4.seconds, 5.seconds, 5.seconds, 5.seconds)
    )

  test("ShipRetryPolicy.cappedAt only ever shortens the budget"):
    val policy = ShipRetryPolicy(
      budget = 5.minutes,
      firstDelay = 250.millis,
      maxDelay = 5.seconds,
      attemptBound = 5.seconds
    )
    assertEquals(policy.cappedAt(15.seconds), policy.copy(budget = 15.seconds))
    assertEquals(policy.cappedAt(10.minutes), policy)

  test("Lease.isSameTenure matches holder and epoch, whatever the ETag and expiry"):
    val body = LeaseBody(epoch = 3L, holder = "A", expEpochMs = 100L)
    val lease = Lease(body, etag = "etag-1")
    assert(lease.isSameTenure(Lease(body.copy(expEpochMs = 900L), etag = "etag-2")))
    assert(!lease.isSameTenure(Lease(body.copy(epoch = 4L), etag = "etag-1")))
    assert(!lease.isSameTenure(Lease(body.copy(holder = "B"), etag = "etag-1")))

  test("a lease is held up to and at its expiry"):
    val lease = LeaseBody(epoch = 1L, holder = "A", expEpochMs = 100L)
    assertEquals(List(99L, 100L, 101L).map(lease.isHeldAt), List(true, true, false))

  private val address = MachineAddress(FlyMachineId("148e21f"), "http://[fdaa:0:1::3]:9001")

  test("the lease's JSON is fixed, and a lease of the release before is read"):
    val json = """{"epoch":2,"holder":"A","expEpochMs":100,""" +
      """"machine":{"flyMachineId":"148e21f","url":"http://[fdaa:0:1::3]:9001"},""" +
      """"previousMachine":{"flyMachineId":"0815","url":"http://[fdaa:0:1::2]:9001"}}"""
    val previous = MachineAddress(FlyMachineId("0815"), "http://[fdaa:0:1::2]:9001")
    val lease = LeaseBody(2L, "A", 100L, Some(address), Some(previous))
    assertEquals(lease.asJson.noSpaces, json)
    assertEquals(decode[LeaseBody](json), Right(lease))
    assertEquals(
      decode[LeaseBody]("""{"epoch":2,"holder":"A","expEpochMs":100}"""),
      Right(LeaseBody(2L, "A", 100L, machine = None, previousMachine = None))
    )

  test("a lease names its holder's machine and the one before, through renewal and release"):
    def acquire(log: S3EventLog, machine: MachineAddress, now: Long): IO[Lease] =
      log.acquireLease(uuid, machine.flyMachineId.value, now, ttlMs = 100L, Some(machine)).map {
        case Right(AcquireOutcome.Acquired(lease)) => lease
        case other => fail(s"expected Acquired, got $other")
      }
    val next = MachineAddress(FlyMachineId("next"), "http://next")
    for
      (log, _) <- freshLog
      first <- acquire(log, address, now = 1000L)
      renewed <- log.renewLease(uuid, first, nowMs = 1050L, ttlMs = 100L).map {
        case LeaseWrite.Written(lease) => lease
        case other => fail(s"expected Written, got $other")
      }
      whileHeld <- log.liveLease(uuid, 1120L)
      _ <- log.releaseLease(uuid, renewed)
      afterRelease <- log.liveLease(uuid, 1060L)
      again <- acquire(log, address, now = 1070L)
      _ <- log.releaseLease(uuid, again)
      second <- acquire(log, next, now = 1080L)
    yield
      assertEquals(whileHeld.map(_.machine), Some(Some(address)))
      assertEquals(afterRelease, None)
      assertEquals((again.body.machine, again.body.previousMachine), (Some(address), None))
      assertEquals((second.body.machine, second.body.previousMachine), (Some(next), Some(address)))

  private def segment(epoch: Long, firstSeq: Long, lastSeq: Long): S3EventLog.SegMeta =
    S3EventLog.SegMeta(
      epoch,
      firstSeq,
      lastSeq,
      SegmentEncoding.Gzip,
      s"a/$epoch/seg-$firstSeq-$lastSeq.ndjson.gz"
    )

  // Each link as (epoch, first seq read, last seq).
  private def chainOf(segments: S3EventLog.SegMeta*): List[(Long, Long, Long)] =
    S3EventLog
      .chooseChain(segments.toList)
      .map(link => (link.segment.epoch, link.readFrom, link.segment.lastSeq))

  test("chooseChain: a log with no segments has no chain"):
    assertEquals(chainOf(), Nil)

  test("chooseChain: segments of several epochs join into one chain, listed in any order"):
    assertEquals(
      chainOf(segment(2, 6, 7), segment(1, 3, 5), segment(1, 1, 2)),
      List((1L, 1L, 2L), (1L, 3L, 5L), (2L, 6L, 7L))
    )

  test("chooseChain: a seq no segment covers ends the chain"):
    assertEquals(chainOf(segment(1, 1, 2), segment(1, 5, 6)), List((1L, 1L, 2L)))
    assertEquals(
      chainOf(segment(1, 1, 4), segment(2, 2, 3), segment(1, 6, 9), segment(2, 6, 6)),
      List((1L, 1L, 4L)),
      "an overlap before the gap does not bridge it"
    )

  test("chooseChain: the newer epoch wins over a segment a fenced writer never committed"):
    assertEquals(
      chainOf(
        segment(1, 1, 2),
        segment(1, 3, 5),
        segment(2, 3, 3),
        segment(2, 4, 4),
        segment(2, 5, 5)
      ),
      List((1L, 1L, 2L), (2L, 3L, 3L), (2L, 4L, 4L), (2L, 5L, 5L))
    )

  test("chooseChain: within an epoch, a merged segment hides the sources a crash left"):
    assertEquals(
      chainOf(segment(1, 1, 2), segment(1, 3, 3), segment(1, 4, 4), segment(1, 1, 4)),
      List((1L, 1L, 4L))
    )
    assertEquals(
      chainOf(
        segment(1, 1, 2),
        segment(1, 3, 3),
        segment(1, 4, 5),
        segment(1, 6, 6),
        segment(2, 3, 5)
      ),
      List((1L, 1L, 2L), (2L, 3L, 5L), (1L, 6L, 6L))
    )

  test("chooseChain: a segment that spans the next seq is read from its middle"):
    assertEquals(
      chainOf(segment(1, 1, 905), segment(2, 901, 906), segment(1, 907, 907)),
      List((1L, 1L, 905L), (2L, 906L, 906L), (1L, 907L, 907L))
    )
    assertEquals(
      chainOf(segment(1, 1, 6), segment(1, 7, 7), segment(2, 1, 2)),
      List((2L, 1L, 2L), (1L, 3L, 6L), (1L, 7L, 7L))
    )

  test("chooseChain: of the segments that hold the next seq, the newest epoch wins"):
    assertEquals(
      chainOf(segment(4, 1, 5), segment(1, 1, 9), segment(3, 4, 7), segment(2, 5, 8)),
      List((4L, 1L, 5L), (3L, 6L, 7L), (2L, 8L, 8L), (1L, 9L, 9L))
    )

  test("chooseChain: a merge wins over a longer segment its epoch never committed"):
    assertEquals(
      chainOf(segment(1, 1, 11), segment(1, 9, 13), segment(2, 1, 8), segment(2, 12, 14)),
      List((2L, 1L, 8L), (1L, 9L, 11L), (2L, 12L, 14L))
    )

  test("chooseChain: 300,000 overlapping segments make one chain"):
    val pairs = 100_000
    val segments = (1 to 2 * pairs by 2).toList.flatMap(first =>
      List(segment(1, first, first + 1), segment(2, first, first), segment(2, first + 1, first + 1))
    )
    assertEquals(chainOf(segments*), (1L to 2L * pairs).toList.map(seq => (2L, seq, seq)))
    val nested = (1 to 300_000).toList.map(seq => segment(seq, seq, 300_000))
    assertEquals(chainOf(nested*), List((1L, 1L, 300_000L)))

  private def plannedSpans(maxEvents: Int, minSegments: Int, keepTail: Int = 0)(
      spans: (Long, Long)*
  ): List[List[(Long, Long)]] =
    val chain = S3EventLog.chooseChain(spans.toList.map((first, last) => segment(1, first, last)))
    S3EventLog
      .planCompaction(chain, minSegments, keepTail, maxEvents)
      .map(_.toList.map(source => (source.firstSeq, source.lastSeq)))

  test("planCompaction: minSegments counts the whole chain under the kept tail"):
    val spans = List((1L, 2L), (3L, 4L), (5L, 5L), (6L, 6L), (7L, 7L), (8L, 8L))
    assertEquals(plannedSpans(maxEvents = 4, minSegments = 5, keepTail = 2)(spans*), Nil)
    assertEquals(
      plannedSpans(maxEvents = 4, minSegments = 4, keepTail = 2)(spans*),
      List(List((1L, 2L), (3L, 4L)), List((5L, 5L), (6L, 6L)))
    )

  test("planCompaction: every group holds at most maxEvents events"):
    assertEquals(
      plannedSpans(maxEvents = 4, minSegments = 2)((1, 2), (3, 3), (4, 4), (5, 5), (6, 8), (9, 9)),
      List(List((1L, 2L), (3L, 3L), (4L, 4L)), List((5L, 5L), (6L, 8L)))
    )

  test("planCompaction: a segment at or over maxEvents is never merged"):
    assertEquals(
      plannedSpans(maxEvents = 4, minSegments = 2)((1, 9), (10, 13), (14, 14), (15, 15)),
      List(List((14L, 14L), (15L, 15L)))
    )
    assertEquals(plannedSpans(maxEvents = 4, minSegments = 2)((1, 9), (10, 13), (14, 14)), Nil)

  test("planCompaction: a segment read from its middle is never merged"):
    assertEquals(
      plannedSpans(maxEvents = 100, minSegments = 2)(
        (1, 1),
        (2, 3),
        (3, 6),
        (7, 7),
        (8, 8)
      ),
      List(List((1L, 1L), (2L, 3L)), List((7L, 7L), (8L, 8L)))
    )

  // lease / fence

  test("acquireLease: absent → epoch 1; live → Held; expired → epoch+1"):
    for
      (log, _) <- freshLog
      a <- log.acquireOrFail(uuid, "A", nowMs = 1000, ttlMs = 100)
      held <- log.acquireOrFail(uuid, "B", nowMs = 1050, ttlMs = 100)
      expired <- log.acquireOrFail(uuid, "B", nowMs = 2000, ttlMs = 100)
    yield
      assertEquals(
        a match
          case AcquireOutcome.Acquired(l) => l.epoch;
          case _ => -1L
        ,
        1L
      )
      assert(held.isInstanceOf[AcquireOutcome.Held], s"expected Held, got $held")
      assertEquals(
        expired match
          case AcquireOutcome.Acquired(l) => l.epoch;
          case _ => -1L
        ,
        2L
      )

  test("acquireLease: concurrent acquirers → exactly one wins (mutual exclusion)"):
    for
      (log, _) <- freshLog
      results <- List("A", "B").parTraverse(h => log.acquireOrFail(uuid, h, 1000, 100))
    yield
      // Exactly one acquirer wins. The loser is non-Acquired — either Contended (it lost the
      // create race) or Held (it read the winner's fresh, not-yet-expired lease). Which one is
      // interleaving-dependent (Contended locally, Held in CI), so we assert only the invariant
      // that matters: mutual exclusion.
      val acquired = results.collect { case AcquireOutcome.Acquired(_) => 1 }.size
      assertEquals(acquired, 1, s"exactly one acquirer wins; got $results")

  test(
    "releaseLease expires our own lease (respawn re-acquires) but no-ops once another epoch took over"
  ):
    for
      (log, _) <- freshLog
      a <- log.acquireOrFail(uuid, "A", 1000, 100).map {
        case AcquireOutcome.Acquired(l) => l
        case o => fail(s"expected Acquired, got $o")
      }
      _ <- log.releaseLease(uuid, a)
      // Released → the lease is expired, so a fresh acquire BEFORE the TTL still CAS's to epoch 2.
      reacq <- log.acquireOrFail(uuid, "B", 1010, 100)
      // B now owns epoch 2; A's stale release (epoch-1 etag) must NOT disturb it.
      _ <- log.releaseLease(uuid, a)
      stillHeld <- log.acquireOrFail(uuid, "C", 1020, 100)
    yield
      assertEquals(
        reacq match
          case AcquireOutcome.Acquired(l) => l.epoch;
          case _ => -1L
        ,
        2L
      )
      assert(
        stillHeld.isInstanceOf[AcquireOutcome.Held],
        s"B's lease must survive A's stale release; got $stillHeld"
      )

  test("a HEAD write under the ETag of an earlier HEAD answers 412 and changes nothing"):
    for
      (log, _) <- freshLog
      h0 <- log.claimHead(uuid, epoch = 1).map(_.toOption.get)
      h1 <- log.advanceHead(uuid, h0, lastSeq = 5).map(_.toOption.get) // legit owner advances
      // A zombie still holding the pre-advance HEAD (h0.etag) tries to ship:
      zombie <- log.advanceHead(uuid, h0, lastSeq = 6)
    yield
      assert(h1.lastSeq == 5)
      assertEquals(zombie, Left(S3Failure.PreconditionFailed), "a stale HEAD etag must 412")

  test(
    "S3EventLogShipper fences: once another epoch advances HEAD, the old shipper's next ship fail-stops"
  ):
    for
      (log, _) <- freshLog
      aLease <- log.acquireOrFail(uuid, "A", nowMs = 1000, ttlMs = 100).map {
        case AcquireOutcome.Acquired(l) => l
        case o => fail(s"expected Acquired, got $o")
      }
      aHead <- log.claimHead(uuid, aLease.epoch).map(_.toOption.get)
      aHeadRef <- Ref.of[IO, Head](aHead)
      shipperA = new S3EventLogShipper(uuid, aHeadRef, IO.pure(ShipRetryPolicy.Default), log)
      _ <- shipperA.ship(logged(1, List(evt("019ecc8f-c1cd-7fc2-ace1-f9f023163801"))))
      // B takes over: the lease has expired, so B acquires epoch 2 and claims HEAD (bumps the ETag).
      bLease <- log.acquireOrFail(uuid, "B", nowMs = 1_000_000, ttlMs = 100).map {
        case AcquireOutcome.Acquired(l) => l
        case o => fail(s"expected Acquired, got $o")
      }
      _ <- log.claimHeadAt(uuid, bLease.epoch, durableTailSeq = 1).map(_.toOption.get)
      // A's next ship must 412 on the HEAD advance and fail-stop.
      fenced <- shipperA.ship(logged(2, List(evt("019ecc8f-c1cd-7fc2-ace1-f9f023163802")))).attempt
    yield
      assert(bLease.epoch > aLease.epoch, "B took a higher epoch")
      assertEquals(
        fenced.left.map(_.getMessage),
        Left(
          s"[ship] $uuid seq 2..2 did not commit: HEAD belongs to epoch 2 at seq 1; " +
            "this writer holds 1"
        )
      )

  test("claimHead never takes HEAD back from a later epoch"):
    val events = (1 to 4).toList.map(i => evt(s"event-$i"))
    for
      (log, _) <- freshLog
      _ <- log.seedSegment(uuid, 1, 1, 2, events.take(2))
      _ <- log.claimHeadAt(uuid, epoch = 1, durableTailSeq = 2)
      owned <- log.claimHead(uuid, epoch = 3).map(_.toOption.get)
      stale <- log.claimHead(uuid, epoch = 2)
      _ <- log.seedSegment(uuid, 3, 3, 4, events.drop(2))
      committed <- log.advanceHead(uuid, owned, lastSeq = 4)
      again <- log.claimHead(uuid, epoch = 3)
      read <- log.readContiguousTail(uuid)
    yield
      assertEquals(stale, Left(S3Failure.HeadOwnedByLaterEpoch(2, owned)))
      assertEquals(committed.map(head => (head.epoch, head.lastSeq)), Right((3L, 4L)))
      assertEquals(again.map(head => (head.epoch, head.lastSeq)), Right((3L, 4L)))
      assertEquals(read, events)

  // segments + read round-trip

  test("shipSegment is write-once: a repeat succeeds and keeps the first segment"):
    val (first, second) = (evt("a"), evt("b"))
    for
      (log, ops) <- freshLog
      writes <- List(first, second).traverse(event => log.seedSegment(uuid, 1, 1, 1, List(event)))
      stored <- ops.stored(s"$uuid/1/seg-1-1.ndjson.gz")
    yield
      assertEquals(writes, List(Right(()), Right(())))
      assertEquals(
        stored.map((bytes, _) => SegmentEncoding.Gzip.decode(bytes).toList),
        Some(List(EventLines.lineOf(first)))
      )

  test("segmentBytes counts JSON lines before compression, with a line break for each event"):
    val events = NonEmptyList.of(evt("a"), evt("\u00e7"))
    val lines = events.map(EventLines.lineOf)
    assertEquals(
      S3EventLog.segmentBytes(events),
      SegmentEncoding.Plain.encode(lines.iterator).length + 1L
    )

  test("readContiguousTail round-trips events across an epoch boundary, in order"):
    val ids = (1 to 4).map(i => f"019ecc8f-c1cd-7fc2-ace1-f9f02316380$i").toList
    for
      (log, _) <- freshLog
      // epoch 1 ships 1..2, then 3..3; epoch 2 (after a move) ships 4..4.
      _ <- log.seedSegment(uuid, 1, 1, 2, List(evt(ids(0)), evt(ids(1))))
      _ <- log.seedSegment(uuid, 1, 3, 3, List(evt(ids(2))))
      _ <- log.seedSegment(uuid, 2, 4, 4, List(evt(ids(3))))
      _ <- coverWithHead(log, 4)
      tail <- log.readContiguousTail(uuid)
    yield assertEquals(tail.map(_.envelope.id.value), ids, "tail is the ordered cross-epoch log")

  test("canonicalEvents reads a segment longer than one page whole and in order"):
    val events =
      List.tabulate(2 * EventStore.ReplayPageSize + 1)(index =>
        evt(f"019ecc8f-c1cd-7fc2-ace1-$index%012d")
      )
    for
      (log, _) <- freshLog
      _ <- log.seedSegment(uuid, 1, 1, events.size.toLong, events)
      _ <- coverWithHead(log, events.size.toLong)
      read <- log.canonicalEvents(uuid).compile.toList
    yield assertEquals(read, events)

  test("readContiguousTail stops at a gap (a never-shipped torn tail is simply absent)"):
    val ids = List("019ecc8f-c1cd-7fc2-ace1-f9f023163801", "019ecc8f-c1cd-7fc2-ace1-f9f023163802")
    for
      (log, _) <- freshLog
      _ <- log.seedSegment(uuid, 1, 1, 1, List(evt(ids(0))))
      _ <- log.seedSegment(uuid, 1, 3, 3, List(evt(ids(1)))) // seq 2 never shipped (torn)
      _ <- coverWithHead(log, 3)
      tail <- log.readContiguousTail(uuid)
    yield assertEquals(tail.map(_.envelope.id.value), List(ids(0)), "stops before the gap")

  test("readers and compaction ignore a segment HEAD does not cover"):
    val ids = (1 to 3).map(i => f"019ecc8f-c1cd-7fc2-ace1-f9f02316380$i").toList
    for
      (log, ops) <- freshLog
      _ <- log.seedSegment(uuid, 1, 1, 1, List(evt(ids(0))))
      _ <- log.seedSegment(uuid, 1, 2, 2, List(evt(ids(1))))
      _ <- coverWithHead(log, 2)
      _ <- log.seedSegment(uuid, 2, 3, 3, List(evt(ids(2))))
      tail <- log.readContiguousTail(uuid)
      compacted <- log.compact(uuid, IO.pure(Some(2)), minSegments = 2, keepTail = 0).compile.toList
      segments <- ops.list(uuid).map(_.filter(_.contains("seg-")))
    yield
      assertEquals(tail.map(_.envelope.id.value), ids.take(2))
      assertEquals(compacted.map(o => (o.firstSeq, o.lastSeq)), List((1L, 2L)))
      assertEquals(
        segments,
        List(s"$uuid/2/seg-1-2.ndjson.gz", s"$uuid/2/seg-3-3.ndjson.gz")
      )

  test("a read ends at the HEAD it read when a later merge spans it"):
    val ids = (1 to 2).map(i => f"019ecc8f-c1cd-7fc2-ace1-f9f02316380$i").toList
    for
      (base, ops) <- freshLog
      _ <- base.seedSegment(uuid, 1, 1, 1, List(evt(ids(0))))
      _ <- coverWithHead(base, 1)
      isRaced <- Ref.of[IO, Boolean](false)
      racing = new S3Ops:
        def put(k: String, b: Array[Byte], p: Precondition) = ops.put(k, b, p)
        def get(k: String) = ops.get(k)
        def deleteAll(k: List[String]) = ops.deleteAll(k)
        def location = ops.location
        def until(deadline: RetryDeadline) = this
        def list(prefix: String) =
          isRaced.getAndSet(true).flatMap { wasRaced =>
            IO.unlessA(wasRaced)(
              base.seedSegment(uuid, 1, 2, 2, List(evt(ids(1)))) *>
                coverWithHead(base, 2) *>
                base.compact(uuid, IO.pure(Some(1)), minSegments = 2, keepTail = 0).compile.drain
            ) *> ops.list(prefix)
          }
      tail <- InMemoryS3Ops.logOver(racing).readContiguousTail(uuid)
      segments <- ops.list(uuid).map(_.filter(_.contains("seg-")))
    yield
      assertEquals(segments, List(s"$uuid/1/seg-1-2.ndjson.gz"))
      assertEquals(tail.map(_.envelope.id.value), ids.take(1))

  private def eventsOf(range: Range): List[Event] =
    range.toList.map(i => evt(f"019ecc8f-c1cd-7fc2-ace1-$i%012d"))

  private val threeEvents = HeadCapacity(events = 3, bytes = 10_000)

  private def shipperOf(
      log: S3EventLog,
      epoch: Long,
      capacity: HeadCapacity
  ): IO[S3EventLogShipper] =
    log
      .claimHead(uuid, epoch)
      .flatMap(S3Failure.orRaise("HEAD"))
      .flatMap(Ref.of[IO, Head](_))
      .map(S3EventLogShipper(uuid, _, IO.pure(ShipRetryPolicy.Default), log, capacity))

  private def storedHead(ops: InMemoryS3Ops): IO[HeadBody] =
    ops
      .stored(s"$uuid/HEAD")
      .map(_.fold(fail("HEAD is missing"))((bytes, _) => usableHead(bytes)))

  test("commits stay in HEAD while they fit, and the one that does not stores them all"):
    val events = eventsOf(1 to 8)
    for
      (log, ops) <- freshLog
      shipper <- shipperOf(log, epoch = 1, threeEvents)
      steps <- events.zipWithIndex.traverse { (event, index) =>
        for
          _ <- shipper.ship(logged(index + 1L, List(event)))
          segments <- ops.list(uuid).map(_.filter(_.contains("seg-")).map(_.split('/').last))
          head <- storedHead(ops)
          read <- log.readContiguousTail(uuid)
          _ = assertEquals(read, events.take(index + 1))
        yield (segments, head.segmentsEnd, head.recent.size)
      }
    yield
      val first = "seg-1-4.ndjson.gz"
      assertEquals(
        steps,
        List(
          (Nil, 0L, 1),
          (Nil, 0L, 2),
          (Nil, 0L, 3),
          (List(first), 4L, 0),
          (List(first), 4L, 1),
          (List(first), 4L, 2),
          (List(first), 4L, 3),
          (List(first, "seg-5-8.ndjson.gz"), 8L, 0)
        )
      )

  test("a commit past the bytes HEAD may hold stores a segment, with recent events or alone"):
    val events = eventsOf(1 to 4)
    val storedBytes = HeadBody(
      1,
      segmentsEnd = 0,
      EventLines.of(events.take(1)),
      SegmentEncoding.Gzip
    ).toBytes.length
    val oneEvent = HeadCapacity(events = 9, bytes = storedBytes)
    for
      (log, ops) <- freshLog
      shipper <- shipperOf(log, epoch = 1, oneEvent)
      _ <- shipper.ship(logged(1, events.take(1)))
      inHead <- storedHead(ops)
      _ <- shipper.ship(logged(2, events.slice(1, 2)))
      withRecent <- storedHead(ops)
      _ <- shipper.ship(logged(3, events.drop(2)))
      alone <- storedHead(ops)
      read <- log.readContiguousTail(uuid)
    yield
      assertEquals(
        inHead,
        HeadBody(1, segmentsEnd = 0, EventLines.of(events.take(1)), SegmentEncoding.Gzip)
      )
      assertEquals(withRecent, HeadBody.ofSegments(1, segmentsEnd = 2, SegmentEncoding.Gzip))
      assertEquals(alone, HeadBody.ofSegments(1, segmentsEnd = 4, SegmentEncoding.Gzip))
      assertEquals(read, events)

  test("a new writer keeps the recent events of the one before, which can commit no more"):
    val events = eventsOf(1 to 4)
    for
      (log, ops) <- freshLog
      old <- shipperOf(log, epoch = 1, HeadCapacity.Default)
      _ <- old.ship(logged(1, events.take(2)))
      next <- shipperOf(log, epoch = 2, HeadCapacity.Default)
      claimed <- storedHead(ops)
      late <- old.commit(logged(3, eventsOf(9 to 9)))
      _ <- next.ship(logged(3, events.drop(2)))
      read <- log.readContiguousTail(uuid)
    yield
      assertEquals(
        claimed,
        HeadBody(2, segmentsEnd = 0, EventLines.of(events.take(2)), SegmentEncoding.Gzip)
      )
      assert(late.isInstanceOf[CommitOutcome.NotCommitted], late)
      assertEquals(read, events)

  test("a segment stored in vain is never read, whatever the next writer commits over it"):
    val events = eventsOf(1 to 7)
    for
      (log, _) <- freshLog
      old <- shipperOf(log, epoch = 1, HeadCapacity.Default)
      _ <- old.ship(logged(1, events.take(2)))
      // The old writer's next commit reached S3 without its HEAD write.
      _ <- log.seedSegment(uuid, 1, 1, 4, events.take(2) ++ eventsOf(98 to 99))
      next <- shipperOf(log, epoch = 2, threeEvents)
      reads <- (3 to 7).toList.traverse(seq =>
        next.ship(logged(seq, List(events(seq - 1)))) *> log.readContiguousTail(uuid)
      )
      _ <- log.compact(uuid, IO.pure(Some(2)), minSegments = 1, keepTail = 0).compile.drain
      merged <- log.readContiguousTail(uuid)
    yield assertEquals(reads :+ merged, (3 to 7).toList.map(events.take(_)) :+ events)

  test("a read after some seq starts in the segments or among the recent events"):
    val events = eventsOf(1 to 6)
    for
      (log, _) <- freshLog
      shipper <- shipperOf(log, epoch = 1, threeEvents)
      _ <- shipper.ship(logged(1, events.take(4)))
      _ <- shipper.ship(logged(5, events.drop(4)))
      reads <- (0 to 7).toList.traverse(seq => log.canonicalEvents(uuid, seq.toLong).compile.toList)
      held <- events.zipWithIndex.traverse((event, index) =>
        log.holds(uuid, LogAnchor(index + 1L, event.envelope.id))
      )
      other <- log.holds(uuid, LogAnchor(6L, events.head.envelope.id))
    yield
      assertEquals(reads, (0 to 7).toList.map(events.drop(_)))
      assertEquals((held.distinct, other), (List(true), false))

  test("a read fails when HEAD has recent events and a segment before them is missing"):
    val events = eventsOf(1 to 5)
    for
      (log, ops) <- freshLog
      shipper <- shipperOf(log, epoch = 1, threeEvents)
      _ <- shipper.ship(logged(1, events.take(4)))
      _ <- shipper.ship(logged(5, events.drop(4)))
      _ <- ops.deleteAll(List(s"$uuid/1/seg-1-4.ndjson.gz"))
      read <- log.readContiguousTail(uuid).attempt
    yield assertEquals(
      read.left.map(_.getMessage),
      Left(
        s"[s3-event-log] $uuid has segments up to seq 0, and its HEAD holds only the events " +
          "after seq 4"
      )
    )

  // The log as release 0.0.1 leaves it: one segment per event.
  private def storedByRelease001(events: List[Event]): IO[(S3EventLog, InMemoryS3Ops)] =
    freshLog.flatTap((_, ops) =>
      events.zipWithIndex.traverse((event, index) =>
        ops.putPlainSegment(uuid, epoch = 1, firstSeq = index + 1L, List(event))
      ) *> ops.put(
        s"$uuid/HEAD",
        s"""{"epoch":1,"lastSeq":${events.size}}""".getBytes("UTF-8"),
        Precondition.IfAbsent
      )
    )

  private def segmentNames(ops: InMemoryS3Ops): IO[List[String]] =
    ops.list(uuid).map(_.filter(_.contains("/seg-")).map(_.stripPrefix(s"$uuid/")))

  test("a log of release 0.0.1 keeps every event, and that release reads it until a commit"):
    val events = eventsOf(1 to 6)
    for
      (log, ops) <- storedByRelease001(events.take(4))
      before <- log.readContiguousTail(uuid)
      shipper <- shipperOf(log, epoch = 2, NoHeadCapacity)
      claimed <- ops.stored(s"$uuid/HEAD").map(_.map((bytes, _) => String(bytes, "UTF-8")))
      _ <- log.compact(uuid, IO.pure(Some(2)), minSegments = 2, keepTail = 1).compile.drain
      merged <- segmentNames(ops)
      _ <- shipper.ship(logged(5, events.drop(4)))
      committed <- storedHead(ops)
      _ <- log.compact(uuid, IO.pure(Some(2)), minSegments = 2, keepTail = 0).compile.drain
      all <- segmentNames(ops)
      after <- log.readContiguousTail(uuid)
    yield
      assertEquals(before, events.take(4))
      assertEquals(
        claimed,
        Some("""{"format":2,"epoch":2,"lastSeq":4,"recentEvents":0}""")
      )
      assertEquals(merged, List("1/seg-4-4.ndjson", "2/seg-1-3.ndjson"))
      assertEquals(committed, HeadBody.ofSegments(2, segmentsEnd = 6, SegmentEncoding.Gzip))
      assertEquals(all, List("2/seg-1-6.ndjson.gz"))
      assertEquals(after, events)

  test("a commit that HEAD takes leaves the segments of release 0.0.1 as its newest ones"):
    val events = eventsOf(1 to 3)
    for
      (log, ops) <- storedByRelease001(events.take(2))
      shipper <- shipperOf(log, epoch = 2, HeadCapacity.Default)
      _ <- shipper.ship(logged(3, events.drop(2)))
      head <- storedHead(ops)
      read <- log.readContiguousTail(uuid)
    yield
      assertEquals(
        head,
        HeadBody(2, segmentsEnd = 2, EventLines.of(events.drop(2)), SegmentEncoding.Plain)
      )
      assertEquals(read, events)

  test("release 0.0.1 can take the app over a gzip segment whose HEAD write never landed"):
    val events = eventsOf(1 to 7)
    for
      (log, ops) <- storedByRelease001(events.take(4))
      _ <- shipperOf(log, epoch = 2, NoHeadCapacity)
      _ <- log.seedSegment(uuid, epoch = 2, firstSeq = 5, lastSeq = 6, eventsOf(98 to 99))
      orphaned <- log.readContiguousTail(uuid)
      _ <- ops.putPlainSegment(uuid, epoch = 3, firstSeq = 5, events.slice(4, 5))
      _ <- ops.put(
        s"$uuid/HEAD",
        """{"epoch":3,"lastSeq":5}""".getBytes("UTF-8"),
        Precondition.Always
      )
      takenOver <- log.readContiguousTail(uuid)
      next <- shipperOf(log, epoch = 4, NoHeadCapacity)
      reads <- List(6, 7).traverse(seq =>
        next.ship(logged(seq, List(events(seq - 1)))) *> log.readContiguousTail(uuid)
      )
      _ <- log.compact(uuid, IO.pure(Some(4)), minSegments = 2, keepTail = 0).compile.drain
      merged <- log.readContiguousTail(uuid)
    yield
      assertEquals(orphaned, events.take(4))
      assertEquals(takenOver, events.take(5))
      assertEquals(reads, List(events.take(6), events))
      assertEquals(merged, events)

  test("a cut segment fails the read"):
    for
      (log, ops) <- freshLog
      shipper <- shipperOf(log, epoch = 1, NoHeadCapacity)
      _ <- shipper.ship(logged(1, eventsOf(1 to 3)))
      key = s"$uuid/1/seg-1-3.ndjson.gz"
      stored <- ops.stored(key)
      _ <- stored.traverse_((bytes, _) => ops.put(key, bytes.dropRight(9), Precondition.Always))
      read <- log.readContiguousTail(uuid).attempt
    yield assert(read.isLeft, read)

  test("a HEAD of a later log format fails the claim and names the app, and stays as it is"):
    val later = """{"format":4,"epoch":1,"logEnd":4,"recentEvents":0}"""
    for
      (log, ops) <- freshLog
      _ <- ops.put(s"$uuid/HEAD", later.getBytes("UTF-8"), Precondition.IfAbsent)
      claim <- log.claimHead(uuid, epoch = 2).attempt
      stored <- ops.stored(s"$uuid/HEAD")
    yield
      assertEquals(
        claim.left.map(_.getMessage),
        Left(
          s"[s3-event-log] cannot use $uuid/HEAD: this release reads log formats up to 3, and S3 has 4"
        )
      )
      assertEquals(stored.map((bytes, _) => String(bytes, "UTF-8")), Some(later))

  private def logWithoutHead: IO[(S3EventLog, InMemoryS3Ops)] =
    for
      (log, ops) <- freshLog
      _ <- log.seedSegment(uuid, 1, 1, 1, List(evt("019ecc8f-c1cd-7fc2-ace1-f9f023163801")))
      _ <- ops.deleteAll(List(s"$uuid/HEAD"))
    yield (log, ops)

  private val withoutHead =
    S3Failure.SegmentsWithoutHead(s"$uuid/HEAD", s"$uuid/1/seg-1-1.ndjson.gz")

  test("a log with segments but no HEAD refuses to be read"):
    for
      (log, _) <- logWithoutHead
      read <- log.readContiguousTail(uuid).attempt
    yield assertEquals(
      read.left.map(_.getMessage),
      Left(s"[s3-event-log] GET $uuid/HEAD failed: $withoutHead")
    )

  test("a log with segments but no HEAD refuses a claim, and stays as it is"):
    for
      (log, ops) <- logWithoutHead
      claim <- log.claimHead(uuid, epoch = 2)
      keys <- ops.list(uuid)
    yield
      assertEquals(claim, Left(withoutHead))
      assertEquals(keys, List(s"$uuid/1/seg-1-1.ndjson.gz"))

  private def logWhoseHeadComesBeforeTheListing: IO[S3EventLog] =
    for
      (log, ops) <- freshLog
      isRaced <- Ref.of[IO, Boolean](false)
      racing = new S3Ops:
        def put(k: String, b: Array[Byte], p: Precondition) = ops.put(k, b, p)
        def get(k: String) = ops.get(k)
        def deleteAll(k: List[String]) = ops.deleteAll(k)
        def location = ops.location
        def until(deadline: RetryDeadline) = this
        def list(prefix: String) =
          isRaced.getAndSet(true).flatMap { wasRaced =>
            IO.unlessA(wasRaced)(
              log.seedSegment(uuid, 1, 1, 1, eventsOf(1 to 1)) *> coverWithHead(log, 1)
            ) *> ops.list(prefix)
          }
    yield InMemoryS3Ops.logOver(racing)

  test("a claim that finds no HEAD goes on from the one a writer creates before the listing"):
    logWhoseHeadComesBeforeTheListing
      .flatMap(_.claimHead(uuid, epoch = 2))
      .map(claim => assertEquals(claim.map(head => (head.epoch, head.lastSeq)), Right((2L, 1L))))

  test("a read that finds no HEAD goes on from the one a writer creates before the listing"):
    logWhoseHeadComesBeforeTheListing
      .flatMap(_.readContiguousTail(uuid))
      .map(read => assertEquals(read, eventsOf(1 to 1)))

  test("fencedWipePrefix wipes a log with segments but no HEAD"):
    for
      (log, ops) <- logWithoutHead
      _ <- log.fencedWipePrefix(uuid, "supervisor", ttlMs = 100).timeout(5.seconds)
      after <- ops.list(uuid)
    yield assertEquals(after, Nil)

  test("readContiguousTail preserves seq order even when GETs complete out of order"):
    // Wrap the fake so an EARLIER segment's GET sleeps LONGER — completion order is the reverse of seq
    // order. parTraverseN must still reassemble in chain order, not completion order.
    val ids = (1 to 6).map(i => f"019ecc8f-c1cd-7fc2-ace1-f9f02316380$i").toList
    for
      (log0, base) <- freshLog
      _ <- (1 to 6).toList.traverse(i =>
        log0.seedSegment(uuid, 1, i.toLong, i.toLong, List(evt(ids(i - 1))))
      )
      _ <- coverWithHead(log0, 6)
      jittered = new S3Ops:
        def put(k: String, b: Array[Byte], p: Precondition) = base.put(k, b, p)
        def list(p: String) = base.list(p)
        def deleteAll(k: List[String]) = base.deleteAll(k)
        def location = base.location
        def until(deadline: RetryDeadline) = this
        def get(k: String) =
          // seg-1 sleeps 60ms, seg-6 sleeps 10ms → reverse completion order.
          val idx = raw"seg-(\d+)-".r.findFirstMatchIn(k).map(_.group(1).toInt).getOrElse(0)
          IO.sleep((70 - idx * 10).millis) *> base.get(k)
      log = InMemoryS3Ops.logOver(jittered)
      tail <- log.readContiguousTail(uuid)
    yield assertEquals(tail.map(_.envelope.id.value), ids, "order follows seq, not GET completion")

  test("compact repacks old segments into one, preserving order + reducing object count"):
    val ids = (1 to 8).map(i => f"019ecc8f-c1cd-7fc2-ace1-f9f02316380$i").toList
    for
      (log, ops) <- freshLog
      _ <- log.acquireOrFail(uuid, "A", 1000, 100)
      _ <- log.claimHead(uuid, 1)
      // 8 single-event segments (seq 1..8).
      _ <- (1 to 8).toList.traverse(i =>
        log.seedSegment(uuid, 1, i.toLong, i.toLong, List(evt(ids(i - 1))))
      )
      _ <- coverWithHead(log, 8)
      before <- log.readContiguousTail(uuid)
      segsBefore <- ops.list(uuid).map(_.count(_.contains("seg-")))
      // keepTail=2 leaves seq 7,8; minSegments=2 → repack seq 1..6 into one.
      out <- log.compact(uuid, IO.pure(Some(1)), minSegments = 2, keepTail = 2).compile.toList
      after <- log.readContiguousTail(uuid)
      segsAfter <- ops.list(uuid).map(_.count(_.contains("seg-")))
    yield
      assertEquals(before.map(_.envelope.id.value), ids, "precondition: full ordered log")
      assertEquals(out.map(o => (o.firstSeq, o.lastSeq, o.segmentsCompacted)), List((1L, 6L, 6)))
      assertEquals(after.map(_.envelope.id.value), ids, "same events, same order after compaction")
      assertEquals(segsBefore, 8)
      assertEquals(segsAfter, 3, "6 small segments collapsed into 1; the 2 kept-tail remain")

  test("compact is idempotent + converges (re-run after a compaction is a no-op)"):
    val ids = (1 to 5).map(i => f"019ecc8f-c1cd-7fc2-ace1-f9f02316380$i").toList
    for
      (log, _) <- freshLog
      _ <- (1 to 5).toList.traverse(i =>
        log.seedSegment(uuid, 1, i.toLong, i.toLong, List(evt(ids(i - 1))))
      )
      _ <- coverWithHead(log, 5)
      first <- log.compact(uuid, IO.pure(Some(1)), minSegments = 2, keepTail = 0).compile.toList
      // Everything is now one merged segment → below minSegments → second run does nothing.
      second <- log.compact(uuid, IO.pure(Some(1)), minSegments = 2, keepTail = 0).compile.toList
      tail <- log.readContiguousTail(uuid)
    yield
      assertEquals(first.map(o => (o.firstSeq, o.lastSeq)), List((1L, 5L)))
      assertEquals(second, Nil, "a single merged segment is not worth re-compacting → converged")
      assertEquals(tail.map(_.envelope.id.value), ids, "log intact after compaction")

  test("compact merges inside the chain and keeps the order, even when no source is deleted"):
    val ids = (1 to 7).map(i => f"019ecc8f-c1cd-7fc2-ace1-f9f02316380$i").toList
    for
      (log, ops) <- freshLog
      _ <- log.seedSegment(uuid, 1, 1, 3, ids.take(3).map(evt))
      _ <- (4 to 7).toList.traverse(i =>
        log.seedSegment(uuid, 1, i.toLong, i.toLong, List(evt(ids(i - 1))))
      )
      _ <- coverWithHead(log, 7)
      withoutDeletes = InMemoryS3Ops.logOver(new S3Ops:
        def put(k: String, b: Array[Byte], p: Precondition) = ops.put(k, b, p)
        def get(k: String) = ops.get(k)
        def list(prefix: String) = ops.list(prefix)
        def deleteAll(k: List[String]) = IO.raiseError(RuntimeException("crashed"))
        def location = ops.location
        def until(deadline: RetryDeadline) = this)
      compact = (target: S3EventLog) =>
        target
          .compact(uuid, IO.pure(Some(1)), minSegments = 2, keepTail = 1, maxEvents = 3)
          .compile
          .toList
      crashed <- compact(withoutDeletes).attempt
      segments <- ops.list(uuid).map(_.filter(_.contains("seg-")))
      afterCrash <- log.readContiguousTail(uuid)
      again <- compact(log)
    yield
      assertEquals(crashed.left.map(_.getMessage), Left("crashed"))
      assert(segments.contains(s"$uuid/1/seg-4-6.ndjson.gz"), segments)
      assertEquals(afterCrash.map(_.envelope.id.value), ids)
      assertEquals(again, Nil)

  test("compact leaves the log alone once a later writer owns HEAD"):
    val ids = (1 to 3).map(i => f"019ecc8f-c1cd-7fc2-ace1-f9f02316380$i").toList
    for
      (log, ops) <- freshLog
      _ <- (1 to 3).toList.traverse(i =>
        log.seedSegment(uuid, 1, i.toLong, i.toLong, List(evt(ids(i - 1))))
      )
      _ <- log.claimHeadAt(uuid, epoch = 2, durableTailSeq = 3)
      before <- ops.list(uuid)
      fenced <- log.compact(uuid, IO.pure(Some(1)), minSegments = 2, keepTail = 0).compile.toList
      after <- ops.list(uuid)
      owner <- log.compact(uuid, IO.pure(Some(2)), minSegments = 2, keepTail = 0).compile.toList
    yield
      assertEquals(fenced, Nil)
      assertEquals(after, before)
      assertEquals(owner.map(o => (o.firstSeq, o.lastSeq)), List((1L, 3L)))

  test("compact merges nothing when there is nothing worth compacting"):
    for
      (log, _) <- freshLog
      _ <- log.seedSegment(uuid, 1, 1, 1, List(evt("019ecc8f-c1cd-7fc2-ace1-f9f023163801")))
      _ <- coverWithHead(log, 1)
      out <- log.compact(uuid, IO.pure(Some(1)), minSegments = 16, keepTail = 4).compile.toList
    yield assertEquals(out, Nil)

  private def interleaved(
      ops: InMemoryS3Ops,
      beforePut: IO[Unit] = IO.unit,
      beforeGet: String => IO[Unit] = _ => IO.unit,
      afterDelete: IO[Unit] = IO.unit,
      onList: IO[Unit] = IO.unit
  ): S3EventLog =
    InMemoryS3Ops.logOver(new S3Ops:
      def put(k: String, b: Array[Byte], p: Precondition) = beforePut *> ops.put(k, b, p)
      def get(k: String) = beforeGet(k) *> ops.get(k)
      def list(prefix: String) = onList *> ops.list(prefix)
      def deleteAll(k: List[String]) = ops.deleteAll(k) *> afterDelete
      def location = ops.location
      def until(deadline: RetryDeadline) = this)

  private def singleEventLog(count: Int): IO[(S3EventLog, InMemoryS3Ops, List[Event])] =
    val events = (1 to count).toList.map(i => evt(f"019ecc8f-c1cd-7fc2-ace1-$i%012d"))
    for
      (log, ops) <- freshLog
      _ <- events.zipWithIndex.traverse((event, index) =>
        log.seedSegment(uuid, 1, index + 1L, index + 1L, List(event))
      )
      _ <- coverWithHead(log, count.toLong)
    yield (log, ops, events)

  test("a read whose HEAD ends inside a later merge never returns an uncommitted event"):
    val uncommitted = evt("019ecc8f-c1cd-7fc2-ace1-999999999999")
    for
      (log, ops, events) <- singleEventLog(1)
      _ <- log.seedSegment(uuid, 1, 2, 2, List(uncommitted))
      claimed <- log
        .claimHeadAt(uuid, epoch = 2, durableTailSeq = 1)
        .flatMap(S3Failure.orRaise("HEAD"))
      later = (2 to 9).toList.map(i => evt(f"019ecc8f-c1cd-7fc2-ace1-$i%012d"))
      commit = (head: Head, event: Event) =>
        val seq = head.lastSeq + 1
        log.seedSegment(uuid, head.epoch, seq, seq, List(event)) *>
          log.advanceHead(uuid, head, seq).flatMap(S3Failure.orRaise("HEAD"))
      covered <- commit(claimed, later.head)
      isMerged <- Ref.of[IO, Boolean](false)
      commitAndMerge = later.tail.foldM(covered)(commit) *>
        log.compact(uuid, IO.pure(Some(2)), minSegments = 2).compile.drain
      paused = interleaved(ops, onList = isMerged.getAndSet(true).ifM(IO.unit, commitAndMerge))
      read <- paused.canonicalEvents(uuid).compile.toList
    yield assertEquals(read, events :+ later.head)

  test("a read goes on from the merged segments when a merge deletes the ones it had listed"):
    for
      (log, ops, events) <- singleEventLog(8)
      merge = log.compact(uuid, IO.pure(Some(1)), minSegments = 2, keepTail = 0).compile.drain
      isMerged <- Ref.of[IO, Boolean](false)
      paused = interleaved(
        ops,
        beforeGet = key =>
          isMerged.getAndSet(true).ifM(IO.unit, merge).whenA(key.endsWith("seg-3-3.ndjson.gz"))
      )
      read <- paused.canonicalEvents(uuid, afterSeq = 1).compile.toList
      segments <- ops.list(uuid).map(_.filter(_.contains("seg-")))
    yield
      assertEquals(read, events.tail)
      assertEquals(segments, List(s"$uuid/1/seg-1-8.ndjson.gz"))

  test("the log holds an anchor whose segment is merged during the look"):
    for
      (log, ops, events) <- singleEventLog(8)
      merge = log.compact(uuid, IO.pure(Some(1)), minSegments = 2, keepTail = 0).compile.drain
      paused = interleaved(ops, beforeGet = key => merge.whenA(key.endsWith("seg-5-5.ndjson.gz")))
      isHeld <- paused.holds(uuid, LogAnchor(5, events(4).envelope.id))
      isOtherHeld <- log.holds(uuid, LogAnchor(5, events(3).envelope.id))
      isLaterHeld <- log.holds(uuid, LogAnchor(9, events(4).envelope.id))
    yield assertEquals((isHeld, isOtherHeld, isLaterHeld), (true, false, false))

  private def assertReadFailsOnLostSegment(lostSeq: Int, isListedAgain: Boolean): IO[Unit] =
    for
      (log, ops, events) <- singleEventLog(3)
      lostKey = s"$uuid/1/seg-$lostSeq-$lostSeq.ndjson.gz"
      restore = log.seedSegment(uuid, 1, lostSeq, lostSeq, List(events(lostSeq - 1))).void
      read <- interleaved(
        ops,
        beforeGet = key => ops.deleteAll(List(lostKey)).whenA(key == lostKey),
        onList = restore.whenA(isListedAgain)
      ).canonicalEvents(uuid).compile.toList.attempt
    yield assertEquals(
      read.left.map(_.getMessage),
      Left(s"[s3-event-log] vanished segment $lostKey")
    )

  test("a read fails when a segment it listed is gone and no other holds its events"):
    List(1, 2, 3).traverse_(assertReadFailsOnLostSegment(_, isListedAgain = false))

  test("a read fails when a segment stays listed but is never there"):
    assertReadFailsOnLostSegment(lostSeq = 2, isListedAgain = true)

  test("a read goes on for as long as it advances between merges"):
    for
      (log, ops, events) <- singleEventLog(8)
      listings <- Ref.of[IO, Int](0)
      // Each attempt lists twice, and the nth one loses the nth segment.
      replaceNext = (key: String) =>
        listings.get.map(_ / 2).flatMap { seq =>
          IO.whenA(key == s"$uuid/1/seg-$seq-$seq.ndjson.gz")(
            log.seedSegment(uuid, 2, seq, seq, List(events(seq - 1))) *> ops.deleteAll(List(key))
          )
        }
      read <- interleaved(ops, beforeGet = replaceNext, onList = listings.update(_ + 1))
        .canonicalEvents(uuid)
        .compile
        .toList
      attempts <- listings.get.map(_ / 2)
    yield assertEquals((read, attempts), (events, 9))

  test("a read whose HEAD a new writer lowered returns no uncommitted event"):
    val uncommitted = List(3, 4).map(i => evt(f"019ecc8f-c1cd-7fc2-ace1-$i%012d"))
    for
      (log, ops, events) <- singleEventLog(2)
      ahead <- log
        .claimHeadAt(uuid, epoch = 1, durableTailSeq = 3)
        .flatMap(S3Failure.orRaise("HEAD"))
      isLowered <- Ref.of[IO, Boolean](false)
      lowerAndStore = log.lowerHead(uuid, ahead, chainEnd = 2) *>
        log.seedSegment(uuid, 1, 3, 4, uncommitted).void
      read <- interleaved(ops, onList = isLowered.getAndSet(true).ifM(IO.unit, lowerAndStore))
        .canonicalEvents(uuid)
        .compile
        .toList
    yield assertEquals(read, events)

  test(
    "the log stays whole when an older writer's merge lands before a newer writer's smaller one"
  ):
    for
      (log, ops, events) <- singleEventLog(8)
      _ <- log.claimHeadAt(uuid, epoch = 2, durableTailSeq = 8)
      sources = (1 to 6).toList.map(i => s"$uuid/1/seg-$i-$i.ndjson.gz")
      olderMerge = log.seedSegment(uuid, 1, 1, 6, events.take(6)) *> ops.deleteAll(sources)
      newerCompaction <- interleaved(ops, beforePut = olderMerge)
        .compact(uuid, IO.pure(Some(2)), minSegments = 2, keepTail = 2, maxEvents = 2)
        .compile
        .toList
        .attempt
      segments <- ops.list(uuid).map(_.filter(_.contains("seg-")))
      read <- log.readContiguousTail(uuid)
    yield
      val vanished =
        List(3, 4).map(i => s"[s3-event-log] vanished segment $uuid/1/seg-$i-$i.ndjson.gz")
      assert(newerCompaction.left.exists(error => vanished.contains(error.getMessage)))
      assertEquals(
        segments,
        List("1/seg-1-6", "1/seg-7-7", "1/seg-8-8", "2/seg-1-2").map(s => s"$uuid/$s.ndjson.gz")
      )
      assertEquals(read, events)

  test("the log stays whole when an older writer's merge ends inside a newer writer's one"):
    for
      (log, ops, events) <- singleEventLog(12)
      _ <- log.claimHeadAt(uuid, epoch = 2, durableTailSeq = 12)
      singles = (firstSeq: Int, lastSeq: Int) =>
        (firstSeq to lastSeq).toList.map(i => s"$uuid/1/seg-$i-$i.ndjson.gz")
      _ <- log.seedSegment(uuid, 1, 1, 4, events.take(4)) *> ops.deleteAll(singles(1, 4))
      // The older writer read events 1 to 7 before the newer merges.
      merged <- log
        .compact(uuid, IO.pure(Some(2)), minSegments = 2, keepTail = 2, maxEvents = 4)
        .compile
        .toList
      _ <- log.seedSegment(uuid, 1, 1, 7, events.take(7))
      _ <- ops.deleteAll(s"$uuid/1/seg-1-4.ndjson.gz" :: singles(5, 7))
      segments <- ops.list(uuid).map(_.filter(_.contains("seg-")))
      read <- log.readContiguousTail(uuid)
      again <- log
        .compact(uuid, IO.pure(Some(2)), minSegments = 2, keepTail = 0, maxEvents = 4)
        .compile
        .toList
      readAgain <- log.readContiguousTail(uuid)
    yield
      assertEquals(
        merged.map(_.mergedKey),
        List(s"$uuid/2/seg-5-8.ndjson.gz", s"$uuid/2/seg-9-10.ndjson.gz")
      )
      assertEquals(
        segments,
        List("1/seg-1-7", "1/seg-11-11", "1/seg-12-12", "2/seg-5-8", "2/seg-9-10")
          .map(s => s"$uuid/$s.ndjson.gz")
      )
      assertEquals(read, events)
      assertEquals(again.map(_.mergedKey), List(s"$uuid/2/seg-9-12.ndjson.gz"))
      assertEquals(readAgain, events)

  test("a merge between two pages of a listing hides no event"):
    val events = (1 to 6).toList.map(i => evt(f"019ecc8f-c1cd-7fc2-ace1-$i%012d"))
    for
      (log, ops) <- freshLog
      _ <- events.zipWithIndex.traverse((event, index) =>
        log.seedSegment(uuid, 9, index + 1L, index + 1L, List(event))
      )
      _ <- log.claimHeadAt(uuid, epoch = 11, durableTailSeq = 6)
      isMerged <- Ref.of[IO, Boolean](false)
      lateMerge = log.seedSegment(uuid, 10, 3, 4, events.slice(2, 4)) *>
        ops.deleteAll(List(3, 4).map(i => s"$uuid/9/seg-$i-$i.ndjson.gz"))
      // Page one ends before "10/seg-3-4", and page two starts after it.
      paged = new S3Ops:
        def put(k: String, b: Array[Byte], p: Precondition) = ops.put(k, b, p)
        def get(k: String) = ops.get(k)
        def deleteAll(k: List[String]) = ops.deleteAll(k)
        def location = ops.location
        def until(deadline: RetryDeadline) = this
        def list(prefix: String) =
          isMerged.getAndSet(true).flatMap {
            case true => ops.list(prefix)
            case false => lateMerge *> ops.list(prefix).map(_.filterNot(_.contains("/10/")))
          }
      read <- InMemoryS3Ops.logOver(paged).readContiguousTail(uuid)
    yield assertEquals(read, events)

  test("a log that changes on every listing fails the read"):
    for
      (log, ops, events) <- singleEventLog(1)
      listings <- Ref.of[IO, Int](0)
      changing = interleaved(
        ops,
        onList = listings
          .updateAndGet(_ + 1)
          .flatMap(count => log.seedSegment(uuid, count + 1L, 1, 1, events).void)
      )
      failure <- changing.readContiguousTail(uuid).attempt
    yield assertEquals(
      failure.left.map(_.getMessage),
      Left(s"[s3-event-log] $uuid kept changing during a read")
    )

  test("repeated boots with nothing new to merge rewrite nothing"):
    val events = (1 to 200).toList.map(i => evt(f"019ecc8f-c1cd-7fc2-ace1-$i%012d"))
    for
      (log, ops) <- freshLog
      _ <- events
        .grouped(5)
        .toList
        .zipWithIndex
        .traverse((batch, index) => log.seedSegment(uuid, 1, index * 5L + 1, index * 5L + 5, batch))
      _ <- coverWithHead(log, 200)
      boot = (epoch: Long) =>
        log.claimHead(uuid, epoch) *>
          log.compact(uuid, IO.pure(Some(epoch)), maxEvents = 12).compile.toList
      first <- boot(2)
      segments <- ops.list(uuid)
      later <- List(3L, 4L).traverse(boot)
      segmentsAfter <- ops.list(uuid)
      read <- log.readContiguousTail(uuid)
    yield
      assertEquals(
        first.map(o => (o.firstSeq, o.lastSeq, o.segmentsCompacted)),
        (1L to 171L by 10L).toList.map(firstSeq => (firstSeq, firstSeq + 9, 2))
      )
      assertEquals(later, List(Nil, Nil))
      assertEquals(segmentsAfter, segments)
      assertEquals(read, events)

  test("compact reads the log once for all its groups"):
    for
      (log, ops, events) <- singleEventLog(7)
      listings <- Ref.of[IO, Int](0)
      merged <- interleaved(ops, onList = listings.update(_ + 1))
        .compact(uuid, IO.pure(Some(1)), minSegments = 2, keepTail = 0, maxEvents = 3)
        .compile
        .toList
      listed <- listings.get
      read <- log.readContiguousTail(uuid)
    yield
      assertEquals(merged.map(o => (o.firstSeq, o.lastSeq)), List((1L, 3L), (4L, 6L)))
      assertEquals(listed, 2, "one read lists twice")
      assertEquals(read, events)

  // HEAD moves to epoch 2 after the first merge.
  private def mergedAcrossHandoff(epochAfterHandoff: Long): IO[List[String]] =
    for
      (log, ops, _) <- singleEventLog(4)
      epoch <- Ref.of[IO, Long](1)
      handoff = log.claimHeadAt(uuid, epoch = 2, durableTailSeq = 4) *> epoch.set(epochAfterHandoff)
      merged <- interleaved(ops, afterDelete = handoff)
        .compact(uuid, epoch.get.map(Some(_)), minSegments = 2, keepTail = 0, maxEvents = 2)
        .compile
        .toList
    yield merged.map(_.mergedKey)

  test("compact stops at the next group once another writer owns HEAD"):
    mergedAcrossHandoff(epochAfterHandoff = 1).assertEquals(List(s"$uuid/1/seg-1-2.ndjson.gz"))

  test("compact stops at the next group once its process stopped writing"):
    for
      (_, ops, _) <- singleEventLog(4)
      epoch <- Ref.of[IO, Option[Long]](Some(1))
      merged <- interleaved(ops, afterDelete = epoch.set(None))
        .compact(uuid, epoch.get, minSegments = 2, keepTail = 0, maxEvents = 2)
        .compile
        .toList
    yield assertEquals(merged.map(_.mergedKey), List(s"$uuid/1/seg-1-2.ndjson.gz"))

  test("a compaction schedule that never waits between looks is refused"):
    val error = intercept[IllegalArgumentException](CompactionSchedule(checkEvery = Duration.Zero))
    assertEquals(error.getMessage, "requirement failed: checkEvery (0 days) must be > 0")

  test("compact goes on under the epoch of a writer that resumed after a failed reload"):
    mergedAcrossHandoff(epochAfterHandoff = 2)
      .assertEquals(List(s"$uuid/1/seg-1-2.ndjson.gz", s"$uuid/2/seg-3-4.ndjson.gz"))

  test("wipePrefix removes every object under the app prefix"):
    for
      (log, ops) <- freshLog
      _ <- log.acquireOrFail(uuid, "A", 1000, 100)
      _ <- log.claimHead(uuid, 1)
      _ <- log.seedSegment(uuid, 1, 1, 1, List(evt("019ecc8f-c1cd-7fc2-ace1-f9f023163801")))
      before <- ops.list(uuid)
      _ <- log.wipePrefix(uuid)
      after <- ops.list(uuid)
    yield
      assert(before.nonEmpty, "precondition: objects exist")
      assertEquals(after, Nil, "prefix wiped — reset is not a no-op")

  test("fencedWipePrefix raises when S3 refuses the HEAD claim, and wipes nothing"):
    for
      (canonical, ops) <- freshLog
      _ <- canonical.seedSegment(uuid, 1, 1, 1, List(evt("019ecc8f-c1cd-7fc2-ace1-f9f023163801")))
      refusing = FaultyS3Ops.over(ops)(call =>
        IO.pure(
          if call == FaultyS3Ops.Call.Put(s"$uuid/HEAD") then
            FaultyS3Ops.Fault.Fail(S3Failure.Rejected(403, "AccessDenied"))
          else FaultyS3Ops.Fault.Pass
        )
      )
      wiped <- refusing
        .fencedWipePrefix(uuid, "supervisor", ttlMs = 100)
        .timeout(5.seconds)
        .attempt
      segments <- ops.list(uuid).map(_.filter(_.contains("/seg-")))
    yield
      assertEquals(
        wiped.left.map(_.getMessage),
        Left(s"[s3-event-log] claim $uuid/HEAD failed: S3 rejected the request (403 AccessDenied)")
      )
      assertEquals(segments, List(s"$uuid/1/seg-1-1.ndjson.gz"))

  test("fencedWipePrefix wipes at once when LEASE is gone and HEAD holds a later epoch"):
    for
      (log, ops) <- freshLog
      _ <- log.claimHead(uuid, epoch = 9)
      _ <- log.fencedWipePrefix(uuid, "supervisor", ttlMs = 1.hour.toMillis).timeout(5.seconds)
      after <- ops.list(uuid)
    yield assertEquals(after, Nil)

  test("fencedWipePrefix bumps the epoch + wipes; a stale-epoch shipper is then refused"):
    for
      (log, ops) <- freshLog
      // App A owns epoch 1, claimed HEAD, shipped a segment.
      _ <- log.acquireOrFail(uuid, "A", 1000, 100)
      h0 <- log.claimHead(uuid, 1).map(_.toOption.get)
      _ <- log.seedSegment(uuid, 1, 1, 1, List(evt("019ecc8f-c1cd-7fc2-ace1-f9f023163801")))
      before <- ops.list(uuid)
      // reset/delete fence + wipe (the setup lease is long expired vs the wall clock fencedWipePrefix
      // reads, so it CAS-acquires the next epoch immediately, then wipes everything).
      _ <- log.fencedWipePrefix(uuid, "supervisor", ttlMs = 100)
      after <- ops.list(uuid)
      // A's ship fiber, still holding the epoch-1 HEAD etag, finds HEAD wiped: S3 answers 404.
      zombie <- log.advanceHead(uuid, h0, lastSeq = 2)
    yield
      assert(before.nonEmpty, "precondition: A's objects exist")
      assertEquals(after, Nil, "fenced wipe removed every object (segments + LEASE + HEAD)")
      assertEquals(
        zombie,
        Left(S3Failure.Rejected(404, "NoSuchKey")),
        "a stale-epoch shipper is refused after the fenced wipe"
      )
