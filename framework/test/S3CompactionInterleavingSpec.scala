package marcel.test

import cats.data.NonEmptyList
import cats.effect.std.Queue
import cats.effect.syntax.all.*
import cats.effect.{FiberIO, IO, Ref}
import cats.syntax.all.*
import marcel.core.*
import marcel.runtime.*
import marcel.runtime.store.*
import marcel.runtime.store.S3EventLog.SegMeta
import munit.CatsEffectSuite

import java.time.Instant
import scala.annotation.tailrec
import scala.concurrent.duration.*
import scala.util.Random

class S3CompactionInterleavingSpec extends CatsEffectSuite:
  import S3CompactionInterleavingSpec.*

  override val munitIOTimeout: Duration = 60.seconds

  private def assertNeverLosesEvents(schedules: List[Schedule]): IO[Unit] =
    schedules
      .parTraverseN(4)(schedule => lossIn(schedule).map(_.tupleLeft(schedule.seed)))
      .map(_.flatten)
      .map(losses => assertEquals(losses, Nil, s"${losses.size} of ${schedules.size} lost events"))

  test("0.2.0 merges at any time, group merges and handoffs never lose an acknowledged event"):
    assertNeverLosesEvents(schedules(count = 600, LegacyPlan.AnyTime))

  test("a segment its writer never committed is never read in place of the acknowledged events"):
    assertNeverLosesEvents(schedules(count = 600, LegacyPlan.UnderOwnLease))

object S3CompactionInterleavingSpec:
  private val Uuid = "app"

  // Keys sort as text, so "10/" is listed before "9/".
  private val FirstEpoch = 8L

  private val UnreadableByLegacy = "0.2.0 cannot read this HEAD"

  enum Step:
    case Commit(eventCount: Int)

    /** A later epoch claims HEAD. The writer it replaces stored `uncommittedEvents` in vain. */
    case TakeOver(uncommittedEvents: Int)

    /** One of the merges in progress makes its next S3 call. */
    case AdvanceMerge(pick: Int)

    /** A boot whose every listing has two pages, with `mergeCalls` S3 calls between them. */
    case BootDuringMerge(pick: Int, mergeCalls: Int)

  enum LegacyPlan:
    /** A 0.2.0 writer may list the segments to merge after a later epoch replaced it. */
    case AnyTime

    /** It lists them before, so a replaced writer may also leave an uncommitted segment. */
    case UnderOwnLease

  /** Epochs up to `lastLegacyEpoch` compact as 0.2.0 does, the later ones as this version does. */
  final case class Schedule(
      seed: Int,
      initialEvents: Int,
      lastLegacyEpoch: Long,
      keepTail: Int,
      maxEvents: Int,
      legacyPlan: LegacyPlan,
      steps: List[Step]
  )

  def schedules(count: Int, legacyPlan: LegacyPlan): List[Schedule] =
    (1 to count).toList.map { seed =>
      val random = Random(seed)
      Schedule(
        seed = seed,
        initialEvents = random.between(10, 20),
        lastLegacyEpoch = FirstEpoch + random.between(0, 3),
        keepTail = random.between(1, 5),
        maxEvents = random.between(2, 7),
        legacyPlan = legacyPlan,
        steps = List.fill(80)(random.nextInt(100) match
          case roll if roll < 12 => Step.Commit(random.between(1, 4))
          case roll if roll < 18 =>
            Step.TakeOver(legacyPlan match
              case LegacyPlan.AnyTime => 0
              case LegacyPlan.UnderOwnLease => random.between(0, 7))
          case roll if roll < 30 =>
            Step.BootDuringMerge(random.nextInt(1_000), mergeCalls = random.between(1, 9))
          case _ => Step.AdvanceMerge(random.nextInt(1_000)))
      )
    }

  /** Work that stops before each S3 call it makes until the schedule lets it go on. */
  final class SteppedMerge private (turns: Queue[IO, Unit], stops: Queue[IO, SteppedMerge.Stop]):
    import SteppedMerge.*

    private val pause: IO[Unit] = stops.offer(Stop.Paused) *> turns.take

    private def paused(inner: S3Ops): S3Ops = new S3Ops:
      def put(key: String, bytes: Array[Byte], pre: Precondition) =
        pause *> inner.put(key, bytes, pre)
      // Reads of one merge run in parallel, so they share the turn before them.
      def get(key: String) =
        if key.endsWith("/HEAD") then inner.get(key) <* pause else inner.get(key)
      def list(prefix: String) = inner.list(prefix) <* pause
      def deleteAll(keys: List[String]) =
        keys.traverse_(key => pause *> inner.deleteAll(List(key)))
      def location = inner.location
      def until(deadline: RetryDeadline) = this

    private def start(ops: S3Ops, merge: S3Ops => IO[Unit]): IO[FiberIO[Unit]] =
      (pause *> merge(paused(ops))).attempt.flatMap {
        case Left(error) if !isAbandoned(error) => stops.offer(Stop.Failed(error))
        case _ => stops.offer(Stop.Finished)
      }.start

    private def nextStop: IO[Boolean] = stops.take.flatMap {
      case Stop.Paused => IO.pure(true)
      case Stop.Finished => IO.pure(false)
      case Stop.Failed(error) => IO.raiseError(error)
    }

    /** Whether the merge has more to do. */
    def advance: IO[Boolean] = turns.offer(()) *> nextStop

  object SteppedMerge:
    enum Stop:
      case Paused, Finished
      case Failed(error: Throwable)

    /** Whether the log changed under a reader, which then failed instead of misreading it. */
    def isAbandoned(error: Throwable): Boolean =
      List("vanished segment", "kept changing during a read", UnreadableByLegacy).exists(
        error.getMessage.contains
      )

    /** The merge, stopped before its first S3 call. */
    def started(ops: S3Ops)(merge: S3Ops => IO[Unit]): IO[SteppedMerge] =
      for
        turns <- Queue.unbounded[IO, Unit]
        stops <- Queue.unbounded[IO, Stop]
        stepped = SteppedMerge(turns, stops)
        _ <- stepped.start(ops, merge)
        _ <- stepped.nextStop
      yield stepped

  /** 0.2.0 merges the whole chain under the kept tail, with no look at who owns HEAD. */
  private def legacyCompaction(ops: S3Ops, epoch: Long, keepTail: Int): IO[Unit] =
    legacyChain(ops).flatMap { chain =>
      NonEmptyList.fromList(chain.dropRight(keepTail)).filter(_.size >= 2).traverse_ { group =>
        val mergedKey =
          s"$Uuid/$epoch/seg-${group.head.firstSeq}-${group.last.lastSeq}.ndjson"
        for
          bodies <- group.toList.traverse(segment =>
            ops.get(segment.key).flatMap {
              case Right(Some((bytes, _))) => IO.pure(String(bytes, "UTF-8"))
              case _ => IO.raiseError(IllegalStateException(s"vanished segment ${segment.key}"))
            }
          )
          _ <- ops.put(mergedKey, bodies.mkString("\n").getBytes("UTF-8"), Precondition.IfAbsent)
          _ <- ops.deleteAll(group.toList.map(_.key).filter(_ != mergedKey))
        yield ()
      }
    }

  private def legacyChain(ops: S3Ops): IO[List[SegMeta]] =
    def readHead: IO[HeadBody] = ops.get(s"$Uuid/HEAD").flatMap {
      case Right(Some((bytes, _))) =>
        val head = usableHead(bytes)
        IO.raiseWhen(head.segmentEncoding != SegmentEncoding.Plain)(
          IllegalStateException(UnreadableByLegacy)
        ).as(head)
      case missing => IO.raiseError(AssertionError(s"HEAD: $missing"))
    }
    for
      head <- readHead
      keys <- ops.list(s"$Uuid/")
      chain = legacyChoice(
        keys
          .filter(_.endsWith(".ndjson"))
          .flatMap(S3EventLog.parseSegKey)
          .filter(_.lastSeq <= head.lastSeq)
      )
      isWhole = chain.lastOption.exists(_.lastSeq == head.lastSeq)
      isSettled <- if isWhole then IO.pure(true) else readHead.map(_ == head)
      settled <- if isSettled then IO.pure(chain) else legacyChain(ops)
    yield settled

  private def legacyChoice(segments: List[SegMeta]): List[SegMeta] =
    val byFirst = segments.groupBy(_.firstSeq)
    @tailrec
    def walk(expected: Long, chain: List[SegMeta]): List[SegMeta] =
      byFirst.get(expected) match
        case None => chain.reverse
        case Some(candidates) =>
          val chosen = candidates.maxBy(segment => (segment.epoch, segment.lastSeq))
          walk(chosen.lastSeq + 1, chosen :: chain)
    walk(1L, Nil)

  private final case class World(
      log: S3EventLog,
      ops: S3Ops,
      schedule: Schedule,
      head: Head,
      acknowledged: List[Event],
      eventsMade: Int,
      merges: Vector[SteppedMerge]
  ):
    private def freshEvents(count: Int): List[Event] =
      List.tabulate(count)(index => event(eventsMade + index))

    private val isLegacy: Boolean = head.epoch <= schedule.lastLegacyEpoch

    private def store(events: List[Event]): IO[Unit] =
      if isLegacy then ops.putPlainSegment(Uuid, head.epoch, head.lastSeq + 1, events)
      else
        log
          .seedSegment(Uuid, head.epoch, head.lastSeq + 1, head.lastSeq + events.size, events)
          .flatMap(S3Failure.orRaise("ship"))
          .void

    def commit(eventCount: Int): IO[World] =
      val events = freshEvents(eventCount)
      for
        _ <- store(events)
        advanced <- log
          .advanceHead(
            Uuid,
            head,
            head.lastSeq + eventCount,
            if isLegacy then SegmentEncoding.Plain else SegmentEncoding.Gzip
          )
          .flatMap(S3Failure.orRaise("advance HEAD"))
      yield copy(
        head = advanced,
        acknowledged = acknowledged ++ events,
        eventsMade = eventsMade + eventCount
      )

    def takeOver(uncommittedEvents: Int): IO[World] =
      val epoch = head.epoch + 1
      for
        _ <- IO.whenA(uncommittedEvents > 0)(store(freshEvents(uncommittedEvents)))
        claimed <- log
          .claimHead(Uuid, epoch)
          .flatMap(S3Failure.orRaise("claim HEAD"))
        next <- copy(head = claimed, eventsMade = eventsMade + uncommittedEvents).startMerge
      yield next

    def startMerge: IO[World] =
      SteppedMerge
        .started(ops)(stepped =>
          if isLegacy then legacyCompaction(stepped, head.epoch, schedule.keepTail)
          else
            S3EventLog
              .over(stepped)
              .compact(
                Uuid,
                IO.pure(Some(head.epoch)),
                minSegments = 2,
                keepTail = schedule.keepTail,
                maxEvents = schedule.maxEvents
              )
              .compile
              .drain
        )
        .flatTap(merge =>
          IO.whenA(isLegacy && schedule.legacyPlan == LegacyPlan.UnderOwnLease)(
            merge.advance *> merge.advance.void
          )
        )
        .map(merge => copy(merges = merges :+ merge))

    def advanceMerge(pick: Int): IO[World] =
      if merges.isEmpty then IO.pure(this)
      else
        val index = pick % merges.size
        merges(index).advance.map(isUnfinished =>
          if isUnfinished then this else copy(merges = merges.patch(index, Nil, 1))
        )

    /** The world after the boot, or what it read wrong. A boot that fails loses nothing. */
    def bootDuringMerge(pick: Int, mergeCalls: Int): IO[Either[String, World]] =
      Ref.of[IO, World](this).flatMap { world =>
        val advance = world.get.flatMap(_.advanceMerge(pick)).flatMap(world.set)
        val paged = new S3Ops:
          def put(key: String, bytes: Array[Byte], pre: Precondition) = ops.put(key, bytes, pre)
          def get(key: String) = ops.get(key)
          def list(prefix: String) =
            for
              before <- ops.list(prefix)
              firstPage = before.take(1 + pick % before.size)
              _ <- advance.replicateA_(mergeCalls)
              after <- ops.list(prefix)
            yield firstPage ++ after.filter(_ > firstPage.last)
          def deleteAll(keys: List[String]) = ops.deleteAll(keys)
          def location = ops.location
          def until(deadline: RetryDeadline) = this
        S3EventLog.over(paged).canonicalEvents(Uuid).compile.toList.attempt.flatMap {
          case Right(read) if read != acknowledged =>
            IO.pure(Left(s"a boot read ${read.size} of ${acknowledged.size} events"))
          case Left(error) if !SteppedMerge.isAbandoned(error) => IO.raiseError(error)
          case _ => world.get.map(Right(_))
        }
      }

    def take(step: Step): IO[Either[String, World]] = step match
      case Step.Commit(eventCount) => commit(eventCount).map(Right(_))
      case Step.TakeOver(uncommittedEvents) => takeOver(uncommittedEvents).map(Right(_))
      case Step.AdvanceMerge(pick) => advanceMerge(pick).map(Right(_))
      case Step.BootDuringMerge(pick, mergeCalls) => bootDuringMerge(pick, mergeCalls)

    def loss: IO[Option[String]] =
      log.canonicalEvents(Uuid).compile.toList.flatMap { read =>
        if read == acknowledged then IO.pure(None)
        else
          ops
            .list(Uuid)
            .map(keys =>
              Some(s"read ${read.size} of ${acknowledged.size} events from ${keys.mkString(" ")}")
            )
      }

  /** What a boot would have read wrong at the first step that broke the log, if any did. */
  def lossIn(schedule: Schedule): IO[Option[String]] =
    def afterEach(world: World, steps: List[Step], keysRead: List[String]): IO[Option[String]] =
      world.ops.list(Uuid).flatMap { keys =>
        // Segments are write-once, so the same keys hold the same log.
        (if keys == keysRead then IO.none else world.loss).flatMap {
          case None =>
            steps match
              case step :: rest =>
                world
                  .take(step)
                  .flatMap(_.fold(loss => IO.pure(Some(loss)), afterEach(_, rest, keys)))
              case Nil if world.merges.isEmpty => IO.none
              case Nil => world.advanceMerge(schedule.seed).flatMap(afterEach(_, Nil, keys))
          case loss => IO.pure(loss)
        }
      }
    for
      (log, ops) <- InMemoryS3Ops.fresh
      head <- log
        .claimHead(Uuid, FirstEpoch)
        .flatMap(S3Failure.orRaise("claim"))
      empty = World(log, ops, schedule, head, Nil, eventsMade = 0, Vector.empty)
      seeded <- List.fill(schedule.initialEvents)(1).foldM(empty)(_.commit(_))
      started <- seeded.startMerge
      loss <- afterEach(started, schedule.steps, keysRead = Nil)
    yield loss

  private def event(index: Int): Event =
    Event.CommandInvoked(
      EventEnvelope(EventId(s"event-$index"), Instant.EPOCH, TxnId(s"txn-$index")),
      CommandName("X"),
      Map.empty,
      None,
      ClientReqId("request")
    )
