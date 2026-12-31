package marcel.test

import cats.effect.testkit.TestControl
import cats.effect.syntax.all.*
import cats.effect.{IO, Ref}
import cats.syntax.all.*
import io.circe.parser.parse
import marcel.core.*
import marcel.runtime.store.*
import marcel.runtime.store.S3EventLogShipper.RecentLimits
import munit.CatsEffectSuite

import java.time.Instant
import scala.concurrent.duration.*
import scala.util.Random

/** Writers that overlap, merges and readers, on an S3 that delays, loses answers and repeats. */
class OnePutSimulationSpec extends CatsEffectSuite:
  import OnePutSimulationSpec.*
  override val munitIOTimeout: Duration = 60.minutes

  test("no schedule loses, invents or reorders an event"):
    val Array(from, count) =
      java.nio.file.Files
        .readString(java.nio.file.Path.of("/tmp/w/sim.cfg"))
        .trim
        .split(" ")
        .map(_.toInt): @unchecked
    (from until from + count).toList
      .parTraverseN(3)(seed =>
        TestControl.executeEmbed(run(seed)).attempt.map {
          case Right(report) => report
          case Left(error) => Report(seed, List(s"crashed: $error"), Map.empty)
        }
      )
      .flatMap { reports =>
        val bad = reports.filter(_.problems.nonEmpty)
        val totals = reports.foldMap(_.counts)
        IO.println(s"SIM seeds=${reports.size} bad=${bad.size} totals=${totals.toList.sorted}") *>
          bad.take(5).traverse_(r => IO.println(s"BAD seed ${r.seed}: ${r.problems.take(3)}")) *>
          IO(assertEquals(bad.map(_.seed), Nil))
      }

object OnePutSimulationSpec:
  final case class Report(seed: Int, problems: List[String], counts: Map[String, Int])
  private val Uuid = "app"

  private def event(id: String): Event = Event.CommandInvoked(
    EventEnvelope(EventId(id), Instant.EPOCH, TxnId(id)),
    CommandName("X"),
    Map.empty,
    None,
    ClientReqId("r")
  )

  private final class World(seed: Int, inner: S3Ops):
    private val random = Random(seed)
    def int(n: Int): IO[Int] = IO(random.nextInt(n))
    def chance(percent: Int): IO[Boolean] = int(100).map(_ < percent)
    val counts: Ref[IO, Map[String, Int]] = Ref.unsafe(Map.empty)
    val problems: Ref[IO, List[String]] = Ref.unsafe(Nil)
    def count(what: String): IO[Unit] = counts.update(_ |+| Map(what -> 1))
    def problem(what: String): IO[Unit] = problems.update(what :: _)
    // Mostly quick; now and then a pause longer than whole generations.
    val pause: IO[Unit] = int(100).flatMap {
      case roll if roll < 80 => int(30).flatMap(ms => IO.sleep(ms.millis))
      case roll if roll < 97 => int(1_000).flatMap(ms => IO.sleep(ms.millis))
      case _ => int(20_000).flatMap(ms => IO.sleep(ms.millis))
    }
    private val lost: S3Failure = S3Failure.Inconclusive(RuntimeException("lost"))

    val ops: S3Ops = new S3Ops:
      def put(key: String, bytes: Array[Byte], pre: Precondition) =
        val send = pause *> inner.put(key, bytes, pre)
        val kind = if key.endsWith("HEAD") then "head" else "segment"
        val late = (IO.sleep(5.seconds) *> pause *> pause *> inner.put(key, bytes, pre)).flatMap {
          case Right(_) => count(s"$kind put applied after its writer gave up on it")
          case Left(_) => IO.unit
        }
        count(s"$kind puts") *> int(100).flatMap {
          case roll if roll < 78 => send <* pause
          case roll if roll < 84 => send *> pause.as(Left(lost))
          case roll if roll < 89 => late.start *> pause.as(Left(lost))
          case roll if roll < 93 => late.start *> send <* pause
          case roll if roll < 97 => pause.as(Left(lost))
          case _ => pause.as(Left(S3Failure.Conflict))
        }
      def get(key: String) = chance(4).ifM(
        pause.as(Left(lost)),
        pause *> inner.get(key) <* pause
      )
      // Two pages, with a pause between them.
      def list(prefix: String) =
        for
          before <- pause *> inner.list(prefix)
          cut <- int(before.size + 1)
          first = before.take(cut)
          _ <- pause
          after <- inner.list(prefix)
        yield first ++ after.filter(key => first.lastOption.forall(key > _))
      def deleteAll(keys: List[String]) =
        keys.traverse_(key =>
          pause *> chance(10).ifM(
            (pause *> pause *> inner.deleteAll(List(key))).start.void,
            inner.deleteAll(List(key))
          )
        )
      def until(deadline: RetryDeadline) = this

  private def run(seed: Int): IO[Report] =
    InMemoryS3Ops.fresh.flatMap { (cleanLog, clean) =>
      val world = World(seed, clean)
      import world.*
      val log = S3EventLog.over(ops)
      val acked = Ref.unsafe[IO, Map[Long, String]](Map.empty)
      val refused = Ref.unsafe[IO, Set[String]](Set.empty)
      val reads = Ref.unsafe[IO, List[(String, List[String])]](Nil)
      val epochs = Ref.unsafe[IO, Long](1L)

      def ids(events: List[Event]) = events.map(_.envelope.id.value)

      def readAll(who: String): IO[Option[List[Event]]] =
        acked.get.flatMap { before =>
          log.canonicalEvents(Uuid).compile.toList.attempt.flatMap {
            case Left(_) => count("read failed loudly").as(None)
            case Right(events) =>
              val got = ids(events).toVector
              val missing = before.filter((seq, id) => got.lift(seq.toInt - 1) != Some(id))
              count("reads") *> reads.update((who, got.toList) :: _) *>
                problem(s"$who missed acknowledged $missing")
                  .whenA(missing.nonEmpty)
                  .as(Some(events))
          }
        }

      def claim(epoch: Long, tries: Int = 6): IO[Option[Head]] =
        log.claimHead(Uuid, epoch, 0L).flatMap {
          case Right(head) => IO.pure(Some(head))
          case Left(S3Failure.HeadOwnedByLaterEpoch(_, _)) => IO.pure(None)
          case Left(_) if tries > 0 => pause *> claim(epoch, tries - 1)
          case Left(_) => IO.pure(None)
        }

      def merge(epoch: Long): IO[Unit] =
        (int(3), int(8)).flatMapN((keep, most) =>
          log
            .compact(Uuid, IO.pure(epoch), 2, keep, most + 2)
            .evalMap(_ => count("merges"))
            .compile
            .drain
            .attempt
            .void
        )

      def write(shipper: S3EventLogShipper, epoch: Long, from: Long, left: Int): IO[Unit] =
        if left == 0 then IO.unit
        else
          for
            size <- chance(10).ifM(int(6).map(_ + 6), int(3).map(_ + 1))
            batch = List.tabulate(size)(i => event(s"$epoch:${from + i}"))
            last = from + size - 1
            outcome <- shipper.commit(from, last, batch)
            _ <- chance(12).ifM((pause *> merge(epoch)).start.void, IO.unit)
            _ <- pause
            _ <- outcome match
              case SegmentCommit.Committed(_) =>
                val mine = batch.zipWithIndex.map((e, i) => (from + i, e.envelope.id.value)).toMap
                acked
                  .modify(all => (all ++ mine, mine.keySet.intersect(all.keySet)))
                  .flatMap(twice =>
                    problem(s"seq acknowledged twice: $twice").whenA(twice.nonEmpty)
                  ) *> count("commits") *> write(shipper, epoch, last + 1, left - 1)
              case SegmentCommit.NotCommitted(_) =>
                refused.update(_ ++ ids(batch)) *> count("commits refused")
              case SegmentCommit.Unknown(_) => count("commits unknown")
          yield ()

      val writer: IO[Unit] =
        for
          epoch <- epochs.updateAndGet(_ + 1)
          head <- claim(epoch)
          _ <- head.traverse_ { claimed =>
            readAll(s"boot $epoch").flatMap(_.traverse_ { events =>
              val seen = events.size.toLong
              // A boot reads after its claim; more events mean that it was replaced meanwhile.
              if seen != claimed.lastSeq then count("replaced during boot")
              else
                for
                  flushAt <- int(5).map(_ + 2)
                  budget <- chance(50).ifM(int(6).map(_ + 1), IO.pure(40))
                  shipper = S3EventLogShipper(
                    Uuid,
                    Ref.unsafe(claimed),
                    IO.pure(ShipRetryPolicy(budget.seconds, 250.millis, 5.seconds, 500.millis)),
                    log,
                    // An event takes some 170 bytes.
                    RecentLimits(900L, flushAt, 100_000L, 2_500L)
                  )
                  commits <- int(25)
                  _ <- write(shipper, epoch, seen + 1, commits)
                yield ()
            })
          }
        yield ()

      // Follows the log as a prepared machine does: only what comes after its own end.
      def follow(own: Vector[String], left: Int): IO[Unit] =
        if left == 0 then reads.update(("standby", own.toList) :: _)
        else
          pause *> log.canonicalEvents(Uuid, own.size.toLong).compile.toList.attempt.flatMap {
            case Right(more) => count("standby reads") *> follow(own ++ ids(more), left - 1)
            case Left(_) => count("standby read failed loudly") *> follow(own, left - 1)
          }

      val old = List.tabulate(5)(i => event(s"old:${i + 1}"))
      for
        // An app of the previous format.
        _ <- cleanLog.seedSegment(Uuid, 1, 1, 2, old.take(2))
        _ <- cleanLog.seedSegment(Uuid, 1, 3, 5, old.drop(2))
        _ <- cleanLog.seedSegment(Uuid, 1, 6, 7, List(event("never:6"), event("never:7")))
        _ <- clean.put(s"$Uuid/HEAD", """{"epoch":1,"lastSeq":5}""".getBytes, Precondition.Always)
        _ <- refused.set(Set("never:6", "never:7"))
        _ <- acked.set(old.zipWithIndex.map((e, i) => (i + 1L, e.envelope.id.value)).toMap)
        generations <- int(5).map(_ + 2)
        writers <- List
          .fill(generations)(())
          .traverse(_ => int(15_000).flatMap(ms => IO.sleep(ms.millis)) *> writer.start)
          .start
        standbys <- List.fill(2)(follow(old.map(_.envelope.id.value).toVector, 25).start).sequence
        all <- writers.joinWithNever
        _ <- all.traverse_(_.joinWithNever)
        _ <- standbys.traverse_(_.joinWithNever)
        _ <- IO.sleep(10.minutes)
        finalEvents <- cleanLog.canonicalEvents(Uuid).compile.toList
        ends = ids(finalEvents)
        ackedAll <- acked.get
        refusedAll <- refused.get
        seenAll <- reads.get
        _ <- problem("an acknowledged event is not in the log")
          .whenA(ackedAll.exists((seq, id) => ends.lift(seq.toInt - 1) != Some(id)))
        _ <- problem("a refused event is in the log").whenA(ends.exists(refusedAll))
        _ <- problem("an event is there twice").whenA(ends.distinct.size != ends.size)
        _ <- seenAll.traverse_((who, got) =>
          problem(s"$who read a log that is not the start of the final one").whenA(
            !ends.startsWith(got)
          )
        )
        head <- clean.stored(s"$Uuid/HEAD")
        _ <- problem("HEAD has no format")
          .whenA(
            !head.exists((b, _) =>
              parse(String(b)).exists(_.hcursor.get[Int]("format").contains(2))
            )
          )
        found <- problems.get
        totals <- counts.get
      yield Report(seed, found, totals |+| Map("events" -> ends.size))
    }
