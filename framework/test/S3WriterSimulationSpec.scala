package marcel.test

import cats.effect.syntax.all.*
import cats.effect.testkit.TestControl
import cats.effect.{IO, Ref}
import cats.syntax.all.*
import marcel.core.*
import marcel.runtime.store.*
import munit.CatsEffectSuite

import java.nio.charset.StandardCharsets.UTF_8
import java.time.Instant
import java.util.Base64
import scala.concurrent.duration.*
import scala.util.Random

/** Writers that overlap, merges and readers, on an S3 that delays and fails. */
class S3WriterSimulationSpec extends CatsEffectSuite:
  import S3WriterSimulationSpec.*

  override val munitIOTimeout: Duration = 2.minutes

  test("no schedule of writers, merges and lost answers loses, invents or reorders an event"):
    (FirstSeed until FirstSeed + SeedCount).toList
      .parTraverseN(4)(simulated)
      .map { reports =>
        val counts = reports.foldMap(_.counts)
        assertEquals(reports.filter(_.problems.nonEmpty), Nil)
        List(
          "commits",
          "commits refused",
          "commits unknown",
          RepeatedCommit,
          "merges",
          "segment puts",
          LatePut,
          PlainLog
        )
          .foreach(what => assert(counts.getOrElse(what, 0) > 0, s"no $what in $counts"))
      }

  test("a seed gives the same schedule each time"):
    List.fill(2)(FirstSeed).traverse(simulated).map { reports =>
      assertEquals(reports.map(_.log.size > 5), List(true, true))
      assertEquals(reports.distinct.size, 1)
    }

object S3WriterSimulationSpec:
  private val FirstSeed = 1
  private val SeedCount = 150
  private val RepeatedCommit = "commits repeated"
  private val PlainLog = "logs left with a HEAD that names plain segments"
  private val LatePut = "head put applied after its writer gave up on it"

  private final case class Report(
      seed: Int,
      problems: List[String],
      counts: Map[String, Int],
      log: List[String]
  )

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
          case roll if roll < 74 => send <* pause
          case roll if roll < 80 => send *> pause.as(Left(lost))
          case roll if roll < 85 => late.start *> pause.as(Left(lost))
          case roll if roll < 89 => late.start *> send <* pause
          case roll if roll < 93 => pause.as(Left(lost))
          case roll if roll < 96 => pause.as(Left(S3Failure.Conflict))
          case _ => pause.as(Left(S3Failure.Rejected(403, "AccessDenied")))
        }
      def get(key: String) = chance(4).ifM(
        pause.as(Left(lost)),
        pause *> inner.get(key) <* pause
      )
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
      def location = inner.location
      def until(deadline: RetryDeadline) = this

  // TestControl reads its seed as the Base64 of a decimal number.
  private def simulated(seed: Int): IO[Report] =
    val schedulerSeed = Base64.getEncoder.encodeToString(seed.toString.getBytes(UTF_8))
    TestControl.executeEmbed(run(seed), seed = Some(schedulerSeed))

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
        log.claimHead(Uuid, epoch).flatMap {
          case Right(head) => IO.pure(Some(head))
          case Left(S3Failure.HeadOwnedByLaterEpoch(_, _)) => IO.pure(None)
          case Left(_) if tries > 0 => pause *> claim(epoch, tries - 1)
          case Left(_) => IO.pure(None)
        }

      def merge(epoch: Long): IO[Unit] =
        (int(3), int(8)).flatMapN((keep, most) =>
          log
            .compact(Uuid, IO.pure(Some(epoch)), minSegments = 2, keep, most + 2)
            .evalMap(_ => count("merges"))
            .compile
            .drain
            .attempt
            .void
        )

      // As a promotion that is asked for again after an unknown outcome.
      def commit(
          shipper: S3EventLogShipper,
          batch: LoggedEvents,
          repeats: Int
      ): IO[CommitOutcome] =
        shipper.commit(batch).flatMap {
          case CommitOutcome.Unknown(_) if repeats > 0 =>
            count(RepeatedCommit) *> pause *> commit(shipper, batch, repeats - 1)
          case outcome => IO.pure(outcome)
        }

      def write(shipper: S3EventLogShipper, epoch: Long, from: Long, left: Int): IO[Unit] =
        if left == 0 then IO.unit
        else
          for
            size <- chance(10).ifM(int(6).map(_ + 6), int(3).map(_ + 1))
            batch = List.tabulate(size)(i => event(s"$epoch:${from + i}"))
            last = from + size - 1
            repeats <- int(3)
            outcome <- commit(shipper, logged(from, batch), repeats)
            _ <- chance(12).ifM((pause *> merge(epoch)).start.void, IO.unit)
            _ <- pause
            _ <- outcome match
              case CommitOutcome.Committed(_) =>
                val mine = batch.zipWithIndex.map((e, i) => (from + i, e.envelope.id.value)).toMap
                acked
                  .modify(all => (all ++ mine, mine.keySet.intersect(all.keySet)))
                  .flatMap(twice =>
                    problem(s"seq acknowledged twice: $twice").whenA(twice.nonEmpty)
                  ) *> count("commits") *> write(shipper, epoch, last + 1, left - 1)
              case CommitOutcome.NotCommitted(_) =>
                refused.update(_ ++ ids(batch)) *> count("commits refused")
              case CommitOutcome.Unknown(_) => count("commits unknown")
          yield ()

      val writer: IO[Unit] =
        for
          epoch <- epochs.updateAndGet(_ + 1)
          head <- claim(epoch)
          _ <- head.traverse_ { claimed =>
            readAll(s"boot $epoch").flatMap(_.traverse_ { events =>
              val seen = events.size.toLong
              // More events than its claim held mean that it was replaced.
              if seen != claimed.lastSeq then count("replaced during boot")
              else
                for
                  headEvents <- int(5).map(_ + 2)
                  headBytes <- int(600).map(_ + 200)
                  budget <- chance(50).ifM(int(6).map(_ + 1), IO.pure(40))
                  shipper = S3EventLogShipper(
                    Uuid,
                    Ref.unsafe(claimed),
                    IO.pure(ShipRetryPolicy(budget.seconds, 250.millis, 5.seconds, 500.millis)),
                    log,
                    HeadCapacity(headEvents, headBytes)
                  )
                  commits <- int(25)
                  _ <- write(shipper, epoch, seen + 1, commits)
                yield ()
            })
          }
        yield ()

      // As a prepared machine does: only what comes after its own end.
      def follow(own: Vector[String], left: Int): IO[Unit] =
        if left == 0 then reads.update(("standby", own.toList) :: _)
        else
          pause *> log.canonicalEvents(Uuid, own.size.toLong).compile.toList.attempt.flatMap {
            case Right(more) => count("standby reads") *> follow(own ++ ids(more), left - 1)
            case Left(_) => count("standby read failed loudly") *> follow(own, left - 1)
          }

      val old = List.tabulate(5)(i => event(s"old:${i + 1}"))
      for
        _ <- clean.putPlainSegment(Uuid, 1, 1, old.take(2))
        _ <- clean.putPlainSegment(Uuid, 1, 3, old.drop(2))
        _ <- clean.putPlainSegment(Uuid, 1, 6, List(event("never:6"), event("never:7")))
        _ <- clean.put(
          s"$Uuid/HEAD",
          """{"epoch":1,"lastSeq":5}""".getBytes("UTF-8"),
          Precondition.Always
        )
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
        keys <- clean.list(Uuid)
        plainEnd = S3EventLog
          .chooseChain(keys.filter(_.endsWith(".ndjson")).flatMap(S3EventLog.parseSegKey))
          .lastOption
          .fold(0L)(_.readTo)
        _ <- head.map((bytes, _) => usableHead(bytes)).traverse_ { body =>
          val isPlain = body.segmentEncoding == SegmentEncoding.Plain
          count(PlainLog).whenA(isPlain) *>
            problem("release 0.0.1 would miss segments that HEAD covers")
              .whenA(isPlain && plainEnd < body.segmentsEnd)
        }
        _ <- problem("HEAD has no format")
          .whenA(head.forall((bytes, _) => !String(bytes, "UTF-8").startsWith("{\"format\":")))
        found <- problems.get
        totals <- counts.get
      yield Report(seed, found, totals, ends)
    }
