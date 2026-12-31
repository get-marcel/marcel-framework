package marcel.test

import cats.effect.{IO, Ref}
import cats.syntax.all.*
import marcel.core.*
import marcel.runtime.store.*
import munit.CatsEffectSuite
import java.time.Instant

class StaleHeadReadSpec extends CatsEffectSuite:
  private val Uuid = "app"
  private def event(id: String): Event = Event.CommandInvoked(
    EventEnvelope(EventId(id), Instant.EPOCH, TxnId(id)),
    CommandName("X"),
    Map.empty,
    None,
    ClientReqId("r")
  )

  test("a reader paused between HEAD and LIST"):
    InMemoryS3Ops.fresh.flatMap { (log, ops) =>
      def ok[A](io: IO[Either[S3Failure, A]]) = io.flatMap(S3Failure.orRaise("x"))
      def commit(h: Head, id: String) =
        ok(log.seedSegment(Uuid, h.epoch, h.lastSeq + 1, h.lastSeq + 1, List(event(id)))) *>
          ok(log.advanceHead(Uuid, h, h.lastSeq + 1))
      for
        h1 <- ok(log.claimHead(Uuid, 1, 0))
        _ <- commit(h1, "e1")
        // epoch 1 stores seq 2 and never commits it
        _ <- ok(log.seedSegment(Uuid, 1, 2, 2, List(event("NEVER-COMMITTED"))))
        h3 <- ok(log.claimHead(Uuid, 2, 0))
        h4 <- commit(h3, "e2")
        done <- Ref.of[IO, Boolean](false)
        // while the reader sleeps, the writer commits 6 more and merges
        meanwhile = done
          .getAndSet(true)
          .ifM(
            IO.unit,
            (3 to 9).toList
              .foldM(h4)((h, i) => commit(h, s"e$i"))
              .flatMap(_ =>
                S3EventLog.over(ops).compact(Uuid, IO.pure(2L), minSegments = 2).compile.drain
              )
          )
        paused = new S3Ops:
          def put(k: String, b: Array[Byte], p: Precondition) = ops.put(k, b, p)
          def get(k: String) = ops.get(k) <* IO.whenA(k.endsWith("/HEAD"))(meanwhile)
          def list(p: String) = ops.list(p)
          def deleteAll(ks: List[String]) = ops.deleteAll(ks)
          def until(d: RetryDeadline) = this
        // skip seq 1, as a standby that already has it
        read <- S3EventLog.over(paused).canonicalEvents(Uuid, 1).compile.toList
        keys <- ops.list(Uuid)
        _ <- IO.println(s"KEYS $keys\nREAD ${read.map(_.envelope.id)}")
      yield assert(!read.exists(_.envelope.id == EventId("NEVER-COMMITTED")))
    }
