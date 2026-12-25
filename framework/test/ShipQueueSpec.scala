package marcel.test

import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all.*
import marcel.core.*
import marcel.runtime.*
import marcel.runtime.store.{ShipQueue, Shipper}
import munit.CatsEffectSuite

import scala.concurrent.duration.*

class ShipQueueSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 20.seconds

  private def commit(c: String): Commit =
    Commit(Nil, Map.empty: RawDb, Map.empty: RawDb, EventId(s"base-$c"), EventId(c))

  test(
    "drains FIFO == seq order: onDurable (broadcast) runs in order and every done completes Right"
  ):
    for
      recorded <- Ref.of[IO, List[EventId]](Nil)
      out <- ShipQueue.start(Shipper.noop, c => recorded.update(_ :+ c.cursor), _ => IO.unit).use {
        sq =>
          for
            _ <- sq.admit
            d1 <- sq.enqueue(1, 1, commit("c1"))
            _ <- sq.admit
            d2 <- sq.enqueue(2, 2, commit("c2"))
            _ <- sq.admit
            d3 <- sq.enqueue(3, 3, commit("c3"))
            r1 <- d1.get
            r2 <- d2.get
            r3 <- d3.get
            order <- recorded.get
          yield (List(r1, r2, r3), order)
      }
    yield
      assertEquals(out._1, List(Right(()), Right(()), Right(())))
      assertEquals(
        out._2,
        List(EventId("c1"), EventId("c2"), EventId("c3")),
        "broadcast order == seq order"
      )

  test("the 200 (done) does not complete until the shipper acks the batch durable"):
    for
      gate <- Deferred[IO, Unit]
      shipped <- Ref.of[IO, Boolean](false)
      gatedShipper = new Shipper:
        def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
          gate.get *> shipped.set(true)
      out <- ShipQueue.start(gatedShipper, _ => IO.unit, _ => IO.unit).use { sq =>
        for
          _ <- sq.admit
          d <- sq.enqueue(1, 1, commit("c1"))
          early <- d.tryGet // shipper is blocked on the gate → not durable yet
          _ <- gate.complete(())
          r <- d.get
          didShip <- shipped.get
        yield (early, r, didShip)
      }
    yield
      assertEquals(out._1, None, "the 200 must NOT be ready before the shipper acks")
      assertEquals(out._2, Right(()))
      assert(out._3, "the shipper ran")

  test("admit backpressures at maxInflight and frees the slot only after the batch ships"):
    for
      gate <- Deferred[IO, Unit]
      gatedShipper = new Shipper:
        def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] = gate.get
      out <- ShipQueue.start(gatedShipper, _ => IO.unit, _ => IO.unit, maxInflight = 1).use { sq =>
        for
          _ <- sq.admit // the only slot
          d1 <- sq.enqueue(1, 1, commit("c1")) // fiber takes it, blocks on gate; slot still held
          blocked <- sq.admit.timeout(300.millis).attempt // no free slot → blocks → times out
          _ <- gate.complete(()) // ship c1 → fiber releases the slot
          _ <- d1.get
          freed <- sq.admit.timeout(2.seconds).attempt // slot now free → succeeds
        yield (blocked.isLeft, freed.isRight)
      }
    yield
      assert(out._1, "admit must block while the only in-flight slot is held")
      assert(out._2, "admit succeeds once the ship frees the slot")

  test("a ship failure fails that batch AND every queued batch (fail-stop)"):
    val boom = new RuntimeException("fence lost")
    for
      gate <- Deferred[IO, Unit]
      failingShipper = new Shipper:
        def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
          gate.get *> IO.raiseError(boom)
      out <- ShipQueue.start(failingShipper, _ => IO.unit, _ => IO.unit, maxInflight = 2).use {
        sq =>
          for
            _ <- sq.admit
            d1 <- sq.enqueue(1, 1, commit("c1"))
            _ <- sq.admit
            d2 <- sq.enqueue(2, 2, commit("c2"))
            _ <- gate.complete(())
            r1 <- d1.get
            r2 <- d2.get
          yield (r1, r2)
      }
    yield
      assert(out._1.isLeft, "the failing batch is failed")
      assert(out._2.isLeft, "a still-queued batch is also failed (fail-stop)")

  test("admission after a fail-stop rejects immediately instead of reaching enqueue"):
    val boom = new RuntimeException("fence lost")
    for
      gate <- Deferred[IO, Unit]
      failing = new Shipper:
        def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
          gate.get *> IO.raiseError(boom)
      out <- ShipQueue.start(failing, _ => IO.unit, _ => IO.unit).use { sq =>
        for
          _ <- sq.admit
          d1 <- sq.enqueue(1, 1, commit("c1"))
          _ <- gate.complete(()) // c1 ships -> fails -> dead flag set, fiber dies
          _ <- d1.get // wait for the fail-stop to land
          admitted <- sq.admit.attempt.timeout(2.seconds)
        yield admitted
      }
    yield assert(out.isLeft, "post-fail-stop admission must fail before enqueue")

  test("a batch in-flight when the queue shuts down completes Left, not a hang (cancellation)"):
    for
      gate <- Deferred[IO, Unit] // never opened → ship stays suspended
      shipStarted <- Deferred[IO, Unit]
      stuckShipper = new Shipper:
        def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
          shipStarted.complete(()).void *> gate.get
      d <- ShipQueue.start(stuckShipper, _ => IO.unit, _ => IO.unit).use { sq =>
        sq.admit *> sq.enqueue(1, 1, commit("c1")).flatTap(_ => shipStarted.get)
      } // Resource closes with the ship fiber suspended inside `ship` → cancel → onCancel
      r <- d.get
    yield assert(r.isLeft, "an in-flight batch at shutdown is failed (cancellation), not hung")

  test("the dead path releases its slot and repeated post-fail-stop admits reject without hanging"):
    val boom = new RuntimeException("fence lost")
    for
      gate <- Deferred[IO, Unit]
      failing = new Shipper:
        def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
          gate.get *> IO.raiseError(boom)
      admitted <- ShipQueue.start(failing, _ => IO.unit, _ => IO.unit, maxInflight = 1).use { sq =>
        for
          _ <- sq.admit
          d1 <- sq.enqueue(1, 1, commit("c1"))
          _ <- gate.complete(())
          _ <- d1.get // fail-stop; the single slot must be released by failEntry
          // ONE slot only: poison checks happen after acquire and must give the permit back before
          // rejecting, or a later admission would hang instead of returning the poison error.
          rs <- List(2L, 3L, 4L).traverse { _ =>
            sq.admit.attempt.timeout(2.seconds).map(_.isLeft)
          }
        yield rs
      }
    yield assert(
      admitted.forall(identity),
      s"every post-fail-stop admit rejected promptly (no leaked slot): $admitted"
    )

  test("live-only publication waits for the durable predecessor and skips shipping"):
    for
      started <- Deferred[IO, Unit]
      ack <- Deferred[IO, Unit]
      shipments <- Ref.of[IO, List[(Long, Long)]](Nil)
      published <- Ref.of[IO, List[String]](Nil)
      shipper = new Shipper:
        def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
          shipments.update(_ :+ (firstSeq, lastSeq)) *> started.complete(()).void *> ack.get
      result <- ShipQueue
        .start(
          shipper,
          c => published.update(_ :+ c.cursor.value),
          c => published.update(_ :+ c.cursor.value),
          maxInflight = 2
        )
        .use { queue =>
          for
            _ <- queue.admit
            durable <- queue.enqueue(1, 2, commit("durable"))
            _ <- started.get
            _ <- queue.admit
            live <- queue.enqueueLive(commit("live"))
            beforeAck <- published.get
            liveBeforeAck <- live.tryGet
            _ <- ack.complete(())
            _ <- durable.get.rethrow
            _ <- live.get.rethrow
            afterAck <- published.get
            shipped <- shipments.get
          yield (beforeAck, liveBeforeAck, afterAck, shipped)
        }
    yield assertEquals(result, (Nil, None, List("durable", "live"), List((1L, 2L))))

  test("durable fail-stop drains a queued live-only waiter without publishing it"):
    val failure = new RuntimeException("lost canonical writer")
    for
      started <- Deferred[IO, Unit]
      ack <- Deferred[IO, Unit]
      published <- Ref.of[IO, List[String]](Nil)
      shipper = new Shipper:
        def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
          started.complete(()).void *> ack.get *> IO.raiseError(failure)
      result <- ShipQueue
        .start(
          shipper,
          c => published.update(_ :+ c.cursor.value),
          c => published.update(_ :+ c.cursor.value),
          maxInflight = 2
        )
        .use { queue =>
          for
            _ <- queue.admit
            durable <- queue.enqueue(1, 2, commit("durable"))
            _ <- started.get
            _ <- queue.admit
            live <- queue.enqueueLive(commit("live"))
            _ <- ack.complete(())
            durableResult <- durable.get
            liveResult <- live.get
            rows <- published.get
            admission <- queue.admit.attempt
          yield (durableResult, liveResult, rows, admission)
        }
    yield
      assertEquals(result._1, Left(failure))
      assertEquals(result._2, Left(failure))
      assertEquals(result._3, Nil)
      assertEquals(result._4, Left(Runtime.WritePoisonedException(failure)))

  test("live-only handoff retains the sole admission bound until its predecessor acknowledges"):
    for
      started <- Deferred[IO, Unit]
      acknowledge <- Deferred[IO, Unit]
      waiting <- Deferred[IO, Unit]
      admitted <- Deferred[IO, Unit]
      published <- Ref.of[IO, List[String]](Nil)
      shipper = new Shipper:
        def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
          started.complete(()).void *> acknowledge.get
      result <- ShipQueue
        .start(
          shipper,
          c => published.update(_ :+ c.cursor.value),
          c => published.update(_ :+ c.cursor.value),
          maxInflight = 1
        )
        .use { queue =>
          for
            _ <- queue.admit
            durable <- queue.enqueue(1, 1, commit("durable"))
            _ <- started.get
            live <- (IO.uncancelable(poll => queue.admit(poll, waiting.complete(()).void)) *>
              admitted
                .complete(())
                .void *> queue.enqueueLive(commit("live")).flatMap(_.get.rethrow)).start
            _ <- waiting.get
            beforeAck <- admitted.get.timeout(300.millis).attempt.map(_.toOption)
            _ <- acknowledge.complete(())
            _ <- durable.get.rethrow
            _ <- live.joinWithNever
            order <- published.get
          yield (beforeAck, order)
        }
    yield assertEquals(result, (None, List("durable", "live")))

  test("closing the queue fails both its durable and queued live-only waiters"):
    for
      started <- Deferred[IO, Unit]
      shipper = new Shipper:
        def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
          started.complete(()).void *> IO.never
      waiters <- ShipQueue.start(shipper, _ => IO.unit, _ => IO.unit, maxInflight = 2).use {
        queue =>
          for
            _ <- queue.admit
            durable <- queue.enqueue(1, 1, commit("durable"))
            _ <- started.get
            _ <- queue.admit
            live <- queue.enqueueLive(commit("live"))
          yield (durable, live)
      }
      durable <- waiters._1.get
      live <- waiters._2.get
    yield
      assertEquals(durable, Left(ShipQueue.Cancelled))
      assertEquals(live, Left(ShipQueue.Cancelled))
