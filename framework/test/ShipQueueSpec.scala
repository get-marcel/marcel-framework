package marcel.test

import cats.data.NonEmptyList
import cats.effect.{Deferred, IO, Ref as CatsRef, Resource}
import cats.syntax.all.*
import marcel.core.*
import marcel.runtime.*
import marcel.runtime.store.{LoggedEvents, S3EventLog, ShipQueue, Shipper}
import munit.CatsEffectSuite

import java.time.Instant
import scala.concurrent.duration.*

class ShipQueueSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 20.seconds

  private def commit(c: String): Commit =
    Commit(Nil, Map.empty: RawDb, Map.empty: RawDb, EventId(s"base-$c"), EventId(c))

  private def event(id: String): Event =
    Event.EntityDeleted(
      EventEnvelope(EventId(id), Instant.EPOCH, TxnId(id)),
      EntityName("note"),
      Ref(id),
      Version(1)
    )

  private def logged(firstSeq: Long, first: String, others: String*): LoggedEvents =
    LoggedEvents(firstSeq, NonEmptyList(first, others.toList).map(event))

  test(
    "drains FIFO == seq order: onDurable (broadcast) runs in order and every done completes Right"
  ):
    for
      recorded <- CatsRef.of[IO, List[EventId]](Nil)
      out <- ShipQueue.start(Shipper.noop, c => recorded.update(_ :+ c.cursor), _ => IO.unit).use {
        sq =>
          for
            _ <- sq.admit
            d1 <- sq.enqueue(logged(1, "c1"), commit("c1"))
            _ <- sq.admit
            d2 <- sq.enqueue(logged(2, "c2"), commit("c2"))
            _ <- sq.admit
            d3 <- sq.enqueue(logged(3, "c3"), commit("c3"))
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
      shipped <- CatsRef.of[IO, Boolean](false)
      gatedShipper = new Shipper:
        def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
          gate.get *> shipped.set(true)
      out <- ShipQueue.start(gatedShipper, _ => IO.unit, _ => IO.unit).use { sq =>
        for
          _ <- sq.admit
          d <- sq.enqueue(logged(1, "c1"), commit("c1"))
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
          d1 <- sq.enqueue(logged(1, "c1"), commit("c1"))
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
            d1 <- sq.enqueue(logged(1, "c1"), commit("c1"))
            _ <- sq.admit
            d2 <- sq.enqueue(logged(2, "c2"), commit("c2"))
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
          d1 <- sq.enqueue(logged(1, "c1"), commit("c1"))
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
        sq.admit *> sq.enqueue(logged(1, "c1"), commit("c1")).flatTap(_ => shipStarted.get)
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
          d1 <- sq.enqueue(logged(1, "c1"), commit("c1"))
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
      shipments <- CatsRef.of[IO, List[(Long, Long)]](Nil)
      published <- CatsRef.of[IO, List[String]](Nil)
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
            durable <- queue.enqueue(logged(1, "durable", "also-durable"), commit("durable"))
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
      published <- CatsRef.of[IO, List[String]](Nil)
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
            durable <- queue.enqueue(logged(1, "durable", "also-durable"), commit("durable"))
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
      published <- CatsRef.of[IO, List[String]](Nil)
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
            durable <- queue.enqueue(logged(1, "durable"), commit("durable"))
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
            durable <- queue.enqueue(logged(1, "durable"), commit("durable"))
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

  private final case class Shipment(firstSeq: Long, lastSeq: Long, events: List[Event])

  private final case class HeldFirst(
      queue: ShipQueue[Unit],
      open: IO[Unit],
      shipments: IO[List[Shipment]],
      published: IO[List[String]]
  ):
    def log(name: String, seq: Long): IO[Deferred[IO, Either[Throwable, Unit]]] =
      queue.admit *> queue.enqueue(logged(seq, name), commit(name))

    def live(name: String): IO[Deferred[IO, Either[Throwable, Unit]]] =
      queue.admit *> queue.enqueueLive(commit(name))

  // The first ship stays open until `open`; every later one runs `later`.
  private def heldFirst(
      later: IO[Unit] = IO.unit,
      beforePublish: Commit => IO[Unit] = _ => IO.unit
  ): Resource[IO, HeldFirst] =
    for
      opened <- Resource.eval(Deferred[IO, Unit])
      shipments <- Resource.eval(CatsRef.of[IO, List[Shipment]](Nil))
      published <- Resource.eval(CatsRef.of[IO, List[String]](Nil))
      shipper = new Shipper:
        def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
          shipments.updateAndGet(_ :+ Shipment(firstSeq, lastSeq, events)).flatMap { all =>
            if all.sizeIs == 1 then opened.get else later
          }
      publish = (commit: Commit) =>
        beforePublish(commit) *> published.update(_ :+ commit.cursor.value)
      queue <- ShipQueue.start(
        shipper,
        publish,
        publish,
        maxInflight = 8,
        segmentBytes = S3EventLog.segmentBytes
      )
    yield HeldFirst(queue, opened.complete(()).void, shipments.get, published.get)

  test("commits that arrive during a ship leave together in the next one, in order"):
    heldFirst().use { held =>
      for
        first <- held.log("first", 1)
        _ <- held.shipments.iterateUntil(_.nonEmpty)
        second <- held.log("second", 2)
        live <- held.live("live")
        third <- held.log("third", 3)
        whileOpen <- held.shipments
        _ <- held.open
        results <- List(first, second, live, third).traverse(_.get)
        shipments <- held.shipments
        published <- held.published
      yield
        assertEquals(whileOpen, List(Shipment(1, 1, List(event("first")))))
        assertEquals(
          shipments.drop(1),
          List(Shipment(2, 3, List(event("second"), event("third"))))
        )
        assertEquals(published, List("first", "second", "live", "third"))
        assertEquals(results, List.fill(4)(Right(())))
    }

  test("a refused group fails every commit in it and publishes none"):
    val refused = new RuntimeException("S3 refused the group")
    heldFirst(later = IO.raiseError(refused)).use { held =>
      for
        first <- held.log("first", 1)
        _ <- held.shipments.iterateUntil(_.nonEmpty)
        second <- held.log("second", 2)
        live <- held.live("live")
        third <- held.log("third", 3)
        _ <- held.open
        results <- List(first, second, live, third).traverse(_.get)
        published <- held.published
      yield
        assertEquals(results, Right(()) :: List.fill(3)(Left(refused)))
        assertEquals(published, List("first"))
    }

  test("a failed publication keeps the commits before it in the group and fails the rest"):
    val broken = new RuntimeException("table write failed")
    heldFirst(beforePublish = commit => IO.raiseWhen(commit.cursor.value == "third")(broken)).use {
      held =>
        for
          first <- held.log("first", 1)
          _ <- held.shipments.iterateUntil(_.nonEmpty)
          waiting <- List("second" -> 2L, "third" -> 3L, "fourth" -> 4L).traverse(held.log)
          _ <- held.open
          results <- (first :: waiting).traverse(_.get)
          published <- held.published
        yield
          assertEquals(results, List(Right(()), Right(()), Left(broken), Left(broken)))
          assertEquals(published, List("first", "second"))
    }

  test("a live-only commit does not wait for the ship of a commit behind it"):
    Deferred[IO, Unit].flatMap { acknowledge =>
      heldFirst(later = acknowledge.get).use { held =>
        for
          _ <- held.log("first", 1)
          _ <- held.shipments.iterateUntil(_.nonEmpty)
          live <- held.live("live")
          second <- held.log("second", 2)
          _ <- held.open
          liveResult <- live.get
          secondWhileOpen <- second.tryGet
          _ <- acknowledge.complete(())
          secondResult <- second.get
        yield assertEquals(
          (liveResult, secondWhileOpen, secondResult),
          (Right(()), None, Right(()))
        )
      }
    }

  test("closing the queue fails every commit of the group it was shipping"):
    for
      waiters <- heldFirst(later = IO.never).use { held =>
        for
          _ <- held.log("first", 1)
          _ <- held.shipments.iterateUntil(_.nonEmpty)
          second <- held.log("second", 2)
          third <- held.log("third", 3)
          _ <- held.open
          _ <- held.shipments.iterateUntil(_.sizeIs == 2)
        yield List(second, third)
      }
      results <- waiters.traverse(_.get)
    yield assertEquals(results, List.fill(2)(Left(ShipQueue.Cancelled)))

  test("two callers that wait for an idle queue both get it"):
    ShipQueue.start(Shipper.noop, _ => IO.unit, _ => IO.unit, maxInflight = 2).use { queue =>
      for
        _ <- queue.admit.replicateA_(2)
        waiting <- IO.both(queue.idle.use_, queue.idle.use_).start
        _ <- IO.sleep(100.millis)
        _ <- queue.release.replicateA_(2)
        _ <- waiting.joinWithNever.timeout(2.seconds)
      yield ()
    }

  test("a settled read waits for every commit on its way, not only for a free slot"):
    heldFirst().use { held =>
      for
        first <- held.log("first", 1)
        second <- held.log("second", 2)
        reading <- held.queue.settled(held.published).start
        early <- reading.joinWithNever.timeout(200.millis).attempt
        _ <- held.open
        read <- reading.joinWithNever
        _ <- List(first, second).traverse_(_.get)
      yield
        assert(early.isLeft)
        assertEquals(read, List("first", "second"))
    }

  test("a wait for enqueued commits ends with the newest of them, and not with later ones"):
    Deferred[IO, Unit].flatMap { acknowledge =>
      heldFirst(later = acknowledge.get).use { held =>
        for
          _ <- held.queue.awaitEnqueued
          _ <- held.log("first", 1)
          _ <- held.shipments.iterateUntil(_.nonEmpty)
          waiting <- held.queue.awaitEnqueued.start
          early <- waiting.joinWithNever.timeout(100.millis).attempt
          _ <- held.log("second", 2)
          _ <- held.open
          _ <- waiting.joinWithNever.timeout(2.seconds)
        yield assert(early.isLeft)
      }
    }

  test("a wait for enqueued commits raises when one of them is refused"):
    val refused = new RuntimeException("S3 refused the group")
    heldFirst(later = IO.raiseError(refused)).use { held =>
      for
        _ <- held.log("first", 1)
        _ <- held.shipments.iterateUntil(_.nonEmpty)
        _ <- held.log("second", 2)
        waiting <- held.queue.awaitEnqueued.attempt.start
        _ <- held.open
        waited <- waiting.joinWithNever
      yield assertEquals(waited, Left(refused))
    }

  test("a group larger than one segment ships in several, in order"):
    val heavy = "x" * (ShipQueue.MaxSegmentBytes / 2).toInt
    heldFirst().use { held =>
      for
        _ <- held.log("first", 1)
        _ <- held.shipments.iterateUntil(_.nonEmpty)
        waiting <- (2L to 4L).toList.traverse(seq => held.log(s"$heavy$seq", seq))
        _ <- held.open
        results <- waiting.traverse(_.get)
        shipments <- held.shipments
      yield
        assertEquals(results, List.fill(3)(Right(())))
        assertEquals(
          shipments.map(shipment => (shipment.firstSeq, shipment.lastSeq)),
          List((1L, 1L), (2L, 2L), (3L, 3L), (4L, 4L))
        )
    }

  test(
    "splitting by weight keeps the order, fills up to the limit and leaves a heavier item alone"
  ):
    def runs(limit: Long)(first: Int, rest: Int*): List[List[Int]] =
      ShipQueue
        .splitByWeight(NonEmptyList(first, rest.toList), limit)(_.toLong)
        .map(_.toList)
        .toList
    assertEquals(runs(10)(3), List(List(3)))
    assertEquals(runs(10)(4, 6, 1, 9, 2), List(List(4, 6), List(1, 9), List(2)))
    assertEquals(runs(10)(1, 25, 2, 3), List(List(1), List(25), List(2, 3)))
    assertEquals(runs(10)(25, 0, 0, 1), List(List(25, 0, 0), List(1)))
