package marcel.test

import java.time.Instant

import cats.effect.{IO, Ref}
import marcel.jobs.JobDrainGate
import munit.CatsEffectSuite

class JobDrainGateSpec extends CatsEffectSuite:

  test("temporary drain counts pre-existing lanes and rejects new admission until release"):
    for
      now <- Ref.of[IO, Instant](Instant.ofEpochMilli(100L))
      gate <- JobDrainGate.create(now.get)
      entered <- gate.tryEnter
      ticket <- gate.beginTemporary(holdUntil = Instant.ofEpochMilli(1000L)).map(_.get)
      initiallyEmpty <- ticket.empty.tryGet
      rejected <- gate.tryEnter
      _ <- gate.leave
      drained <- ticket.empty.tryGet
      _ <- gate.releaseTemporary(ticket)
      resumed <- gate.tryEnter
      _ <- gate.leave
    yield
      assert(entered)
      assertEquals(initiallyEmpty, None)
      assert(!rejected)
      assertEquals(drained, Some(()))
      assert(resumed)

  test("a hold that admits writes waits for the jobs alone"):
    for
      gate <- JobDrainGate.create(IO.pure(Instant.ofEpochMilli(100L)))
      _ <- gate.tryEnter
      _ <- gate.tryEnterWrite
      ticket <- gate
        .beginTemporary(holdUntil = Instant.ofEpochMilli(1000L), admitsWrites = true)
        .map(_.get)
      job <- gate.tryEnter
      write <- gate.tryEnterWrite
      areClaimsAllowed <- gate.claimsAllowed(Instant.ofEpochMilli(100L))
      whileJobRuns <- ticket.empty.tryGet
      _ <- gate.leave
      drained <- ticket.empty.tryGet
      closed <- gate.closePermanently
      whileWritesRun <- closed.tryGet
      _ <- gate.leaveWrite *> gate.leaveWrite
      afterWrites <- closed.tryGet
    yield
      assertEquals((job, write), (false, JobDrainGate.Admission.Accepted))
      assert(!areClaimsAllowed)
      assertEquals((whileJobRuns, drained), (None, Some(())))
      assertEquals((whileWritesRun, afterWrites), (None, Some(())))

  test("an expired hold reopens and signals a coordinator sleeping on ready work"):
    for
      now <- Ref.of[IO, Instant](Instant.ofEpochMilli(100L))
      wakes <- Ref.of[IO, Int](0)
      gate <- JobDrainGate.create(now.get)
      _ <- gate.registerWake(wakes.update(_ + 1)).use { _ =>
        for
          _ <- gate.beginTemporary(holdUntil = Instant.ofEpochMilli(200L)).map(_.get)
          before <- gate.tryEnter
          _ <- now.set(Instant.ofEpochMilli(200L))
          deadline <- gate.nextAdmissionAt
          wakeCount <- wakes.get
          after <- gate.tryEnter
          _ <- gate.leave
        yield
          assert(!before)
          assertEquals(deadline, None)
          assertEquals(wakeCount, 1)
          assert(after)
      }
    yield ()

  test("a repeated drain cannot extend a live hold but can start after expiry"):
    for
      now <- Ref.of[IO, Instant](Instant.ofEpochMilli(100L))
      gate <- JobDrainGate.create(now.get)
      first <- gate.beginTemporary(holdUntil = Instant.ofEpochMilli(200L))
      repeated <- gate.beginTemporary(holdUntil = Instant.ofEpochMilli(1000L))
      _ <- now.set(Instant.ofEpochMilli(200L))
      afterExpiry <- gate.beginTemporary(holdUntil = Instant.ofEpochMilli(300L))
    yield
      assert(first.isDefined)
      assertEquals(repeated, None)
      assert(afterExpiry.isDefined)
      assertEquals(afterExpiry.map(_.holdUntil), Some(Instant.ofEpochMilli(300L)))

  test("stale temporary cleanup cannot reopen permanent reload quiesce"):
    for
      now <- Ref.of[IO, Instant](Instant.ofEpochMilli(100L))
      gate <- JobDrainGate.create(now.get)
      ticket <- gate.beginTemporary(holdUntil = Instant.ofEpochMilli(1000L)).map(_.get)
      _ <- gate.closePermanently
      _ <- gate.releaseTemporary(ticket)
      entered <- gate.tryEnter
      secondDrain <- gate.beginTemporary(holdUntil = Instant.ofEpochMilli(2000L))
    yield
      assert(!entered)
      assertEquals(secondDrain, None)

  test("permanent reload closure waits for previously admitted work"):
    for
      gate <- JobDrainGate.create()
      entered <- gate.tryEnter
      empty <- gate.closePermanently
      before <- empty.tryGet
      rejected <- gate.tryEnter
      _ <- gate.leave
      after <- empty.tryGet
    yield
      assert(entered)
      assertEquals(before, None)
      assert(!rejected)
      assertEquals(after, Some(()))

  test("failed reload recovery explicitly reopens a drained permanent gate"):
    for
      gate <- JobDrainGate.create()
      empty <- gate.closePermanently
      _ <- empty.get
      before <- gate.tryEnter
      _ <- gate.reopenPermanentAfterReloadFailure
      after <- gate.tryEnter
      _ <- gate.leave
    yield
      assert(!before)
      assert(after)

  test("wake reset clears temporary snapshot state but never permanent quiesce"):
    for
      gate <- JobDrainGate.create()
      _ <- gate.beginTemporary(Instant.ofEpochMilli(System.currentTimeMillis() + 10000L))
      reset <- gate.resetTemporaryAfterWake
      entered <- gate.tryEnter
      _ <- gate.leave
      _ <- gate.closePermanently
      permanentReset <- gate.resetTemporaryAfterWake
      rejected <- gate.tryEnter
    yield
      assert(reset)
      assert(entered)
      assert(!permanentReset)
      assert(!rejected)
