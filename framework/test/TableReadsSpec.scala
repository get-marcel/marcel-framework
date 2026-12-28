package marcel.test

import marcel.runtime.db.{TableReads, UnreadableTable}

import cats.effect.IO
import munit.CatsEffectSuite

import java.sql.{Connection, DriverManager}
import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.*

class TableReadsSpec extends CatsEffectSuite:
  private def numberIn(connection: Connection): Int =
    val statement = connection.createStatement()
    try statement.executeQuery("SELECT 7").getInt(1)
    finally statement.close()

  private def inMemory(): Connection = DriverManager.getConnection("jdbc:sqlite::memory:")

  private def answering(number: Int): TableReads = new TableReads:
    def read[A](select: Connection => A): A = number.asInstanceOf[A]

  test("a pool reuses its connections, also after a read that fails"):
    val opened = AtomicInteger()
    val open = () =>
      opened.incrementAndGet()
      inMemory()
    TableReads.pooled(open).use { reads =>
      IO.blocking {
        val failure = RuntimeException("failed")
        assertEquals(intercept[UnreadableTable](reads.read(_ => throw failure)).getCause, failure)
        assertEquals(List.fill(10)(reads.read(numberIn)), List.fill(10)(7))
        assertEquals(opened.get, 1)
      }
    }

  test("a pool opens at most four connections"):
    val opened = AtomicInteger()
    val open = () =>
      opened.incrementAndGet()
      inMemory()
    TableReads.pooled(open).use { reads =>
      IO.blocking(reads.read { connection =>
        Thread.sleep(5)
        numberIn(connection)
      }).parReplicateA(20)
        .map(answers => assert(answers.forall(_ == 7) && opened.get <= 4, clue(opened.get)))
    }

  test("a closed pool says that its runtime is closed"):
    TableReads.pooled(() => inMemory()).use(IO.pure).map { reads =>
      val error = intercept[IllegalStateException](reads.read(numberIn))
      assertEquals(error.getMessage, "the runtime of these rows is closed")
    }

  test("switched reads go through what each change left open, also when it failed"):
    val reads = TableReads.SwitchableReads()
    val change = IO.raiseError[Unit](RuntimeException("failed"))
    val nothing = IO.raiseError[TableReads](RuntimeException("no file"))
    def attempt = IO.blocking(reads.read(_ => 0)).attempt.map(_.left.map(_.getCause.getMessage))
    for
      before <- attempt
      _ <- reads.during(IO.unit)(IO.pure(answering(1)))
      changed <- attempt
      failure <- reads.during(change)(IO.pure(answering(2))).attempt
      failed <- attempt
      _ <- reads.during(change)(nothing).attempt
      closed <- attempt
    yield
      assertEquals(failure.left.map(_.getMessage), Left("failed"))
      assertEquals(
        List(before, changed, failed, closed),
        List(Left("the event store is not open"), Right(1), Right(2), Left("no file"))
      )

  test("a read that starts during a change waits for it"):
    val reads = TableReads.SwitchableReads()
    for
      _ <- reads.during(IO.unit)(IO.pure(answering(1)))
      started <- IO.deferred[Unit]
      finish <- IO.deferred[Unit]
      swap <- reads
        .during(started.complete(()) *> finish.get)(IO.pure(answering(2)))
        .start
      _ <- started.get
      read <- IO.blocking(reads.read(_ => 0)).start
      _ <- finish.complete(())
      _ <- swap.joinWithNever
      answer <- read.joinWithNever
    yield assertEquals(answer, 2)

  test("queries on every compute thread leave threads for other work"):
    val reads = TableReads.SwitchableReads()
    val finish = CountDownLatch(1)
    val waiting = new TableReads:
      def read[A](select: Connection => A): A =
        finish.await()
        1.asInstanceOf[A]
    for
      _ <- reads.during(IO.unit)(IO.pure(waiting))
      queries <- IO(reads.read(_ => 0)).parReplicateA(64).start
      _ <- IO.sleep(200.millis) *> IO(finish.countDown())
      answers <- queries.joinWithNever.timeout(20.seconds)
    yield assertEquals(answers.distinct, List(1))
