package marcel.test

import marcel.runtime.db.TableReads

import cats.effect.IO
import munit.CatsEffectSuite

import java.sql.{Connection, DriverManager}
import java.util.concurrent.atomic.AtomicInteger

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
        assertEquals(intercept[RuntimeException](reads.read(_ => throw failure)), failure)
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

  test("switched reads fail before the first swap and after a failed one"):
    val reads = TableReads.Switched()
    def attempt = IO.blocking(reads.read(_ => 0)).attempt.map(_.toOption)
    for
      before <- attempt
      _ <- reads.replaceWith(IO.pure(answering(1)))
      swapped <- attempt
      _ <- reads.replaceWith(IO.raiseError(RuntimeException("failed"))).attempt
      failed <- attempt
    yield assertEquals(List(before, swapped, failed), List(None, Some(1), None))

  test("a read that starts during a swap waits for it"):
    val reads = TableReads.Switched()
    for
      _ <- reads.replaceWith(IO.pure(answering(1)))
      started <- IO.deferred[Unit]
      finish <- IO.deferred[Unit]
      swap <- reads.replaceWith(started.complete(()) *> finish.get.as(answering(2))).start
      _ <- started.get
      read <- IO.blocking(reads.read(_ => 0)).start
      _ <- finish.complete(())
      _ <- swap.joinWithNever
      answer <- read.joinWithNever
    yield assertEquals(answer, 2)
