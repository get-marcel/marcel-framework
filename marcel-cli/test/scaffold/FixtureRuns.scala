package marcel.cli.scaffold

import java.util.concurrent.Executors
import scala.concurrent.duration.*
import scala.concurrent.{Await, ExecutionContext, Future}
import scala.util.{Failure, Try}

object FixtureRuns:
  final case class FixtureFailure(item: Any, cause: Throwable)

  def runInParallel[A](items: List[A], parallelism: Int = 3, timeout: FiniteDuration = 10.minutes)(
      body: A => Unit
  ): Unit =
    val pool = Executors.newFixedThreadPool(parallelism)
    given ExecutionContext = ExecutionContext.fromExecutor(pool)
    try
      val outcomes = Await.result(
        Future.traverse(items)(item => Future(Try(body(item))).map(item -> _)),
        timeout
      )
      val failures = outcomes.collect { case (item, Failure(cause)) => FixtureFailure(item, cause) }
      if failures.nonEmpty then throw FixturesFailed(failures)
    finally pool.shutdown()

  final class FixturesFailed(val failures: List[FixtureFailure])
      extends RuntimeException(
        failures
          .map(failure => s"${failure.item}: ${failure.cause.getMessage}")
          .mkString(s"${failures.size} fixture(s) failed:\n", "\n", "")
      ):
    failures.headOption.foreach(failure => initCause(failure.cause))
