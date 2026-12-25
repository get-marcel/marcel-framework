package marcel.test

import cats.data.NonEmptyList
import cats.effect.{IO, Outcome, Ref}
import cats.effect.testkit.TestControl
import cats.effect.unsafe.implicits.global
import marcel.http.retryingOnFailures
import munit.FunSuite

import scala.concurrent.Future
import scala.concurrent.duration.{Duration, DurationInt, FiniteDuration}

class RetryingOnFailuresSpec extends FunSuite:
  private enum Answer:
    case Unavailable(attempt: Int)
    case Found(attempt: Int)
    case Rejected(attempt: Int)

  private def isFailure(answer: Answer): Boolean = answer match
    case Answer.Unavailable(_) => true
    case _ => false

  private def answerAndAttemptStarts(
      backoff: NonEmptyList[FiniteDuration],
      deadline: FiniteDuration,
      answers: Int => Answer,
      attemptTakes: FiniteDuration = 0.millis
  ): IO[(Answer, List[FiniteDuration])] =
    for
      starts <- Ref.of[IO, List[FiniteDuration]](Nil)
      origin <- IO.monotonic
      attempt = for
        now <- IO.monotonic
        attemptStarts <- starts.updateAndGet(_ :+ (now - origin))
        _ <- IO.sleep(attemptTakes)
      yield answers(attemptStarts.size)
      answer <- retryingOnFailures(attempt, backoff, deadline)(isFailure)
      started <- starts.get
    yield (answer, started)

  private def retried(
      backoff: NonEmptyList[FiniteDuration],
      deadline: FiniteDuration,
      answers: Int => Answer,
      attemptTakes: FiniteDuration = 0.millis
  ): IO[(Answer, List[FiniteDuration])] =
    TestControl.executeEmbed(answerAndAttemptStarts(backoff, deadline, answers, attemptTakes))

  private def runAsFuture(outcome: IO[Unit]): Future[Unit] = outcome.unsafeToFuture()

  private val shortBackoff = NonEmptyList.of(250.millis, 500.millis)
  private val queryBackoff = NonEmptyList.of(250.millis, 500.millis, 1.second, 2.seconds)

  test("a failure followed by a success returns the success after the first delay"):
    runAsFuture(
      retried(
        shortBackoff,
        2.seconds,
        attempt => if attempt == 1 then Answer.Unavailable(1) else Answer.Found(attempt)
      )
        .map: (answer, starts) =>
          assertEquals(answer, Answer.Found(2))
          assertEquals(starts, List(0.millis, 250.millis))
    )

  test("an answer that is not a failure returns at once"):
    runAsFuture(retried(shortBackoff, 2.seconds, Answer.Rejected(_)).map: (answer, starts) =>
      assertEquals(answer, Answer.Rejected(1))
      assertEquals(starts, List(0.millis)))

  test("retries follow the backoff, repeat its last delay, and stop at the deadline"):
    runAsFuture(retried(queryBackoff, 20.seconds, Answer.Unavailable(_)).map: (answer, starts) =>
      assertEquals(answer, Answer.Unavailable(13))
      assertEquals(
        starts,
        List(0, 250, 750, 1750, 3750, 5750, 7750, 9750, 11750, 13750, 15750, 17750, 19750)
          .map(_.millis)
      ))

  test("no attempt starts at the deadline"):
    runAsFuture(retried(shortBackoff, 750.millis, Answer.Unavailable(_)).map: (answer, starts) =>
      assertEquals(answer, Answer.Unavailable(2))
      assertEquals(starts, List(0.millis, 250.millis)))

  test("time spent in attempts counts toward the deadline"):
    runAsFuture(
      retried(queryBackoff, 20.seconds, Answer.Unavailable(_), attemptTakes = 10.seconds).map:
        (answer, starts) =>
          assertEquals(answer, Answer.Unavailable(2))
          assertEquals(starts, List(0.millis, 10250.millis))
    )

  test("a wait that resumes after the deadline starts no attempt"):
    val attempts =
      answerAndAttemptStarts(NonEmptyList.of(250.millis), 2.seconds, Answer.Unavailable(_))
    runAsFuture(
      for
        control <- TestControl.execute(attempts)
        _ <- control.tick
        _ <- control.advanceAndTick(30.seconds)
        outcome <- control.results
      yield outcome match
        case Some(Outcome.Succeeded((answer, starts))) =>
          assertEquals(answer, Answer.Unavailable(1))
          assertEquals(starts, List(0.millis))
        case other => fail(s"the retry ends with the first answer, got $other")
    )

  test("a deadline that is not positive is refused"):
    intercept[IllegalArgumentException](
      retryingOnFailures(IO.pure(Answer.Found(1)), shortBackoff, Duration.Zero)(isFailure)
    )
