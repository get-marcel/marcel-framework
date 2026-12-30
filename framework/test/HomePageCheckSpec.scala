package marcel.server

import cats.effect.testkit.TestControl
import cats.effect.{IO, Ref}
import cats.syntax.all.*
import fs2.Stream
import marcel.server.HomePageCheck.Failure
import munit.CatsEffectSuite
import org.http4s.{HttpApp, Response, Status}

class HomePageCheckSpec extends CatsEffectSuite:
  private def answering(response: IO[Response[IO]]): HttpApp[IO] = HttpApp(_ => response)
  private def withStatus(status: Status): HttpApp[IO] = answering(IO.pure(Response[IO](status)))
  private val broken = RuntimeException("broken page")

  test("a page, a redirect and nothing else count as an answer"):
    List(Status.Ok, Status.Found, Status.NotFound, Status.InternalServerError)
      .traverse(status => HomePageCheck.failureOf(withStatus(status)))
      .assertEquals(
        List(
          None,
          None,
          Some(Failure.Answered(Status.NotFound)),
          Some(Failure.Answered(Status.InternalServerError))
        )
      )

  test("a page that raises, before or after its first byte, is a failure"):
    val whileSending = Response[IO](body = Stream.emit(1.toByte) ++ Stream.raiseError[IO](broken))
    for
      before <- HomePageCheck.failureOf(answering(IO.raiseError(broken)))
      after <- HomePageCheck.failureOf(answering(IO.pure(whileSending)))
    yield
      assertEquals(before, Some(Failure.Raised(broken)))
      assertEquals(after, before)

  test("a page that never answers is a failure, even in app code that nothing can stop"):
    TestControl
      .executeEmbed(
        List(IO.never, IO.never.uncancelable)
          .traverse(hanging => HomePageCheck.failureOf(answering(hanging)))
      )
      .assertEquals(List.fill(2)(Some(Failure.TookTooLong)))

  test("a refusal says why, and keeps the exception of the page as its cause"):
    TestControl
      .executeEmbed(
        List(answering(IO.raiseError(broken)), answering(IO.never))
          .traverse(app => HomePageCheck(None, IO.pure(true)).requireServing(app).attempt)
      )
      .map(_.map(_.left.toOption.map(refusal => (refusal.getMessage, Option(refusal.getCause)))))
      .assertEquals(
        List(
          Some((s"/ failed with $broken, so the previous machine keeps the app", Some(broken))),
          Some(("/ took over 10 seconds, so the previous machine keeps the app", None))
        )
      )

  test("the previous machine is looked for only when the page fails"):
    for
      looks <- Ref.of[IO, Int](0)
      check = HomePageCheck(None, looks.update(_ + 1).as(true))
      _ <- check.requireServing(withStatus(Status.Ok))
      looksWhenServing <- looks.get
      refusal <- check.requireServing(withStatus(Status.InternalServerError)).attempt
      _ <- HomePageCheck(None, IO.pure(false)).requireServing(withStatus(Status.NotFound))
    yield
      assertEquals(looksWhenServing, 0)
      assertEquals(
        refusal.left.toOption.map(_.getMessage),
        Some("/ answered 500, so the previous machine keeps the app")
      )
