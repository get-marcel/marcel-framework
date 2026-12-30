package marcel.server

import cats.effect.testkit.TestControl
import cats.effect.{IO, Ref}
import fs2.Stream
import munit.CatsEffectSuite
import org.http4s.{HttpApp, Response, Status}

class HomePageCheckSpec extends CatsEffectSuite:
  private def answering(response: IO[Response[IO]]): HttpApp[IO] = HttpApp(_ => response)
  private def withStatus(status: Status): HttpApp[IO] = answering(IO.pure(Response[IO](status)))
  private val broken = RuntimeException("broken page")

  test("a page, a redirect and nothing else count as an answer"):
    List(Status.Ok, Status.Found, Status.NotFound, Status.InternalServerError)
      .map(status => HomePageCheck.failureOf(withStatus(status)))
      .foldRight(IO.pure(List.empty[Option[String]]))((next, rest) =>
        next.flatMap(failure => rest.map(failure :: _))
      )
      .assertEquals(List(None, None, Some("/ answered 404"), Some("/ answered 500")))

  test("a page that raises, before or after its first byte, is a failure"):
    val whileSending = Response[IO](body = Stream.emit(1.toByte) ++ Stream.raiseError[IO](broken))
    for
      before <- HomePageCheck.failureOf(answering(IO.raiseError(broken)))
      after <- HomePageCheck.failureOf(answering(IO.pure(whileSending)))
    yield
      assertEquals(before, Some(s"/ failed with $broken"))
      assertEquals(after, before)

  test("a page that never answers is a failure"):
    TestControl
      .executeEmbed(HomePageCheck.failureOf(answering(IO.never)))
      .map(failure => assert(failure.exists(_.contains("TimeoutException")), failure))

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
