package marcel.test

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import marcel.http.AbortingPost
import marcel.http.AbortingPost.Reply
import munit.FunSuite
import org.scalajs.dom

import java.time.Instant
import scala.concurrent.{Future, Promise}
import scala.concurrent.duration.*
import scala.scalajs.js

class AbortingPostSpec extends FunSuite:

  private final case class SentRequest(url: String, body: String, signal: dom.AbortSignal)

  private final class OneRequestFetch(respond: dom.AbortSignal => js.Promise[dom.Response]):
    private val sent = Promise[SentRequest]()

    val fetch: AbortingPost.Fetch = (url, init) =>
      val signal = init.signal.get
      sent.success(SentRequest(url, init.body.asInstanceOf[String], signal))
      respond(signal)

    def request: Option[SentRequest] = sent.future.value.map(_.get)

    def isAborted: Option[Boolean] = request.map(_.signal.aborted)

  private def rejectedOnAbort[A](signal: dom.AbortSignal): js.Promise[A] =
    new js.Promise[A]((_, reject) =>
      if signal.aborted then reject(js.Error("aborted"))
      else signal.addEventListener("abort", (_: dom.Event) => reject(js.Error("aborted")))
    )

  private def answering(code: Int, body: String): js.Promise[dom.Response] =
    js.Promise.resolve[dom.Response](
      new dom.Response(
        body,
        new dom.ResponseInit:
          status = code
      )
    )

  private def send(
      fetch: OneRequestFetch,
      body: String,
      deadline: Instant,
      now: IO[Instant] = IO.pure(Instant.EPOCH)
  ): IO[Reply] =
    AbortingPost.send("__marcel/commands/save", body, deadline, now, fetch.fetch)

  private def in(delay: FiniteDuration): Instant = Instant.EPOCH.plusMillis(delay.toMillis)

  private def run[A](scenario: IO[A]): Future[A] = scenario.unsafeToFuture()

  test("a request with no response by the deadline is aborted as past the deadline"):
    val fetch = OneRequestFetch(rejectedOnAbort)
    run(send(fetch, """{"a":1}""", in(20.millis)).map { reply =>
      assertEquals(reply, Reply.DeadlinePassed)
      assertEquals(
        fetch.request.map(sent => (sent.url, sent.body, sent.signal.aborted)),
        Some(("__marcel/commands/save", """{"a":1}""", true))
      )
    })

  test("a response whose body does not arrive by the deadline is aborted as past the deadline"):
    val fetch = OneRequestFetch(signal =>
      js.Promise.resolve[dom.Response](
        js.Dynamic
          .literal(status = 200, text = () => rejectedOnAbort[String](signal))
          .asInstanceOf[dom.Response]
      )
    )
    run(send(fetch, "{}", in(20.millis)).map { reply =>
      assertEquals(reply, Reply.DeadlinePassed)
      assertEquals(fetch.isAborted, Some(true))
    })

  test("a response before the deadline is answered and nothing is aborted"):
    val fetch = OneRequestFetch(_ => answering(503, """{"error":"RELOADING"}"""))
    run((send(fetch, "{}", in(50.millis)) <* IO.sleep(100.millis)).map { reply =>
      assertEquals(reply, Reply.Answered(503, """{"error":"RELOADING"}"""))
      assertEquals(fetch.isAborted, Some(false))
    })

  test("a response completed after the deadline, before the abort fires, is past the deadline"):
    val fetch = OneRequestFetch(_ => answering(200, "{}"))
    val clock = Iterator(Instant.EPOCH, in(31.seconds))
    run(send(fetch, "{}", in(30.seconds), IO(clock.next())).map { reply =>
      assertEquals((reply, fetch.isAborted), (Reply.DeadlinePassed, Some(false)))
    })

  test("a network failure before the deadline is a network failure, not past the deadline"):
    val fetch = OneRequestFetch(_ => js.Promise.reject(js.Error("connection refused")))
    run(send(fetch, "{}", in(50.millis)).map { reply =>
      assertEquals((reply, fetch.isAborted), (Reply.NetworkFailed, Some(false)))
    })

  test("a send whose deadline already passed is past the deadline and not sent"):
    val fetch = OneRequestFetch(rejectedOnAbort)
    run(send(fetch, "{}", Instant.EPOCH).map { reply =>
      assertEquals((reply, fetch.request), (Reply.DeadlinePassed, None))
    })
