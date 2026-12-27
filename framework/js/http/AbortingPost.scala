package marcel.http

import cats.effect.IO
import org.scalajs.dom

import java.time.Instant
import scala.concurrent.duration.*
import scala.scalajs.js

private[marcel] object AbortingPost:

  type Fetch = (String, dom.RequestInit) => js.Promise[dom.Response]

  enum Reply:
    case Answered(status: Int, body: String)

    /** The network failed before a complete HTTP response arrived. */
    case NetworkFailed

    /** No complete HTTP response was obtained before the deadline. */
    case DeadlinePassed

  /** POSTs `json` to `url` and stops waiting at `deadline`: a response whose headers and body are
    * not both in by then is [[Reply.DeadlinePassed]].
    */
  def send(
      url: String,
      json: String,
      deadline: Instant,
      now: IO[Instant],
      fetch: Fetch = dom.fetch(_, _)
  ): IO[Reply] =
    now.flatMap { current =>
      val remaining = deadline.toEpochMilli - current.toEpochMilli
      if remaining <= 0 then IO.pure(Reply.DeadlinePassed)
      else
        IO(new dom.AbortController()).flatMap { controller =>
          IO(js.timers.setTimeout(remaining.millis)(controller.abort()))
            .bracket(_ =>
              IO.fromFuture(IO(fetch(url, request(json, controller.signal)).toFuture))
                .flatMap(response =>
                  IO.fromFuture(IO(response.text().toFuture))
                    .map(Reply.Answered(response.status, _))
                )
            )(timer => IO(js.timers.clearTimeout(timer)))
            .attempt
            .flatMap(result =>
              now.map(completedAt =>
                if controller.signal.aborted || !completedAt.isBefore(deadline) then
                  Reply.DeadlinePassed
                else result.getOrElse(Reply.NetworkFailed)
              )
            )
        }
    }

  private def request(json: String, signal: dom.AbortSignal): dom.RequestInit =
    val headers = new dom.Headers()
    headers.append("Content-Type", "application/json")
    val init = new dom.RequestInit {}
    init.method = dom.HttpMethod.POST
    init.headers = headers
    init.body = json
    init.signal = signal
    init
