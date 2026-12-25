package marcel.test

import cats.effect.{Deferred, IO, Resource}
import cats.effect.std.{Dispatcher, Queue}
import marcel.auth.AuthMiddleware

import java.net.http.{HttpClient, WebSocket}
import java.util.concurrent.{CompletableFuture, CompletionStage}
import scala.concurrent.duration.*

/** A WebSocket client for sync route specs: each `next` is one whole text message. */
trait SyncTestSocket:
  def send(text: String): IO[Unit]
  def next: IO[String]

object SyncTestSocket:

  /** Opens `uri` with the session cookie `token`; closing the resource closes the socket. */
  def open(uri: java.net.URI, token: String): Resource[IO, SyncTestSocket] =
    for
      dispatcher <- Dispatcher.sequential[IO]
      received <- Resource.eval(Queue.unbounded[IO, String])
      error <- Resource.eval(Deferred[IO, Throwable])
      listener = new WebSocket.Listener:
        private val chunks = new StringBuilder
        override def onOpen(socket: WebSocket): Unit = socket.request(1)
        override def onText(
            socket: WebSocket,
            data: CharSequence,
            last: Boolean
        ): CompletionStage[?] =
          chunks.append(data)
          if last then
            val message = chunks.result()
            chunks.clear()
            dispatcher.unsafeRunAndForget(received.offer(message))
          socket.request(1)
          CompletableFuture.completedFuture(())
        override def onError(socket: WebSocket, failure: Throwable): Unit =
          dispatcher.unsafeRunAndForget(error.complete(failure).void)
      connection <- Resource.make(
        IO.fromCompletableFuture(
          IO(
            HttpClient
              .newHttpClient()
              .newWebSocketBuilder()
              .header("Cookie", s"${AuthMiddleware.SessionCookieName}=$token")
              .buildAsync(uri, listener)
          )
        )
      )(socket =>
        IO.fromCompletableFuture(IO(socket.sendClose(WebSocket.NORMAL_CLOSURE, "done")))
          .void
          .handleError(_ => ())
      )
    yield new SyncTestSocket:
      def send(text: String): IO[Unit] =
        IO.fromCompletableFuture(IO(connection.sendText(text, true))).void
      def next: IO[String] = IO
        .race(received.take, error.get)
        .flatMap {
          case Left(text) => IO.pure(text)
          case Right(failure) => IO.raiseError(failure)
        }
        .timeout(5.seconds)
