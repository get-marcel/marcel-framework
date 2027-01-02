package marcel.test

import cats.effect.{IO, Resource}
import com.comcast.ip4s.{host, port}
import marcel.server.{HttpSecurityEnv, MarcelServer, NettyServer}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.dsl.io.*

import java.io.{BufferedInputStream, InputStream}
import java.net.Socket
import java.nio.charset.StandardCharsets.US_ASCII
import java.util.concurrent.CountDownLatch
import scala.concurrent.duration.*

class ConnectionReuseSpec extends CatsEffectSuite:

  private final case class Answer(status: Int, connection: List[String])

  private val body = "x".repeat(50_000)
  // More than the server holds at once.
  private val largeBody = "x".repeat(100_000)

  private def sized(method: String, path: String, body: String): String =
    s"$method $path HTTP/1.1\r\nHost: localhost\r\nContent-Length: ${body.length}\r\n\r\n$body"

  private def chunked(path: String): String =
    s"POST $path HTTP/1.1\r\nHost: localhost\r\nTransfer-Encoding: chunked\r\n\r\n" +
      s"${body.length.toHexString}\r\n$body\r\n0\r\n\r\n"

  private val next = sized("POST", "/read", "{}")

  private def exchangeHonoringClose(first: String): IO[(Answer, Answer)] =
    // Refusing only a sent body keeps the client's write from being reset.
    val sent = CountDownLatch(1)
    val routes = HttpRoutes.of[IO] {
      case POST -> Root / "refused" => IO.interruptible(sent.await()) *> Forbidden("refused")
      case request @ POST -> Root / "read" => request.as[String].flatMap(_ => Ok("read"))
      case GET -> Root => Ok("page")
    }
    NettyServer
      .serve(host"127.0.0.1", port"0", NettyServer.Limits(shutdownTimeout = Duration.Zero))(_ =>
        MarcelServer.secureApp(routes, HttpSecurityEnv.parse(Map.empty))
      )
      .use { server =>
        val connect = connection(server.address.getPort)
        connect.use { socket =>
          for
            answer <- send(socket, first, sent)
            nextAnswer <-
              if answer.connection.contains("close") then connect.use(send(_, next, sent))
              else send(socket, next, sent)
          yield (answer, nextAnswer)
        }
      }

  private def connection(port: Int): Resource[IO, Socket] =
    Resource
      .fromAutoCloseable(IO.blocking(Socket("127.0.0.1", port)))
      .evalTap(socket => IO(socket.setSoTimeout(5000)))

  private def send(socket: Socket, request: String, sent: CountDownLatch): IO[Answer] =
    IO.blocking {
      socket.getOutputStream.write(request.getBytes(US_ASCII))
      sent.countDown()
      readAnswer(BufferedInputStream(socket.getInputStream))
    }

  private def readAnswer(input: InputStream): Answer =
    val head = Iterator
      .continually(readLine(input))
      .takeWhile(_.nonEmpty)
      .toList
    def values(name: String): List[String] =
      head.tail.map(_.split(": ", 2)).collect { case Array(`name`, value) => value }
    input.readNBytes(values("Content-Length").head.toInt)
    Answer(head.head.split(" ")(1).toInt, values("Connection"))

  private def readLine(input: InputStream): String =
    Iterator
      .continually(input.read())
      .tapEach(byte => assert(byte != -1, "the server closed the connection before it answered"))
      .takeWhile(_ != '\n')
      .map(_.toChar)
      .mkString
      .stripSuffix("\r")

  private val reused = List("keep-alive")

  List(
    "a refused large body closes the connection and says so" ->
      sized("POST", "/refused", largeBody) -> Answer(403, List("close")),
    "a refused body that arrived whole keeps the connection" ->
      sized("POST", "/refused", body) -> Answer(403, reused),
    "a refused chunked body closes the connection and says so" ->
      chunked("/refused") -> Answer(403, List("close")),
    "a large body that was read keeps the connection" ->
      sized("POST", "/read", largeBody) -> Answer(200, reused),
    "a body that was read keeps the connection" ->
      sized("POST", "/read", body) -> Answer(200, reused),
    "a chunked body that was read keeps the connection" ->
      chunked("/read") -> Answer(200, reused),
    "a refused request without a body keeps the connection" ->
      sized("POST", "/refused", "") -> Answer(403, reused),
    "a GET keeps the connection" ->
      "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n" -> Answer(200, reused)
  ).foreach { case ((description, request), expected) =>
    test(description):
      exchangeHonoringClose(request).assertEquals((expected, Answer(200, reused)))
  }
