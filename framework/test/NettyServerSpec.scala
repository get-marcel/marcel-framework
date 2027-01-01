package marcel.test

import cats.effect.{Deferred, IO, Ref, Resource}
import cats.syntax.all.*
import com.comcast.ip4s.{ipv4, port}
import fs2.Stream
import marcel.server.NettyServer
import marcel.server.NettyServer.Limits
import munit.CatsEffectSuite
import org.http4s.dsl.io.*
import org.http4s.server.Server
import org.http4s.server.websocket.WebSocketBuilder2
import org.http4s.websocket.WebSocketFrame
import org.http4s.{HttpApp, HttpRoutes, Response, Status}

import java.io.InputStream
import java.net.Socket
import java.nio.charset.StandardCharsets.ISO_8859_1
import scala.concurrent.duration.*

/** [[NettyServer]] over raw sockets, so that the bytes on the wire are what is asserted. */
class NettyServerSpec extends CatsEffectSuite:
  private val immediate = Limits(shutdownTimeout = Duration.Zero)

  private val routes: HttpApp[IO] = HttpRoutes
    .of[IO] {
      case GET -> Root => Ok("page")
      case HEAD -> Root => IO.pure(Response[IO]().withEntity("page"))
      case GET -> Root / "empty" => IO.pure(Response[IO]())
      case GET -> Root / "nothing" => IO.pure(Response[IO](Status.NoContent))
      case GET -> Root / "unchanged" => IO.pure(Response[IO](Status.NotModified))
      case GET -> Root / "parts" => Ok(Stream("one", "two").covary[IO])
      case GET -> Root / "large" / IntVar(size) => Ok(Array.fill[Byte](size)('x'))
      case GET -> Root / "failure" => IO.raiseError(RuntimeException("failed"))
      case GET -> Root / "broken" =>
        Ok(Stream("one").covary[IO] ++ Stream.raiseError[IO](RuntimeException("failed")))
      case GET -> Root / "injected" => Ok("page", "X-Value" -> "a\r\nX-Other: b")
      case GET -> Root / "closing" => Ok("page", "Connection" -> "close")
      case POST -> Root / "ignored" => Ok("ignored")
      case request @ POST -> Root / "echo" => request.as[String].flatMap(Ok(_))
      case request @ POST -> Root / "size" =>
        request.body.compile.count.flatMap(size => Ok(size.toString))
      case request @ POST -> Root / "stream" => Ok(request.body)
      case request @ GET -> Root / "address" =>
        Ok(request.remoteAddr.map(_.toString).getOrElse("unknown"))
    }
    .orNotFound

  private def serving(limits: Limits, app: HttpApp[IO] = routes): Resource[IO, Server] =
    NettyServer.serve(ipv4"127.0.0.1", port"0", limits)(_ => app)

  private final class Client(socket: Socket):
    private val input: InputStream = socket.getInputStream

    def send(text: String): IO[Unit] = sendBytes(text.getBytes(ISO_8859_1))

    def sendBytes(bytes: Array[Byte]): IO[Unit] =
      IO.blocking { socket.getOutputStream.write(bytes); socket.getOutputStream.flush() }

    def read(size: Int): IO[Array[Byte]] = IO.blocking(input.readNBytes(size))

    /** The status line and headers of the next response. */
    def readHead: IO[String] = IO.blocking {
      val head = StringBuilder()
      while !head.endsWith("\r\n\r\n") do
        val byte = input.read()
        if byte < 0 then fail(s"the connection closed after: $head")
        head.append(byte.toChar)
      head.toString
    }

    def readToEnd: IO[String] = IO.blocking(String(input.readAllBytes(), ISO_8859_1))

    def readAnswer: IO[(String, String)] =
      readHead.flatMap { head =>
        val length = "Content-Length: (\\d+)".r.findFirstMatchIn(head).fold(0)(_.group(1).toInt)
        read(length).map(body => (head, String(body, ISO_8859_1)))
      }

    def close: IO[Unit] = IO.blocking(socket.close())

  private def connect(server: Server): Resource[IO, Client] =
    Resource
      .fromAutoCloseable(IO.blocking(Socket("127.0.0.1", server.address.getPort)))
      .evalTap(socket => IO(socket.setSoTimeout(5000)))
      .map(Client(_))

  private def talking[A](limits: Limits = immediate, app: HttpApp[IO] = routes)(
      use: Client => IO[A]
  ): IO[A] = serving(limits, app).flatMap(connect).use(use)

  private def get(path: String, headers: String = ""): String =
    s"GET $path HTTP/1.1\r\nHost: localhost\r\n$headers\r\n"

  private def post(path: String, body: String): String =
    s"POST $path HTTP/1.1\r\nHost: localhost\r\nContent-Length: ${body.length}\r\n\r\n$body"

  private def assertStatus(head: String, status: Int): Unit =
    assert(head.startsWith(s"HTTP/1.1 $status "), head)

  test("a connection serves one request after the other, also when sent together"):
    talking() { client =>
      for
        _ <- client.send(get("/") + post("/echo", "first") + post("/echo", "second"))
        answers <- client.readAnswer.replicateA(3)
        _ <- client.send(get("/"))
        later <- client.readAnswer
      yield
        assertEquals(answers.map(_._2), List("page", "first", "second"))
        assertEquals(later._2, "page")
        assert(later._1.contains("Connection: keep-alive\r\n"), later._1)
        assert(later._1.contains("Date: "), later._1)
    }

  test("the connection closes when the client or the app asks for it"):
    List(get("/", "Connection: close\r\n"), get("/closing")).traverse_ { request =>
      talking()(client => client.send(request) *> client.readToEnd).map { answer =>
        assert(answer.contains("Connection: close\r\n"), answer)
        assert(answer.endsWith("\r\n\r\npage"), answer)
      }
    }

  test("HTTP/1.0 closes unless asked to keep the connection, and gets no chunks"):
    for
      closed <- talking()(client => client.send("GET / HTTP/1.0\r\n\r\n") *> client.readToEnd)
      kept <- talking() { client =>
        client.send("GET / HTTP/1.0\r\nConnection: keep-alive\r\n\r\n") *> client.readAnswer
      }
      parts <- talking()(client => client.send("GET /parts HTTP/1.0\r\n\r\n") *> client.readToEnd)
    yield
      assert(closed.endsWith("\r\n\r\npage"), closed)
      assert(kept._1.contains("Connection: keep-alive"), kept._1)
      assert(!parts.contains("chunked"), parts)
      assert(parts.endsWith("\r\n\r\nonetwo"), parts)

  test("a response without a body leaves the connection usable"):
    talking() { client =>
      for
        _ <- client.send("HEAD / HTTP/1.1\r\nHost: localhost\r\n\r\n")
        head <- client.readHead
        _ <- client.send(get("/nothing"))
        nothing <- client.readHead
        _ <- client.send(get("/unchanged"))
        unchanged <- client.readHead
        _ <- client.send(get("/empty"))
        empty <- client.readHead
        _ <- client.send(get("/"))
        page <- client.readAnswer
      yield
        assert(head.contains("Content-Length: 4\r\n"), head)
        assertStatus(nothing, 204)
        assertStatus(unchanged, 304)
        List(nothing, unchanged).foreach { answer =>
          assert(!answer.contains("Content-Length"), answer)
          assert(!answer.contains("Transfer-Encoding"), answer)
        }
        assert(empty.contains("Content-Length: 0\r\n"), empty)
        assertEquals(page._2, "page")
    }

  test("a body of unknown length leaves in chunks"):
    talking()(client => client.send(get("/parts", "Connection: close\r\n")) *> client.readToEnd)
      .map { answer =>
        assert(answer.contains("Transfer-Encoding: chunked\r\n"), answer)
        assert(!answer.contains("Content-Length"), answer)
        assert(answer.endsWith("3\r\none\r\n3\r\ntwo\r\n0\r\n\r\n"), answer)
      }

  test("a body larger than one write arrives whole, and the connection goes on"):
    talking() { client =>
      for
        _ <- client.send(get("/large/3000000"))
        large <- client.readAnswer
        _ <- client.send(get("/"))
        page <- client.readAnswer
      yield
        assertEquals(large._2.length, 3000000)
        assertEquals(page._2, "page")
    }

  test("the app reads a large or chunked request body as it arrives"):
    talking() { client =>
      for
        _ <- client.send(post("/size", "x" * 3000000))
        sized <- client.readAnswer
        _ <- client.send(
          "POST /echo HTTP/1.1\r\nHost: localhost\r\nTransfer-Encoding: chunked\r\n\r\n" +
            "3\r\none\r\n"
        )
        _ <- client.send("3\r\ntwo\r\n0\r\n\r\n")
        chunked <- client.readAnswer
      yield
        assertEquals(sized._2, "3000000")
        assertEquals(chunked._2, "onetwo")
    }

  test("the app answers while the client still sends"):
    talking() { client =>
      for
        _ <- client.send(
          "POST /stream HTTP/1.1\r\nHost: localhost\r\nTransfer-Encoding: chunked\r\n\r\n" +
            "3\r\none\r\n"
        )
        _ <- client.readHead
        first <- client.read(8)
        _ <- client.send("3\r\ntwo\r\n0\r\n\r\n")
        rest <- client.read(13)
      yield
        assertEquals(String(first, ISO_8859_1), "3\r\none\r\n")
        assertEquals(String(rest, ISO_8859_1), "3\r\ntwo\r\n0\r\n\r\n")
    }

  test("the connection closes after an answer to a body that was not read"):
    talking() { client =>
      client.send("POST /ignored HTTP/1.1\r\nHost: localhost\r\nContent-Length: 100000\r\n\r\n") *>
        client.readToEnd
    }.map(answer => assert(answer.endsWith("\r\n\r\nignored"), answer))

  test("a request that is not HTTP gets its status, and the connection closes"):
    val cases = List(
      "nonsense\r\n\r\n" -> 400,
      "GET /a|b{ HTTP/1.1\r\n\r\n" -> 400,
      "GET / HTTP/1.1\r\nbad header: x\r\n\r\n" -> 400,
      "POST /echo HTTP/1.1\r\nContent-Length: x\r\n\r\n" -> 400,
      get("/", s"X-Long: ${"x" * 50000}\r\n") -> 431,
      get("/" + "x" * 50000) -> 414
    )
    cases.traverse_ { (request, status) =>
      talking()(client => client.send(request) *> client.readHead).map(assertStatus(_, status))
    }

  test("a failed app answers 500, and a failed body closes the connection early"):
    talking() { client =>
      for
        _ <- client.send(get("/failure"))
        failure <- client.readAnswer
        _ <- client.send(get("/broken"))
        broken <- client.readToEnd
      yield
        assertStatus(failure._1, 500)
        assertEquals(failure._2, "")
        assert(broken.endsWith("3\r\none\r\n"), broken)
    }

  test("a header value cannot add a header"):
    talking()(client => client.send(get("/injected")) *> client.readHead).map { head =>
      assert(head.contains("X-Value: a  X-Other: b\r\n"), head)
    }

  test("the app sees the address of the client"):
    talking()(client => client.send(get("/address")) *> client.readAnswer)
      .map((_, address) => assertEquals(address, "127.0.0.1"))

  test("a client that does not finish a head is disconnected"):
    val limits = immediate.copy(headTimeout = 200.millis)
    for
      silent <- talking(limits)(_.readToEnd)
      partial <- talking(limits)(client => client.send("GET / HTTP/1.1\r\nHo") *> client.readToEnd)
      later <- talking(limits) { client =>
        for
          _ <- client.send(get("/"))
          _ <- client.readAnswer
          // A connection may wait for longer than that between requests.
          _ <- IO.sleep(400.millis)
          _ <- client.send(get("/"))
          _ <- client.readAnswer
          _ <- client.send("GET / HT")
          end <- client.readToEnd
        yield end
      }
    yield assertEquals(List(silent, partial, later), List("", "", ""))

  test("a connection closes when idle, but not while the app works"):
    val slow = HttpApp[IO](_ => IO.sleep(600.millis) *> Ok("slow"))
    val limits = immediate.copy(idleTimeout = 200.millis)
    talking(limits, slow) { client =>
      for
        _ <- client.send(get("/"))
        answer <- client.readAnswer
        end <- client.readToEnd
      yield
        assertEquals(answer._2, "slow")
        assertEquals(end, "")
    }

  test("a connection over the limit waits until another one closes"):
    serving(immediate.copy(maxConnections = 1)).use { server =>
      connect(server).use { first =>
        connect(server).use { second =>
          for
            _ <- first.send(get("/")) *> first.readAnswer
            _ <- second.send(get("/"))
            answer <- second.readAnswer.start
            isWaiting <- answer.join.as(false).timeoutTo(300.millis, IO.pure(true))
            _ <- first.close
            page <- answer.joinWithNever
          yield
            assert(isWaiting)
            assertEquals(page._2, "page")
        }
      }
    }

  test("the shutdown ends idle connections, and waits for the ones that work"):
    for
      started <- Deferred[IO, Unit]
      release <- Deferred[IO, Unit]
      app = HttpApp[IO] {
        case GET -> Root / "slow" => started.complete(()) *> release.get *> Ok("slow")
        case _ => Ok("page")
      }
      allocated <- serving(Limits(), app).allocated
      (server, shutDown) = allocated
      _ <- (connect(server), connect(server)).tupled.use { (idle, working) =>
        for
          _ <- idle.send(get("/")) *> idle.readAnswer
          _ <- working.send(get("/slow")) *> started.get
          stopping <- shutDown.start
          end <- idle.readToEnd
          _ <- release.complete(())
          answer <- working.readToEnd
          _ <- stopping.joinWithNever.timeout(5.seconds)
        yield
          assertEquals(end, "")
          assert(answer.contains("Connection: close\r\n"), answer)
          assert(answer.endsWith("slow"), answer)
      }
    yield ()

  test("the shutdown cancels what outlasts its timeout"):
    for
      started <- Deferred[IO, Unit]
      wasCanceled <- Ref.of[IO, Boolean](false)
      app = HttpApp[IO](_ =>
        started.complete(()) *> IO.never[Response[IO]].onCancel(wasCanceled.set(true))
      )
      _ <- serving(Limits(shutdownTimeout = 100.millis), app).use { server =>
        connect(server).use(client => client.send(get("/")) *> started.get)
      }
      result <- wasCanceled.get
    yield assert(result)

  private val upgrade = get(
    "/",
    "Connection: Upgrade\r\nUpgrade: websocket\r\nSec-WebSocket-Version: 13\r\n" +
      "Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n"
  )

  /** A frame as a client sends it, with a mask of zeros. */
  private def frame(opcode: Int, data: String, isLast: Boolean = true): Array[Byte] =
    val first = if isLast then 0x80 | opcode else opcode
    Array(first, 0x80 | data.length, 0, 0, 0, 0).map(_.toByte) ++ data.getBytes(ISO_8859_1)

  private def readFrame(client: Client): IO[(Int, List[Byte])] =
    for
      head <- client.read(2)
      data <- client.read(head(1).toInt)
    yield (head(0) & 0x0f, data.toList)

  private val closeFrame = (8, List[Byte](3, -24))

  private def webSocket[A](app: WebSocketBuilder2[IO] => IO[Response[IO]])(
      use: Client => IO[A]
  ): IO[A] =
    NettyServer
      .serve(ipv4"127.0.0.1", port"0", immediate)(builder => HttpApp[IO](_ => app(builder)))
      .flatMap(connect)
      .use { client =>
        client.send(upgrade) *> client.readHead.flatMap { head =>
          assertStatus(head, 101)
          // The example of RFC 6455, section 1.3.
          assert(head.contains("Sec-WebSocket-Accept: s3pPLMBiTxaQ9kYGzzhZRbK+xOo="), head)
          use(client)
        }
      }

  private def echo(builder: WebSocketBuilder2[IO]): IO[Response[IO]] =
    builder.build(_.filter(frame => !frame.isInstanceOf[WebSocketFrame.Ping]))

  test("a WebSocket carries messages, puts fragments together and answers pings"):
    webSocket(echo) { client =>
      for
        _ <- client.sendBytes(frame(1, "hello"))
        message <- readFrame(client)
        _ <- client.sendBytes(frame(1, "he", isLast = false) ++ frame(0, "llo"))
        whole <- readFrame(client)
        _ <- client.sendBytes(frame(9, "ping"))
        pong <- readFrame(client)
      yield
        assertEquals(message, (1, "hello".getBytes.toList))
        assertEquals(whole, message)
        assertEquals(pong, (10, "ping".getBytes.toList))
    }

  test("the server answers the client's close, and then ends the connection"):
    for
      closed <- Deferred[IO, Unit]
      answer <- webSocket(
        _.withOnClose(closed.complete(()).void).build(Stream.never[IO], _.drain)
      ) { client =>
        client.sendBytes(frame(8, "")) *> (readFrame(client), client.readToEnd).tupled
      }
      _ <- closed.get.timeout(5.seconds)
    yield assertEquals(answer, (closeFrame, ""))

  test("the server closes once the app has sent everything"):
    webSocket(_.build(Stream.emit(WebSocketFrame.Text("only")), _.drain)) { client =>
      for
        message <- readFrame(client)
        close <- readFrame(client)
        _ <- client.sendBytes(frame(8, ""))
        end <- client.readToEnd
      yield
        assertEquals(message._2, "only".getBytes.toList)
        assertEquals(close, closeFrame)
        assertEquals(end, "")
    }

  test("a WebSocket ends when its client disappears"):
    for
      closed <- Deferred[IO, Unit]
      _ <- webSocket(_.withOnClose(closed.complete(()).void).build(Stream.never[IO], _.drain))(
        _.close *> closed.get.timeout(5.seconds)
      )
    yield ()
