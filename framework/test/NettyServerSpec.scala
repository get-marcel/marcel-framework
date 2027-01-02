package marcel.test

import cats.effect.std.CountDownLatch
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
import org.http4s.{HttpApp, HttpRoutes, MalformedMessageBodyFailure, Response, Status}

import java.io.InputStream
import java.lang.management.ManagementFactory
import java.lang.ref.WeakReference
import java.net.Socket
import java.nio.charset.StandardCharsets.ISO_8859_1
import javax.management.ObjectName
import scala.concurrent.duration.*

/** Checks the bytes that [[NettyServer]] puts on raw sockets. */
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
      case GET -> Root / "unfinished" =>
        val body = Stream.emits("one".getBytes) ++ Stream.raiseError[IO](RuntimeException("cut"))
        IO.pure(Response[IO]().putHeaders("Content-Length" -> "10").withBodyStream(body))
      case GET -> Root / "injected" => Ok("page", "X-Value" -> "a\r\nX-Other: b")
      case GET -> Root / "closing" => Ok("page", "Connection" -> "close")
      case GET -> Root / "keeping" => Ok(Stream("page").covary[IO], "Connection" -> "keep-alive")
      case GET -> Root / "slow" => IO.sleep(600.millis) *> Ok("slow")
      case POST -> Root / "ignored" => Ok("ignored")
      case request @ POST -> Root / "echo" => request.as[String].flatMap(Ok(_))
      case request @ POST -> Root / "twice" =>
        (request.as[String], request.as[String]).tupled
          .flatMap((first, second) => Ok(s"$first,$second"))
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

    /** Closes with a reset, which the server sees at once. */
    def reset: IO[Unit] = IO.blocking { socket.setSoLinger(true, 0); socket.close() }

    def endInput: IO[Unit] = IO.blocking(socket.shutdownOutput())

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

  private val chunkedPost =
    "POST /echo HTTP/1.1\r\nHost: localhost\r\nTransfer-Encoding: chunked\r\n\r\n"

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

  private val pipelinedCount = 800

  test("many requests sent together are answered in order, also when the client ends its side"):
    val requests = (1 to pipelinedCount).map(number => post("/echo", s"<$number>")).mkString
    talking() { client =>
      client.send(requests) *> client.readAnswer.replicateA(pipelinedCount) <*
        client.send(get("/")) <* client.readAnswer
    }.map(answers =>
      assertEquals(answers.map(_._2), (1 to pipelinedCount).toList.map(n => s"<$n>"))
    )
      *> talking()(client => client.send(requests) *> client.endInput *> client.readToEnd)
        .map { answers =>
          val bodies = "<(\\d+)>".r.findAllMatchIn(answers).map(_.group(1).toInt).toList
          assertEquals(bodies, (1 to pipelinedCount).toList)
        }

  /** How many objects of `className` are reachable in this JVM. */
  private def liveCount(className: String): IO[Int] = IO.blocking {
    val histogram = ManagementFactory.getPlatformMBeanServer.invoke(
      ObjectName("com.sun.management:type=DiagnosticCommand"),
      "gcClassHistogram",
      Array[Object](Array.empty[String]),
      Array(classOf[Array[String]].getName)
    )
    histogram.toString.linesIterator
      .map(_.trim.split("\\s+"))
      .collectFirst { case Array(_, instances, _, `className`, _*) => instances.toInt }
      .getOrElse(0)
  }

  test("requests that wait for their turn stay bytes"):
    val connections = 20
    for
      started <- CountDownLatch[IO](connections)
      release <- Deferred[IO, Unit]
      app = HttpApp[IO](_ => started.release *> release.get *> Ok("page"))
      strings <- liveCount("java.lang.String")
      (waiting, answers) <- serving(immediate, app).use { server =>
        connect(server).replicateA(connections).use { clients =>
          for
            _ <- clients.traverse_(_.send(get("/") * pipelinedCount))
            _ <- started.await
            waiting <- liveCount("io.netty.handler.codec.http.DefaultHttpRequest")
            _ <- release.complete(())
            answers <- clients.parTraverse(_.readAnswer.replicateA(pipelinedCount))
          yield (waiting, answers)
        }
      }
    yield
      assert(strings > 0)
      assert(waiting < 100, s"$waiting requests are decoded")
      assertEquals(answers.flatten.map(_._2).distinct, List("page"))

  test("the connection closes when the client or the app asks for it"):
    List(get("/", "Connection: close\r\n"), get("/closing")).traverse_ { request =>
      talking()(client => client.send(request) *> client.readToEnd).map { answer =>
        assert(answer.contains("Connection: close\r\n"), answer)
        assert(answer.endsWith("\r\n\r\npage"), answer)
      }
    }

  test("a client that asks for it is disconnected, whatever the app says"):
    val requests = List(
      get("/keeping", "Connection: close\r\n"),
      "GET /keeping HTTP/1.0\r\n\r\n",
      "GET /keeping HTTP/1.0\r\nConnection: keep-alive\r\n\r\n"
    )
    requests.traverse_ { request =>
      talking()(client => client.send(request) *> client.readToEnd).map { answer =>
        assert(answer.contains("Connection: close\r\n"), answer)
        assert(!answer.contains("keep-alive"), answer)
      }
    }

  test("a client that ends its side after a request still gets the answer"):
    List(get("/slow") -> "slow", post("/echo", "body") + get("/slow") -> "slow").traverse_ {
      (request, end) =>
        talking()(client => client.send(request) *> client.endInput *> client.readToEnd)
          .map(answer => assert(answer.endsWith(s"\r\n\r\n$end"), answer))
    }

  test("a request cut off inside its body gets no answer"):
    val cut = post("/echo", "body").dropRight(1)
    talking()(client => client.send(cut) *> client.endInput *> client.readToEnd)
      .assertEquals("")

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
        _ <- client.send(chunkedPost + "3\r\none\r\n")
        _ <- client.send("3\r\ntwo\r\n0\r\n\r\n")
        chunked <- client.readAnswer
        _ <- client.send(s"${chunkedPost}3\r\none\r\n0\r\n\r\n${chunkedPost}3\r\ntwo\r\n0\r\n\r\n")
        together <- client.readAnswer.replicateA(2)
        _ <- client.send(chunkedPost.replace("/echo", "/twice") + "3\r\none\r\n0\r\n\r\n")
        twice <- client.readAnswer
      yield
        assertEquals(sized._2, "3000000")
        assertEquals(chunked._2, "onetwo")
        assertEquals(together.map(_._2), List("one", "two"))
        assertEquals(twice._2, "one,")
    }

  test("an app that stops waiting for a body may read it later, and still answer"):
    val limits = immediate.copy(idleTimeout = 1.second)
    for
      // Many at once, so that bytes arrive before the canceled read is forgotten.
      stoppedWaiting <- Deferred[IO, Unit].replicateA(64)
      app = HttpRoutes
        .of[IO] { case request @ POST -> Root / IntVar(index) =>
          for
            early <- request.as[String].timeoutTo(100.millis, IO.pure("nothing"))
            _ <- stoppedWaiting(index).complete(())
            _ <- IO.sleep(limits.idleTimeout + 500.millis)
            body <- request.as[String]
            response <- Ok(s"$early, then $body")
          yield response
        }
        .orNotFound
      answers <- serving(limits, app).use { server =>
        stoppedWaiting.zipWithIndex.parTraverse { (hasStoppedWaiting, index) =>
          connect(server).use { client =>
            client.send(chunkedPost.replace("/echo", s"/$index")) *> hasStoppedWaiting.get *>
              client.send("3\r\none\r\n") *> IO.sleep(50.millis) *>
              client.send("3\r\ntwo\r\n0\r\n\r\n") *> client.readAnswer
          }
        }
      }
    yield assertEquals(answers.map(_._2).distinct, List("nothing, then onetwo"))

  test("the app answers while the client still sends"):
    talking() { client =>
      for
        _ <- client.send(chunkedPost.replace("/echo", "/stream") + "3\r\none\r\n")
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

  test("a transfer encoding other than chunked is refused, and nothing after it runs"):
    val encodings = List(
      "Transfer-Encoding: xchunked\r\n",
      "Transfer-Encoding: gzip\r\nContent-Length: 3\r\n",
      "Transfer-Encoding: gzip, chunked\r\n",
      "Transfer-Encoding: gzip\r\nTransfer-Encoding: chunked\r\n",
      "Transfer-Encoding: \r\n"
    )
    encodings.traverse_ { encoding =>
      val request = s"POST /echo HTTP/1.1\r\nHost: localhost\r\n$encoding\r\n"
      talking()(client => client.send(request + get("/")) *> client.readToEnd).map { answer =>
        assertStatus(answer, 400)
        assert(answer.endsWith("\r\n\r\n"), answer)
      }
    }

  test("a body that is not HTTP is answered as the client's mistake, and not logged"):
    def answering(app: HttpApp[IO], parts: String*): IO[String] =
      talking(app = app) { client =>
        parts.traverse_(part => client.send(part) *> IO.sleep(50.millis)) *> client.readToEnd
      }
    val readsLater = HttpApp[IO](request => IO.sleep(200.millis) *> routes(request))
    val refusesText = HttpApp[IO](_ => IO.raiseError(MalformedMessageBodyFailure("x" * 1000)))
    for
      answers <- IO.ref(List.empty[String])
      refused <- IO.ref("")
      printed <- printedDuring {
        List(
          answering(routes, chunkedPost + "-3\r\none\r\n" + get("/")),
          answering(routes, chunkedPost, "3\r\none\r\n", "nonsense\r\n", get("/")),
          answering(routes, chunkedPost + "3\r\none, and more\r\n"),
          answering(readsLater, chunkedPost + "-3\r\n")
        ).sequence.flatMap(answers.set) *>
          answering(refusesText, get("/", "Connection: close\r\n")).flatMap(refused.set)
      }
      malformed <- answers.get
      failure <- refused.get
    yield
      malformed.foreach { answer =>
        assertStatus(answer, 400)
        assert(answer.contains("Connection: close\r\n"), answer)
        assert(answer.endsWith("\r\n\r\n"), answer)
      }
      assertStatus(failure, 500)
      assertEquals(printed, "")

  test("the app may refuse a body that its client has announced but not sent"):
    val head = (path: String) =>
      s"POST $path HTTP/1.1\r\nHost: localhost\r\nExpect: 100-continue\r\nContent-Length: 4\r\n\r\n"
    for
      refused <- talking()(client => client.send(head("/ignored")) *> client.readToEnd)
      echoed <- talking()(client => client.send(head("/echo") + "body") *> client.readAnswer)
    yield
      assert(refused.endsWith("\r\n\r\nignored"), refused)
      assertEquals(echoed._2, "body")

  test("a body that is not as long as it says is a failure, whatever its size"):
    def answering(declared: Int, body: Stream[IO, Byte]): IO[String] =
      val response = Response[IO]()
        .putHeaders("Content-Length" -> declared.toString)
        .withBodyStream(body)
      talking(app = HttpApp[IO](_ => IO.pure(response))) { client =>
        client.send(get("/", "Connection: close\r\n")) *> client.readToEnd
      }
    def bytes(size: Int): Stream[IO, Byte] = Stream.emits(Array.fill[Byte](size)('x'))
    val endless = bytes(1000).repeat
    for
      answers <- IO.ref(List.empty[String])
      printed <- printedDuring {
        List(10 -> bytes(3), 10 -> endless, 200000 -> bytes(150000), 200000 -> endless)
          .traverse(answering(_, _))
          .flatMap(answers.set)
      }
      received <- answers.get
    yield
      received.take(2).foreach { answer =>
        assertStatus(answer, 500)
        assert(answer.endsWith("\r\n\r\n"), answer)
      }
      received.drop(2).foreach { answer =>
        assertStatus(answer, 200)
        assert(answer.count(_ == 'x') < 200000)
      }
      List(10, 200000).foreach { declared =>
        val line = s"a response body does not have the $declared bytes it declares"
        assertEquals(printed.linesIterator.count(_.endsWith(line)), 2, printed)
      }

  test("a failed app answers 500, and a failed body closes the connection early"):
    talking() { client =>
      for
        _ <- client.send(get("/failure"))
        failure <- client.readAnswer
        _ <- client.send(get("/unfinished"))
        unfinished <- client.readAnswer
        _ <- client.send(get("/broken"))
        broken <- client.readToEnd
      yield
        List(failure, unfinished).foreach { (head, body) =>
          assertStatus(head, 500)
          assertEquals(body, "")
        }
        assert(broken.endsWith("3\r\none\r\n"), broken)
    }

  test("a failure of the app is logged, and a client that leaves is not"):
    val answersLate = HttpApp[IO](_ => IO.sleep(200.millis) *> Ok(Array.fill[Byte](3000000)('x')))
    val failing = (_: WebSocketBuilder2[IO]).build(
      Stream.raiseError[IO](RuntimeException("socket failed")),
      _.drain
    )
    for
      failures <- printedDuring {
        talking()(client => client.send(get("/failure")) *> client.readAnswer.void) *>
          talking()(client => client.send(get("/broken")) *> client.readToEnd.void) *>
          talking()(client => client.send(get("/unfinished")) *> client.readAnswer.void) *>
          webSocket(failing)(_.readToEnd.void)
      }
      departures <- printedDuring {
        serving(Limits(), answersLate).use { server =>
          connect(server).use(_.send(get("/")))
        } *> webSocket(echo)(_.close)
      }
    yield
      List("RuntimeException: failed", "RuntimeException: cut", "RuntimeException: socket failed")
        .foreach(failure => assert(failures.contains(failure), failures))
      assertEquals(departures, "")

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
      early <- talking(limits) { client =>
        client.send(get("/slow") + "GET / HT") *> client.readAnswer *>
          client.readToEnd
      }
    yield assertEquals(List(silent, partial, later, early), List("", "", "", ""))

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

  test("the server lets go of a connection that closes inside a request"):
    val addresses = IO.ref(List.empty[WeakReference[AnyRef]])
    val limits = immediate.copy(headTimeout = 1.hour, idleTimeout = 1.hour)
    val cuts = List("GET / HT", post("/echo", "body").dropRight(1), s"${chunkedPost}3\r\non")
    def isReleased(connection: WeakReference[AnyRef]): IO[Boolean] =
      IO.blocking(System.gc()) *> IO(connection.get == null)
    addresses.flatMap { seen =>
      // A connection holds on to the address that its requests show.
      val app = HttpApp[IO] { request =>
        seen.update(WeakReference[AnyRef](request.remote.get) :: _) *> routes(request)
      }
      serving(limits, app).use { server =>
        cuts.traverse_ { cut =>
          for
            _ <- seen.set(Nil)
            _ <- connect(server).use { client =>
              client.send(get("/")) *> client.readAnswer *> client.send(cut)
            }
            connection <- seen.get.map(_.last)
            _ <- isReleased(connection)
              .flatTap(isGone => IO.sleep(20.millis).unlessA(isGone))
              .iterateUntil(identity)
              .timeoutTo(5.seconds, IO(fail(s"still holds the connection cut after: $cut")))
          yield ()
        }
      }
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

  /** An app whose `/slow` says when it started, then waits for `release`. */
  private final case class SlowApp(
      started: Deferred[IO, Unit],
      release: Deferred[IO, Unit],
      hasEnded: Ref[IO, Boolean]
  ):
    val app: HttpApp[IO] = HttpApp[IO] {
      case GET -> Root / "slow" =>
        started.complete(()) *> release.get *> hasEnded.set(true) *> Ok("slow")
      case _ => Ok("page")
    }

  private val slowApp: IO[SlowApp] =
    (Deferred[IO, Unit], Deferred[IO, Unit], Ref.of[IO, Boolean](false)).mapN(SlowApp(_, _, _))

  test("a request whose client left keeps its place under the limit until it ends"):
    slowApp.flatMap { slow =>
      serving(immediate.copy(maxConnections = 1), slow.app).use { server =>
        for
          _ <- connect(server).use(client =>
            client.send(get("/slow")) *> slow.started.get *> client.reset
          )
          page <- connect(server).use { second =>
            for
              _ <- second.send(get("/"))
              answer <- second.readAnswer.start
              isWaiting <- answer.join.as(false).timeoutTo(500.millis, IO.pure(true))
              _ <- slow.release.complete(())
              page <- answer.joinWithNever
            yield
              assert(isWaiting)
              page
          }
          later <- connect(server).use(client => client.send(get("/")) *> client.readAnswer)
        yield assertEquals(List(page._2, later._2), List("page", "page"))
      }
    }

  test("the limit holds when many clients connect at once"):
    serving(immediate.copy(maxConnections = 1)).use { server =>
      connect(server).replicateA(30).use { clients =>
        for
          hasAnswered <- Deferred[IO, Unit]
          answered <- Ref.of[IO, Int](0)
          ask = (client: Client) =>
            client.send(get("/")) *> client.readAnswer *>
              answered.update(_ + 1) *> hasAnswered.complete(()).void
          asking <- clients.traverse(ask(_).attempt.start)
          _ <- hasAnswered.get *> IO.sleep(300.millis)
          count <- answered.get
          _ <- clients.traverse_(_.close) *> asking.traverse_(_.join)
        yield assertEquals(count, 1)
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

  test("the shutdown waits for a request whose client left"):
    for
      slow <- slowApp
      allocated <- serving(Limits(), slow.app).allocated
      (server, shutDown) = allocated
      _ <- connect(server).use(client =>
        client.send(get("/slow")) *> slow.started.get *> client.reset
      )
      _ <- IO.sleep(200.millis)
      stopping <- shutDown.start
      isWaiting <- stopping.join.as(false).timeoutTo(500.millis, IO.pure(true))
      _ <- slow.release.complete(())
      _ <- stopping.joinWithNever.timeout(5.seconds)
      hasEnded <- slow.hasEnded.get
    yield
      assert(isWaiting)
      assert(hasEnded)

  test("the shutdown cancels a request whose client left once its timeout is over"):
    for
      slow <- slowApp
      allocated <- serving(Limits(shutdownTimeout = 300.millis), slow.app).allocated
      (server, shutDown) = allocated
      _ <- connect(server).use(client =>
        client.send(get("/slow")) *> slow.started.get *> client.reset
      )
      (duration, _) <- shutDown.timed.timeout(3.seconds)
      hasEnded <- slow.hasEnded.get
    yield
      assert(duration >= 300.millis, duration.toString)
      assert(!hasEnded)

  /** What a client still receives when its server shuts down. */
  private def shutDownDuring(app: WebSocketBuilder2[IO] => HttpApp[IO], request: String)(
      isOpen: Client => IO[Unit]
  ): IO[String] =
    NettyServer
      .serve(ipv4"127.0.0.1", port"0", Limits(shutdownTimeout = 100.millis))(app)
      .allocated
      .flatMap { (server, shutDown) =>
        connect(server).use { client =>
          client.send(request) *> isOpen(client) *>
            shutDown.timeoutAndForget(3.seconds) *> client.readToEnd
        }
      }

  test("the shutdown cancels a request that outlasts its timeout"):
    for
      started <- Deferred[IO, Unit]
      wasCanceled <- Ref.of[IO, Boolean](false)
      app = HttpApp[IO](_ =>
        started.complete(()) *> IO.never[Response[IO]].onCancel(wasCanceled.set(true))
      )
      received <- shutDownDuring(_ => app, get("/"))(_ => started.get)
      result <- wasCanceled.get
    yield
      assert(result)
      assertEquals(received, "")

  test("the shutdown closes a WebSocket that outlasts its timeout"):
    for
      wasClosed <- Ref.of[IO, Boolean](false)
      received <- shutDownDuring(
        builder =>
          HttpApp[IO](_ =>
            builder.withOnClose(wasClosed.set(true)).build(Stream.never[IO], _.drain)
          ),
        upgrade
      )(_.readHead.map(assertStatus(_, 101)))
      result <- wasClosed.get
    yield
      assert(result)
      assertEquals(received, "")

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

  private def closeFrame(status: Short): (Int, List[Byte]) =
    (8, List((status >> 8).toByte, status.toByte))

  private def webSocket[A](
      app: WebSocketBuilder2[IO] => IO[Response[IO]],
      limits: Limits = immediate
  )(use: Client => IO[A]): IO[A] =
    NettyServer
      .serve(ipv4"127.0.0.1", port"0", limits)(builder => HttpApp[IO](_ => app(builder)))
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

  test("frames that come right behind the handshake are not lost"):
    val text = List("one\n", "two\r\n\r\n", "three")
    NettyServer
      .serve(ipv4"127.0.0.1", port"0", immediate)(builder => HttpApp[IO](_ => echo(builder)))
      .flatMap(connect)
      .use { client =>
        client.sendBytes(upgrade.getBytes(ISO_8859_1) ++ text.flatMap(frame(1, _))) *>
          client.readHead.map(assertStatus(_, 101)) *> text.traverse(_ => readFrame(client))
      }
      .assertEquals(text.map(line => (1, line.getBytes.toList)))

  test("the server answers the client's close, and then ends the connection"):
    for
      closed <- Deferred[IO, Unit]
      answer <- webSocket(
        _.withOnClose(closed.complete(()).void).build(Stream.never[IO], _.drain)
      ) { client =>
        client.sendBytes(frame(8, "")) *> (readFrame(client), client.readToEnd).tupled
      }
      _ <- closed.get.timeout(5.seconds)
    yield assertEquals(answer, (closeFrame(1000), ""))

  test("the server closes once the app has sent everything"):
    webSocket(_.build(Stream.emit(WebSocketFrame.Text("only")), _.drain)) { client =>
      for
        message <- readFrame(client)
        close <- readFrame(client)
        _ <- client.sendBytes(frame(8, ""))
        end <- client.readToEnd
      yield
        assertEquals(message._2, "only".getBytes.toList)
        assertEquals(close, closeFrame(1000))
        assertEquals(end, "")
    }

  test("a WebSocket whose client breaks the protocol closes with the reason"):
    val unmasked = Array[Byte](0x81.toByte, 1, 'x')
    val tooLarge = Array[Byte](0x82.toByte, 0xff.toByte, 0, 0, 0, 0, 0x7f, 0, 0, 0)
    List(unmasked -> 1002, tooLarge -> 1009).traverse_ { (bytes, status) =>
      webSocket(echo)(client => client.sendBytes(bytes) *> client.readToEnd).map { end =>
        val received = end.getBytes(ISO_8859_1).toList
        assertEquals(
          received.take(1) -> received.slice(2, 4), {
            val (opcode, code) = closeFrame(status.toShort)
            List((0x80 | opcode).toByte) -> code
          }
        )
      }
    }

  test("a frame may take longer than the idle timeout to arrive"):
    webSocket(echo, immediate.copy(idleTimeout = 400.millis)) { client =>
      frame(1, "hello").toList.traverse_(byte =>
        client.sendBytes(Array(byte)) *> IO.sleep(100.millis)
      ) *> readFrame(client)
    }.assertEquals((1, "hello".getBytes.toList))

  test("a WebSocket ends when its client disappears"):
    for
      closed <- Deferred[IO, Unit]
      _ <- webSocket(_.withOnClose(closed.complete(()).void).build(Stream.never[IO], _.drain))(
        _.close *> closed.get.timeout(5.seconds)
      )
    yield ()
