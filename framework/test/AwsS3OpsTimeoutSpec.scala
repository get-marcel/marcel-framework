package marcel.test

import cats.effect.{IO, Resource}
import io.circe.parser.decode
import marcel.core.*
import marcel.runtime.*
import marcel.runtime.store.*
import marcel.server.*
import marcel.codec.Codecs.given
import munit.CatsEffectSuite

import java.io.{EOFException, IOException, InputStream, OutputStream}
import java.net.{InetAddress, ServerSocket, Socket}
import java.nio.charset.StandardCharsets.US_ASCII
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.*
import scala.util.Random

class AwsS3OpsTimeoutSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private final case class Endpoint(url: String, requests: AtomicInteger)

  private def endpoint(
      respond: (String, InputStream, OutputStream) => Unit
  ): Resource[IO, Endpoint] =
    Resource
      .make(IO.blocking(ServerSocket(0, 50, InetAddress.getLoopbackAddress)))(server =>
        IO.blocking(server.close())
      )
      .evalMap { server =>
        val requests = AtomicInteger(0)
        IO.blocking(daemon(() => acceptForever(server, requests, respond)))
          .as(Endpoint(s"http://127.0.0.1:${server.getLocalPort}", requests))
      }

  private def daemon(body: () => Unit): Unit =
    val thread = Thread(() => body())
    thread.setDaemon(true)
    thread.start()

  private def acceptForever(
      server: ServerSocket,
      requests: AtomicInteger,
      respond: (String, InputStream, OutputStream) => Unit
  ): Unit =
    try
      while true do
        val connection = server.accept()
        daemon(() => serve(connection, requests, respond))
    catch case _: IOException => ()

  private def serve(
      connection: Socket,
      requests: AtomicInteger,
      respond: (String, InputStream, OutputStream) => Unit
  ): Unit =
    try
      val in = connection.getInputStream
      val requestHead = readRequestHead(in)
      requests.incrementAndGet()
      val out = connection.getOutputStream
      if requestHead.linesIterator.exists(_.toLowerCase.startsWith("expect: 100-continue")) then
        out.write("HTTP/1.1 100 Continue\r\n\r\n".getBytes(US_ASCII))
      respond(requestHead, in, out)
      out.flush()
    catch case _: IOException => ()
    finally connection.close()

  private def readRequestHead(in: InputStream): String =
    val head = StringBuilder()
    while !head.endsWith("\r\n\r\n") do
      val byte = in.read()
      if byte < 0 then throw EOFException("the client closed before a request head")
      head.append(byte.toChar)
    head.toString

  private def forever(out: OutputStream, bytes: Array[Byte]): Unit =
    while true do
      out.write(bytes)
      out.flush()
      Thread.sleep(500)

  private val tricklingHeaders: (String, InputStream, OutputStream) => Unit = (_, _, out) =>
    out.write("HTTP/1.1 200 OK\r\n".getBytes(US_ASCII))
    forever(out, "X-Trickle: 1\r\n".getBytes(US_ASCII))

  private val stalledBody: (String, InputStream, OutputStream) => Unit = (_, in, out) =>
    out.write("HTTP/1.1 200 OK\r\nContent-Length: 100\r\nETag: \"e\"\r\n\r\n{".getBytes(US_ASCII))
    out.flush()
    while in.read() >= 0 do ()

  private val internalError: (String, InputStream, OutputStream) => Unit = (_, _, out) =>
    val body = "<Error><Code>InternalError</Code><Message>retry</Message></Error>"
    out.write(
      ("HTTP/1.1 500 Internal Server Error\r\nConnection: close\r\n" +
        "Content-Type: application/xml\r\n" +
        s"Content-Length: ${body.length}\r\n\r\n$body").getBytes(US_ASCII)
    )

  private val bound = AwsS3Ops.BaseAttemptTimeout

  private val answerAfterBareAttempt: (String, InputStream, OutputStream) => Unit =
    (requestHead, in, out) =>
      val answerAt = System.nanoTime() + (bound + 1.second).toNanos
      val length = requestHead.linesIterator
        .collectFirst {
          case line if line.toLowerCase.startsWith("content-length:") => line.drop(15).trim.toInt
        }
        .getOrElse(throw IOException("the upload has no Content-Length"))
      if in.readNBytes(length).length < length then throw EOFException("the upload ended early")
      Thread.sleep(math.max(answerAt - System.nanoTime(), 0L) / 1_000_000L)
      out.write(
        "HTTP/1.1 200 OK\r\nETag: \"uploaded\"\r\nContent-Length: 0\r\n\r\n".getBytes(US_ASCII)
      )

  private def logAt(endpoint: Endpoint): Resource[IO, S3EventLog] =
    S3EventLog.owned(
      S3EventLogEnv(
        bucket = "timeouts",
        region = "us-east-1",
        endpoint =
          Some(S3EndpointOverride(endpoint.url, Some(S3StaticCredentials("key", "secret")))),
        segmentReadConcurrency = 1,
        lease = S3EventLogConfig()
      )
    )

  private def withLog[A](respond: (String, InputStream, OutputStream) => Unit)(
      use: (Endpoint, S3EventLog) => IO[A]
  ): IO[A] =
    endpoint(respond).flatMap(at => logAt(at).map(log => (at, log))).use(use.tupled)

  private def shipPathOf(log: S3EventLog): IO[ShipCalls] =
    IO.monotonic.map(now => log.until(RetryDeadline(now + 50.seconds)))

  private def timed[A](call: IO[A]): IO[(A, FiniteDuration)] =
    for
      startedAt <- IO.monotonic
      result <- call
      endedAt <- IO.monotonic
    yield (result, endedAt - startedAt)

  private def assertInconclusive[A](result: Either[S3Failure, A]): Unit =
    result match
      case Left(S3Failure.Inconclusive(_)) => ()
      case other => fail(s"the call answered $other")

  private def assertOneBoundedAttempt(elapsed: FiniteDuration, endpoint: Endpoint): Unit =
    assert(elapsed >= bound - 500.millis, s"the call gave up after $elapsed, before $bound")
    assert(elapsed < bound + 2.seconds, s"the call took $elapsed against a $bound bound")
    assertEquals(endpoint.requests.get, 1)

  test("a ship-path HEAD read from an endpoint that trickles headers makes one bounded attempt"):
    withLog(tricklingHeaders) { (endpoint, log) =>
      shipPathOf(log).flatMap(calls => timed(calls.readHead("app"))).map { (head, elapsed) =>
        assertInconclusive(head)
        assertOneBoundedAttempt(elapsed, endpoint)
      }
    }

  test("a ship-path HEAD read whose body stalls makes one bounded attempt"):
    withLog(stalledBody) { (endpoint, log) =>
      shipPathOf(log).flatMap(calls => timed(calls.readHead("app"))).map { (head, elapsed) =>
        assertInconclusive(head)
        assertOneBoundedAttempt(elapsed, endpoint)
      }
    }

  test("a ship-path HEAD write to an endpoint that trickles headers makes one bounded attempt"):
    withLog(tricklingHeaders) { (endpoint, log) =>
      val head =
        Head(HeadBody.ofSegments(epoch = 1L, segmentsEnd = 0L, SegmentEncoding.Gzip), etag = "etag")
      shipPathOf(log)
        .flatMap(calls =>
          timed(calls.replaceHead("app", head, HeadBody.ofSegments(1L, 1L, SegmentEncoding.Gzip)))
        )
        .map { (advanced, elapsed) =>
          assertInconclusive(advanced)
          assertOneBoundedAttempt(elapsed, endpoint)
        }
    }

  test("a call that a retry deadline bounds ends at that deadline"):
    withLog(tricklingHeaders) { (endpoint, log) =>
      for
        now <- IO.monotonic
        (head, elapsed) <- timed(log.until(RetryDeadline(now + 1.second)).readHead("app"))
      yield
        assertInconclusive(head)
        assert(elapsed >= 900.millis && elapsed < bound, s"the call ended after $elapsed")
        assertEquals(endpoint.requests.get, 1)
    }

  test("a call whose retry deadline has passed is never sent"):
    withLog(tricklingHeaders) { (endpoint, log) =>
      for
        now <- IO.monotonic
        head <- log.until(RetryDeadline(now - 1.second)).readHead("app")
      yield
        assertEquals(head, Left(S3Failure.DeadlinePassed))
        assertEquals(endpoint.requests.get, 0)
    }

  test("calls off the ship path repeat a 500, and ship-path and renewal calls send it once"):
    withLog(internalError) { (endpoint, log) =>
      def requestsFor[A](call: IO[A]): IO[(A, Int)] =
        IO(endpoint.requests.set(0)) *> call.flatMap(result => IO((result, endpoint.requests.get)))
      val lease = Lease(LeaseBody(epoch = 1L, holder = "A", expEpochMs = 0L), etag = "etag")
      for
        (retriedHead, retried) <- requestsFor(log.claimHead("app", 1L))
        (shipPathHead, shipPath) <- requestsFor(shipPathOf(log).flatMap(_.readHead("app")))
        (renewal, renewalRequests) <- requestsFor(log.renewLease("app", lease, 1_000L, 30_000L))
      yield
        assertInconclusive(retriedHead)
        assertInconclusive(shipPathHead)
        assert(retried > 1, s"the retried call made $retried requests")
        assertEquals(shipPath, 1)
        renewal match
          case LeaseWrite.Unsettled(S3Failure.Inconclusive(_), S3Failure.Inconclusive(_)) => ()
          case other => fail(s"the renewal answered $other")
        assertEquals(renewalRequests, 2)
    }

  private val dualRegionLocation: (String, InputStream, OutputStream) => Unit = (_, _, out) =>
    val body = "<LocationConstraint xmlns=\"http://s3.amazonaws.com/doc/2006-03-01/\">" +
      "iad,sjc</LocationConstraint>"
    out.write(
      ("HTTP/1.1 200 OK\r\nConnection: close\r\nContent-Type: application/xml\r\n" +
        s"Content-Length: ${body.length}\r\n\r\n$body").getBytes(US_ASCII)
    )

  test("the location of a bucket is what GetBucketLocation answers"):
    withLog(dualRegionLocation)((_, log) =>
      log.bucketLocation.map(
        assertEquals(_, Right(BucketLocation.EventuallyConsistentAcrossRegions("iad,sjc")))
      )
    )

  private val silent: (String, InputStream, OutputStream) => Unit = (_, in, _) =>
    while in.read() >= 0 do ()

  private val slowInternalError: (String, InputStream, OutputStream) => Unit = (head, in, out) =>
    Thread.sleep(1_500)
    internalError(head, in, out)

  List(
    "never answers" -> silent,
    "stalls in the body" -> stalledBody,
    "keeps answering 500 slowly" -> slowInternalError
  ).foreach((behavior, respond) =>
    test(s"the location of a bucket is unknown after a few seconds when S3 $behavior"):
      withLog(respond)((_, log) =>
        timed(log.bucketLocation).map { (location, elapsed) =>
          assertInconclusive(location)
          assert(
            elapsed < S3EventLog.BucketLocationTimeout + 3.seconds,
            s"the call took $elapsed"
          )
        }
      )
  )

  test("a ship-path segment PUT gets more time per attempt as its body grows"):
    // Random text, since the segment is compressed before it is sent.
    val blob = Random(1).alphanumeric.take(8 * 1024 * 1024).mkString
    val event = decode[Event](
      s"""{"kind":"command.invoked","id":"e","t":1,"txn":"e","causation":null,"name":"X","args":{"blob":"$blob"},"actor":null,"clientReqId":"c"}"""
    ).fold(error => throw RuntimeException(error.toString), identity)
    withLog(answerAfterBareAttempt) { (endpoint, log) =>
      shipPathOf(log)
        .flatMap(calls =>
          timed(
            calls
              .shipSegment("app", 1L, SegmentBody.of(logged(1L, List(event))), SegmentEncoding.Gzip)
          )
        )
        .map { (stored, elapsed) =>
          assertEquals(stored, Right(()))
          assert(elapsed > bound, s"the upload finished in $elapsed, inside one bare attempt")
          assertEquals(endpoint.requests.get, 1)
        }
    }
