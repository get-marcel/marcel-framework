package marcel.test

import marcel.boot.RuntimeOptions
import marcel.codec.MarcelCodec
import marcel.core.*
import marcel.effects.CommandPortRegistry
import marcel.handlers.ServerQueryHandler
import marcel.policy.{AccessRule, ReadPolicy}
import marcel.read.{QuerySpec, TypedDb}
import marcel.runtime.{MarcelLog, Promotion, QueryThreads, blockingAppCode}
import marcel.runtime.publication.IndexRequirement
import marcel.server.{AppPublicUrl, MarcelServer}

import cats.effect.{Deferred, IO}
import cats.syntax.all.*
import com.comcast.ip4s.{host, port}
import fs2.io.file.Files
import io.circe.Encoder
import io.circe.parser.parse
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.dsl.io.*
import org.http4s.implicits.*

import java.io.PrintStream
import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.{ConcurrentLinkedQueue, CountDownLatch, TimeUnit}
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Using

class QueryThreadsSpec extends CatsEffectSuite:
  private val threadName: IO[String] = IO(Thread.currentThread.getName)
  private val blockingThreadName: IO[String] =
    QueryThreads.blocking(Thread.currentThread.getName)

  private def isQueryThread(name: String): Boolean = name.startsWith("marcel-query-")

  private def await(latch: CountDownLatch): Boolean = latch.await(20, TimeUnit.SECONDS)

  test("code that may block stays on the thread of its query"):
    QueryThreads
      .serve((threadName, blockingThreadName, blockingAppCode(Thread.currentThread.getName)).tupled)
      .map { (query, blocking, appCode) =>
        assert(isQueryThread(query), query)
        assertEquals((blocking, appCode), (query, query))
      }

  test("outside a query, code that may block leaves the compute threads"):
    // One more blocked call than the compute pool has threads.
    val calls = Runtime.getRuntime.availableProcessors + 1
    val released = CountDownLatch(1)
    val blocked = QueryThreads.blocking {
      val wasReleased = await(released)
      (wasReleased, Thread.currentThread.getName)
    }
    (blocked.parReplicateA(calls), IO.sleep(100.millis) *> IO(released.countDown())).parTupled
      .map { (ends, _) =>
        assert(ends.forall(_._1), "the blocked calls held the compute threads")
        assert(!ends.exists((_, name) => isQueryThread(name)))
      }

  test("a query goes back to where it came from"):
    (QueryThreads.serve(IO.unit) *> threadName).map(name => assert(!isQueryThread(name), name))

  test("queries that wait or compute hold no other query back"):
    val others = 100
    val hasStarted = CountDownLatch(others)
    val released = CountDownLatch(1)
    val waiting = QueryThreads.serve(blockingAppCode {
      hasStarted.countDown()
      await(released)
    })
    val computing = QueryThreads.serve(blockingAppCode {
      while released.getCount > 0 do Thread.onSpinWait()
    })
    val computingCount = Runtime.getRuntime.availableProcessors
    val quick = QueryThreads.serve(blockingAppCode(1 + 1))
    (waiting.parReplicateA(others), computing.parReplicateA_(computingCount)).parTupled.background
      .use { ends =>
        (IO.blocking(assert(await(hasStarted))) *> quick.replicateA(20).timeout(20.seconds))
          .guarantee(IO(released.countDown()))
          .map(answers => assertEquals(answers, List.fill(20)(2))) *>
          ends.flatMap(_.embedNever).map((waits, _) => assert(waits.forall(identity)))
      }

  test("a throw and an endless recursion fail only their query"):
    def endless(depth: Int): Int = 1 + endless(depth + 1)
    for
      thrown <- QueryThreads.serve(blockingAppCode[Int](sys.error("broken"))).attempt
      overflow <- QueryThreads.serve(blockingAppCode(endless(0))).attempt
      next <- QueryThreads.serve(blockingAppCode(1))
    yield
      assertEquals(thrown.left.map(_.getMessage), Left("broken"))
      assert(overflow.left.exists(_.isInstanceOf[AppCodeFailure]))
      assertEquals(next, 1)

  test("cancelling a query waits for the code that runs, and runs nothing after it"):
    val hasStarted = CountDownLatch(1)
    val released = CountDownLatch(1)
    val hasBodyEnded = AtomicBoolean()
    val hasRunNext = AtomicBoolean()
    val body = blockingAppCode {
      hasStarted.countDown()
      hasBodyEnded.set(await(released))
    }
    for
      isCancelled <- Deferred[IO, Unit]
      query <- QueryThreads.serve(body *> IO(hasRunNext.set(true))).start
      _ <- IO.blocking(assert(await(hasStarted)))
      cancelling <- (query.cancel *> isCancelled.complete(())).start
      _ <- IO.sleep(100.millis)
      wasCancelledEarly <- isCancelled.tryGet
      _ <- IO(released.countDown())
      _ <- cancelling.join.timeout(20.seconds)
    yield
      assertEquals(wasCancelledEarly, None)
      assert(hasBodyEnded.get)
      assert(!hasRunNext.get)

  test("cancelling a query that waits for an event ends it at once"):
    for
      isWaiting <- Deferred[IO, Unit]
      query <- QueryThreads.serve(isWaiting.complete(()) *> IO.never[Unit]).start
      _ <- isWaiting.get
      _ <- query.cancel.timeout(20.seconds)
    yield ()

  test("a log line is written on the thread of its query"):
    val terminal = System.out
    val writers = ConcurrentLinkedQueue[String]()
    val recording = new PrintStream(terminal, true):
      override def println(line: String): Unit =
        if line == "[marcel:notes] opened" then writers.add(Thread.currentThread.getName): Unit
        super.println(line)
    IO(System.setOut(recording))
      .bracket(_ => QueryThreads.serve(threadName <* MarcelLog.line(Some("notes"), "opened")))(_ =>
        IO(System.setOut(terminal))
      )
      .map(query => assertEquals(writers.asScala.toList, List(query)))

  test("only a query is moved"):
    val app = MarcelServer.onQueryThreads(HttpApp(_ => threadName.flatMap(Ok(_))))
    List(
      uri"/__marcel/queries/search" -> true,
      uri"/__marcel/commands/create" -> false,
      uri"/webhooks/payments" -> false,
      uri"/app.js" -> false
    ).traverse_ { (uri, isMoved) =>
      app
        .run(Request(Method.POST, uri))
        .flatMap(_.as[String])
        .map(name => assertEquals(isQueryThread(name), isMoved, uri.renderString))
    }

  final case class ThreadArgs() derives MarcelCodec
  final case class ThreadResult(name: String) derives MarcelCodec

  private object ThreadSpec extends QuerySpec[Any, Unit, ThreadArgs, Unit, ThreadResult]:
    override val name: QueryName = QueryName("thread")
    def access: AccessRule[Any, Unit, ThreadArgs, Unit] = AccessRule.public[Any, ThreadArgs]

  private object ThreadQuery
      extends ServerQueryHandler[Any, Unit, Any, ThreadArgs, Unit, ThreadResult](ThreadSpec):
    def run(args: ThreadArgs, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      Right(ThreadResult(Thread.currentThread.getName))

  test("a served app runs its query handlers on them"):
    Files[IO].tempDirectory.use { directory =>
      MarcelServer
        .run(
          RuntimeOptions[Unit, Unit, Unit](
            appPublicUrl = AppPublicUrl.forScenarios,
            commandPorts = CommandPortRegistry(()),
            readPolicy = ReadPolicy.denyAll,
            authContextEncoder = Encoder.encodeUnit,
            dbPath = (directory / "app.db").toNioPath,
            entities = Nil,
            ports = (),
            queries = List(ThreadQuery)
          ),
          directory,
          host"127.0.0.1",
          port"0",
          indexRequirement = IndexRequirement.PublishedOrSource,
          promotion = Promotion.OnRequest,
          viewsJar = None
        )
        .use { server =>
          val request = HttpRequest
            .newBuilder(URI(s"http://127.0.0.1:${server.address.getPort}/__marcel/queries/thread"))
            .header("Content-Type", "application/json")
            .POST(HttpRequest.BodyPublishers.ofString("""{"args":{}}"""))
            .build()
          IO.blocking(
            Using.resource(HttpClient.newHttpClient())(
              _.send(request, HttpResponse.BodyHandlers.ofString()).body
            )
          )
        }
        .flatMap(body =>
          IO.fromEither(parse(body).flatMap(_.hcursor.downField("result").get[String]("name")))
        )
        .map(name => assert(isQueryThread(name), name))
    }
