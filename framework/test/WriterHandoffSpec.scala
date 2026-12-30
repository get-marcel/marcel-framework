package marcel.test

import cats.effect.testkit.TestControl
import cats.effect.{Deferred, IO, Ref, Resource}
import cats.syntax.all.*
import com.comcast.ip4s.{Port, host, port}
import io.circe.syntax.*
import io.circe.{Codec, Json}
import marcel.auth.{AuthConfig, AuthMiddleware, JwtCodec}
import marcel.contracts.HandoffStatus
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.{Clock, CommandPortRegistry, Random, ReadEffect}
import marcel.entity.*
import marcel.evolution.*
import marcel.handlers.*
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.publication.IndexRequirement
import marcel.runtime.store.*
import marcel.server.*
import marcel.transport.CommandRequest
import munit.CatsEffectSuite
import org.http4s.implicits.*
import org.http4s.{Header, HttpApp, Method, Request, Response, Status}
import org.typelevel.ci.CIString

import java.net.http.{HttpClient, HttpRequest, HttpResponse, WebSocket}
import java.net.{ServerSocket, URI}
import java.nio.file.{Files as JFiles, Path}
import java.time.{Instant, LocalDate}
import java.util.concurrent.atomic.AtomicReference
import java.util.concurrent.{CompletableFuture, CompletionStage, CountDownLatch, TimeUnit}
import scala.concurrent.duration.*

class WriterHandoffSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 30.seconds

  private val uuid = "33333333-3333-3333-3333-333333333333"
  private val secret: Array[Byte] = Array.fill[Byte](32)(7)

  private val memberDef = EntityDef[Json](
    name = EntityName("member"),
    fields = Map("name" -> FieldDef.Str(required = true))
  )

  final case class AddMemberArgs(name: String) derives Codec.AsObject

  private object AddMemberSpec extends CommandSpec[Any, Unit, AddMemberArgs, Unit]:
    override val name: CommandName = CommandName("add_member")
    def access: AccessRule[Any, Unit, AddMemberArgs, Unit] = AccessRule.public[Any, AddMemberArgs]
    def validate(args: AddMemberArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: AddMemberArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  private object AddMemberHandler
      extends CommandHandler[Any, Unit, Any, AddMemberArgs, Unit](AddMemberSpec):
    def handle(args: AddMemberArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      Right(
        List(
          EventDraft.EntityCreated(memberDef.name, Map("name" -> Json.fromString(args.name)))
        )
      )

  private object AddMemberMigration extends Migration[Any]:
    override val slug: String = "add_migrated_member"
    def date: LocalDate = LocalDate.of(2026, 11, 18)
    override def run(using
        db: TypedDb[Any],
        clock: Clock,
        random: Random,
        cap: ReadEffect
    ): List[EventDraft] =
      List(EventDraft.EntityCreated(memberDef.name, Map("name" -> Json.fromString("migrated"))))

  // The servers must know their ports before they start.
  private val freePort: IO[Port] = IO.blocking {
    val socket = ServerSocket(0)
    try Port.fromInt(socket.getLocalPort).get
    finally socket.close()
  }

  private def machineAt(id: String, port: Port): MachineAddress =
    MachineAddress(FlyMachineId(id), s"http://127.0.0.1:$port")

  private def serve(
      machine: Option[MachineAddress],
      port: Port,
      s3log: S3EventLog,
      hasHomePage: Boolean = true,
      migrations: List[Migration[?]] = Nil
  ): Resource[IO, Unit] =
    for
      dir <- Resource.eval(IO.blocking(JFiles.createTempDirectory("writer-handoff-spec-")))
      _ <- Resource.eval(
        IO.whenA(hasHomePage)(
          IO.blocking(JFiles.writeString(dir.resolve("index.html"), "<html></html>")).void
        )
      )
      _ <- MarcelServer.run(
        RuntimeOptions[Unit, Unit, Unit](
          appPublicUrl = AppPublicUrl.forScenarios,
          commandPorts = CommandPortRegistry(()),
          readPolicy = ReadPolicy.denyAll,
          authContextEncoder = io.circe.Encoder.encodeUnit,
          dbPath = dir.resolve("app.db"),
          entities = List(memberDef),
          ports = (),
          handlers = List(AddMemberHandler),
          migrations = migrations,
          appId = Some(uuid),
          s3EventLog = Some(s3log),
          machine = machine,
          access = AppAccessFixtures.openSignUpAccess,
          authConfig = AuthConfig(secret, allowPublicRegistration = true)
        ),
        fs2.io.file.Path.fromNioPath(dir),
        host"127.0.0.1",
        port,
        indexRequirement = IndexRequirement.PublishedOrSource,
        promotion = Promotion.AtBoot,
        viewsJar = None
      )
    yield ()

  private def send(
      client: HttpClient,
      url: String,
      command: Option[String],
      headers: (String, String)*
  ): IO[HttpResponse[String]] =
    IO.interruptible {
      val request =
        HttpRequest.newBuilder(URI.create(url)).header("Content-Type", "application/json")
      headers.foreach((name, value) => request.header(name, value))
      command.foreach(body => request.POST(HttpRequest.BodyPublishers.ofString(body)))
      client.send(request.build(), HttpResponse.BodyHandlers.ofString())
    }

  private def addMember(name: String): String =
    CommandRequest(
      args = Json.obj("name" -> name.asJson),
      clientReqId = ClientReqId.fresh().value
    ).asJson.noSpaces

  private val fromProxy = "Fly-Forwarded-Port" -> "443"

  private def throughProxy(
      client: HttpClient,
      first: MachineAddress,
      machines: List[MachineAddress],
      path: String,
      command: Option[String]
  ): IO[Int] =
    send(client, first.url + path, command, fromProxy).flatMap { answer =>
      val replay = answer.headers.firstValue("fly-replay")
      if replay.isEmpty then IO.pure(answer.statusCode)
      else
        val id = replay.get.stripPrefix("instance=")
        val machine = machines.find(_.flyMachineId.value == id).getOrElse(fail(s"no machine $id"))
        send(client, machine.url + path, command, fromProxy).map(_.statusCode)
    }

  private def closedSocket(client: HttpClient, machine: MachineAddress): IO[IO[Unit]] =
    IO.blocking {
      val closed = CompletableFuture[Unit]()
      val listener = new WebSocket.Listener:
        override def onClose(socket: WebSocket, code: Int, reason: String): CompletionStage[?] =
          closed.complete(()): Unit
          null
        override def onError(socket: WebSocket, error: Throwable): Unit =
          closed.complete(()): Unit
      client
        .newWebSocketBuilder()
        .buildAsync(
          URI.create(machine.url.replace("http:", "ws:") + "/__marcel/ws/commits"),
          listener
        )
        .join()
      IO.fromCompletableFuture(IO.pure(closed))
    }

  test("the next machine takes the app over while requests keep being answered"):
    for
      (s3log, _) <- InMemoryS3Ops.fresh
      oldPort <- freePort
      nextPort <- freePort
      old = machineAt("old", oldPort)
      next = machineAt("next", nextPort)
      path = "/__marcel/commands/add_member"
      written <- Ref.of[IO, Vector[String]](Vector.empty)
      refused <- Ref.of[IO, Vector[Int]](Vector.empty)
      _ <- serve(Some(old), oldPort, s3log).surround {
        val client = HttpClient.newHttpClient()
        def request(path: String, command: Option[String]): IO[Int] =
          throughProxy(client, old, List(old, next), path, command)
        def write(number: Int): IO[Unit] =
          request(path, Some(addMember(s"m$number"))).flatMap(status =>
            if status == 200 then written.update(_ :+ s"m$number")
            else refused.update(_ :+ status)
          )
        def register(number: Int): IO[Unit] =
          val account = Json.obj(
            "email" -> s"m$number@example.com".asJson,
            "password" -> "hunter2hunter2".asJson
          )
          request("/__marcel/auth/register", Some(account.noSpaces)).flatMap(status =>
            IO.whenA(status != 200)(refused.update(_ :+ status))
          )
        def writeFrom(number: Int): IO[Nothing] =
          write(number) >> IO.sleep(5.millis) >> writeFrom(number + 1)
        def registerFrom(number: Int): IO[Nothing] = register(number) >> registerFrom(number + 1)
        val read = request("/__marcel/auth/config", None).flatMap(status =>
          IO.whenA(status != 200)(refused.update(_ :+ status))
        )
        write(0) *> closedSocket(client, old).flatMap { socketClosed =>
          serve(Some(next), nextPort, s3log).surround(
            (
              writeFrom(1).background,
              registerFrom(1).background,
              (read >> IO.sleep(5.millis)).foreverM.background
            ).tupled
              .surround(socketClosed.timeout(20.seconds) *> IO.sleep(300.millis))
              // A server waits for idle connections before it stops.
              .guarantee(IO.blocking(client.shutdownNow()))
          )
        }
      }
      names <- written.get
      failures <- refused.get
      tail <- s3log.readContiguousTail(uuid)
      logged = tail.collect {
        case created: Event.EntityCreated if created.entity == memberDef.name =>
          created.data("name").asString.get
      }
    yield
      assertEquals(failures, Vector.empty)
      assert(names.size > 1, names)
      assertEquals(logged.take(names.size).toVector, names)
      assertEquals(logged.distinct, logged)

  test("a release whose home page fails gives the app back before it writes its migration"):
    for
      (s3log, _) <- InMemoryS3Ops.fresh
      oldPort <- freePort
      nextPort <- freePort
      old = machineAt("old", oldPort)
      next = machineAt("next", nextPort)
      (failure, statuses) <- serve(Some(old), oldPort, s3log).surround(
        Resource.fromAutoCloseable(IO(HttpClient.newHttpClient())).use { client =>
          def write(name: String): IO[Int] = throughProxy(
            client,
            old,
            List(old, next),
            "/__marcel/commands/add_member",
            Some(addMember(name))
          )
          for
            before <- write("before")
            starting <- serve(
              Some(next),
              nextPort,
              s3log,
              hasHomePage = false,
              migrations = List(AddMemberMigration)
            ).use_.attempt.start
            _ <- (IO.sleep(20.millis) *> s3log.lastLease(uuid))
              .iterateUntil(_.flatMap(_.machine).contains(next))
            during <- write("during")
            failure <- starting.joinWithNever
            after <- write("after")
          yield (failure, List(before, during, after))
        }
      )
      members <- membersIn(s3log)
    yield
      assertEquals(
        failure.left.toOption.map(_.getMessage),
        Some("/ answered 404, so the previous machine keeps the app")
      )
      assertEquals(statuses, List(200, 200, 200))
      assertEquals(members, List("before", "during", "after"))

  test("a release whose home page fails serves when no previous machine can"):
    for
      (s3log, _) <- InMemoryS3Ops.fresh
      port <- freePort
      status <- serve(Some(machineAt("only", port)), port, s3log, hasHomePage = false).surround(
        Resource
          .fromAutoCloseable(IO(HttpClient.newHttpClient()))
          .use(
            send(
              _,
              s"http://127.0.0.1:$port/__marcel/commands/add_member",
              Some(addMember("m"))
            )
          )
      )
    yield assertEquals(status.statusCode, 200)

  test("a caller without a token learns whether the machine can hand the app over"):
    def statusWith(handoff: Boolean): IO[Int] =
      for
        (s3log, _) <- InMemoryS3Ops.fresh
        port <- freePort
        machine = machineAt("old", port)
        answer <- serve(Option.when(handoff)(machine), port, s3log).surround(
          Resource
            .fromAutoCloseable(IO(HttpClient.newHttpClient()))
            .use(
              send(
                _,
                s"${machine.url}/__marcel/admin/handoff",
                None,
                "Authorization" -> "Bearer none"
              )
            )
        )
      yield answer.statusCode
    List(true, false).traverse(statusWith).assertEquals(List(401, 404))

  private val self = machineAt("old", port"1")
  private val nextMachine = machineAt("next", port"1")

  private def handoffRequest(token: String): Request[IO] =
    Request[IO](Method.POST, uri"/__marcel/admin/handoff")
      .putHeaders(Header.Raw(CIString("Authorization"), s"Bearer $token"))

  private val supervisorToken: String =
    JwtCodec.sign(secret, RefTo[User](AuthMiddleware.InternalAdminSubject), Instant.now, 1.hour)

  private def leaseOf(machine: MachineAddress): LeaseBody =
    LeaseBody(2L, "holder", Long.MaxValue, Some(machine))

  private final class FakeWriter(
      val stopped: Ref[IO, Boolean],
      val stops: Ref[IO, Int],
      val areJobsDone: Ref[IO, IO[Boolean]],
      val lease: Ref[IO, Option[LeaseBody]],
      val serving: Ref[IO, Option[MachineAddress]],
      val isNextReached: Ref[IO, Boolean],
      val answered: Ref[IO, List[String]],
      val writeTime: Ref[IO, FiniteDuration]
  ):
    val writer: WriterHandoff.Writer = WriterHandoff.Writer(
      isWriter = stopped.get.map(!_),
      pauseJobs = _ => Resource.eval(areJobsDone.get.flatten),
      quiesce = stops.update(_ + 1) *> stopped.set(true),
      takeBack = stopped.set(false).as(WriterResumption.Resumed),
      liveLease = lease.get,
      statusOf = machine =>
        (serving.get, isNextReached.get).mapN((serving, isReached) =>
          serving
            .map(writer => HandoffStatus(writer == machine, isReached))
            .toRight(IllegalStateException("no answer"))
        ),
      endProcess = _ => IO.unit
    )
    val app: HttpApp[IO] = HttpApp(request =>
      if request.method == Method.GET then IO.pure(Response[IO](Status.Ok))
      else
        request
          .as[String]
          .flatMap(body =>
            stopped.get.ifM(
              IO.pure(WriteRefusal.reloading),
              writeTime.get.flatMap(IO.sleep) *> answered.update(body :: _).as(Response[IO]())
            )
          )
    )

  private def withHandoff[A](use: (FakeWriter, HttpApp[IO]) => IO[A]): IO[A] =
    withHandoffIn(WriterHandoff.Timing(20.millis, 20.millis))((fake, handoff) =>
      use(fake, handoff(fake.app, logged = identity))
    )

  private def withHandoffIn[A](timing: WriterHandoff.Timing)(
      use: (FakeWriter, WriterHandoff) => IO[A]
  ): IO[A] =
    (
      Ref.of[IO, Boolean](false),
      Ref.of[IO, Int](0),
      Ref.of[IO, IO[Boolean]](IO.pure(true)),
      Ref.of[IO, Option[LeaseBody]](Some(leaseOf(nextMachine))),
      Ref.of[IO, Option[MachineAddress]](None),
      Ref.of[IO, Boolean](false),
      Ref.of[IO, List[String]](Nil),
      Ref.of[IO, FiniteDuration](Duration.Zero)
    ).mapN(FakeWriter(_, _, _, _, _, _, _, _))
      .flatMap(fake =>
        WriterHandoff
          .create(None, self, fake.writer, secret, timing)
          .use(use(fake, _))
      )

  private val write = Request[IO](Method.POST, uri"/write")
  private val directRead = Request[IO](Method.GET, uri"/read")
  private val read = directRead.putHeaders(fromProxy)

  private def replayOf(response: Response[IO]): Option[String] =
    response.headers.get(CIString("fly-replay")).map(_.head.value)

  private def closesConnection(response: Response[IO]): Boolean =
    response.headers.get(CIString("Connection")).exists(_.head.value == "close")

  private def chunked(bytes: Int): Request[IO] =
    write
      .withBodyStream(fs2.Stream.constant[IO, Byte](1).take(bytes))
      .putHeaders(Header.Raw(CIString("Transfer-Encoding"), "chunked"))

  test("a write waits for the next machine while reads are answered here"):
    withHandoff { (fake, app) =>
      for
        accepted <- app.run(handoffRequest(supervisorToken))
        _ <- fake.stopped.get.iterateUntil(identity)
        waiting <- List(write, chunked(1_000_000)).traverse(app.run(_).start)
        largeWhileWaiting <- app.run(chunked(1_000_001))
        duringRead <- app.run(read)
        repeated <- app.run(handoffRequest(supervisorToken))
        _ <- fake.serving.set(Some(nextMachine))
        waited <- waiting.traverse(_.joinWithNever)
        beforeReached <- app.run(read)
        _ <- fake.isNextReached.set(true)
        afterRead <- app.run(read).iterateUntil(replayOf(_).isDefined)
        direct <- app.run(directRead)
        small <- app.run(chunked(1_000_000))
        large <- List(chunked(1_000_001), write.withEntity(Array.fill[Byte](1_000_001)(1)))
          .traverse(app.run)
        stops <- fake.stops.get
      yield
        assertEquals(accepted.status, Status.Accepted)
        assertEquals(repeated.status, Status.Accepted)
        assertEquals(stops, 1)
        assertEquals((duringRead.status, replayOf(duringRead)), (Status.Ok, None))
        assertEquals(
          waited.map(answer => (answer.status, replayOf(answer))),
          List.fill(2)((Status.ServiceUnavailable, Some("instance=next")))
        )
        assertEquals((beforeReached.status, replayOf(beforeReached)), (Status.Ok, None))
        assertEquals((afterRead.status, replayOf(afterRead)), (Status.Ok, Some("instance=next")))
        assertEquals((direct.status, replayOf(direct)), (Status.Ok, None))
        assertEquals(replayOf(small), Some("instance=next"))
        assertEquals(
          (largeWhileWaiting :: large).map(answer =>
            (answer.status, replayOf(answer), closesConnection(answer))
          ),
          List.fill(3)((Status.ServiceUnavailable, None, true))
        )
        assert(!closesConnection(small))
    }

  test("writes follow the machine that has the lease, not the one that asked"):
    withHandoff { (fake, app) =>
      val third = machineAt("third", port"2")
      for
        _ <- app.run(handoffRequest(supervisorToken))
        _ <- fake.stopped.get.iterateUntil(identity)
        waiting <- app.run(write).start
        _ <- fake.serving.set(Some(third))
        _ <- fake.lease.set(Some(leaseOf(third)))
        waited <- waiting.joinWithNever
        _ <- fake.serving.set(Some(nextMachine))
        _ <- fake.lease.set(Some(leaseOf(nextMachine)))
        _ <- app.run(write).iterateUntil(replayOf(_).contains("instance=next"))
      yield assertEquals(replayOf(waited), Some("instance=third"))
    }

  test("no write is refused while running jobs keep the app here, and a later request moves it"):
    withHandoff { (fake, app) =>
      for
        _ <- fake.areJobsDone.set(IO.pure(false))
        _ <- app.run(handoffRequest(supervisorToken))
        written <- app.run(write)
        _ <- IO.sleep(100.millis)
        stopsWhileJobsRun <- fake.stops.get
        _ <- fake.areJobsDone.set(IO.pure(true))
        _ <- app.run(handoffRequest(supervisorToken))
        _ <- fake.stopped.get.iterateUntil(identity)
      yield
        assertEquals((written.status, replayOf(written)), (Status.Ok, None))
        assertEquals(stopsWhileJobsRun, 0)
    }

  test("a write that waited runs here to its end once this machine took the app back"):
    TestControl.executeEmbed(withHandoff { (fake, app) =>
      for
        _ <- fake.writeTime.set(10.seconds)
        _ <- app.run(handoffRequest(supervisorToken))
        _ <- (IO.sleep(1.milli) *> fake.stopped.get).iterateUntil(identity)
        waiting <- app.run(write.withEntity("a row")).start
        _ <- IO.sleep(20.seconds)
        _ <- fake.lease.set(None)
        written <- waiting.joinWithNever
        answered <- fake.answered.get
      yield
        assertEquals(answered, List("a row"))
        assertEquals((written.status, replayOf(written)), (Status.Ok, None))
    })

  test("a write that arrived before writes closed keeps its body and runs here after the return"):
    withHandoff { (fake, app) =>
      for
        jobsDone <- Deferred[IO, Unit]
        bodyArrives <- Deferred[IO, Unit]
        _ <- fake.areJobsDone.set(jobsDone.get.as(true))
        _ <- app.run(handoffRequest(supervisorToken))
        body = fs2.Stream.exec(bodyArrives.get) ++ fs2.Stream.emits("a row".getBytes)
        inFlight <- app.run(write.withBodyStream(body)).start
        large <- app.run(chunked(1_000_001))
        _ <- IO.sleep(50.millis) *> jobsDone.complete(())
        _ <- fake.stopped.get.iterateUntil(identity)
        _ <- fake.lease.set(None) *> bodyArrives.complete(())
        written <- inFlight.joinWithNever
        answered <- fake.answered.get
      yield
        assertEquals(large.status, Status.Ok)
        assertEquals((written.status, replayOf(written)), (Status.Ok, None))
        assertEquals(answered.head, "a row")
    }

  test("a write is refused while the browser still sends it again"):
    TestControl.executeEmbed(withHandoff { (fake, app) =>
      for
        _ <- app.run(handoffRequest(supervisorToken))
        _ <- (IO.sleep(1.milli) *> fake.stopped.get).iterateUntil(identity)
        (waited, refused) <- app.run(write).timed
      yield
        assertEquals(refused.status, Status.ServiceUnavailable)
        assertEquals(waited, 25.seconds)
    })

  test("reads come back here, and writes wait, when the next machine stops answering"):
    withHandoff { (fake, app) =>
      for
        _ <- fake.serving.set(Some(nextMachine)) *> fake.isNextReached.set(true)
        _ <- app.run(handoffRequest(supervisorToken))
        _ <- app.run(read).iterateUntil(replayOf(_).isDefined)
        _ <- fake.serving.set(None)
        _ <- app.run(read).iterateUntil(replayOf(_).isEmpty)
        waiting <- app.run(write).start
        _ <- fake.serving.set(Some(nextMachine))
        waited <- waiting.joinWithNever
      yield assertEquals(replayOf(waited), Some("instance=next"))
    }

  test("reads stay with the next machine while it serves the app"):
    TestControl.executeEmbed(withHandoffIn(WriterHandoff.Timing()) { (fake, handoff) =>
      val app = handoff(fake.app, logged = identity)
      for
        _ <- fake.serving.set(Some(nextMachine)) *> fake.isNextReached.set(true)
        _ <- app.run(handoffRequest(supervisorToken))
        _ <- (IO.sleep(1.milli) *> app.run(read)).iterateUntil(replayOf(_).isDefined)
        later <- (IO.sleep(10.millis) *> app.run(read)).replicateA(500)
      yield assertEquals(later.map(replayOf).distinct, List(Some("instance=next")))
    })

  test("until the proxy reaches the next machine, reads stay here and screens leave each minute"):
    TestControl.executeEmbed(withHandoffIn(WriterHandoff.Timing()) { (fake, handoff) =>
      val app = handoff(fake.app, logged = identity)
      for
        _ <- fake.serving.set(Some(nextMachine))
        _ <- app.run(handoffRequest(supervisorToken))
        _ <- (IO.sleep(1.milli) *> app.run(write)).iterateUntil(replayOf(_).isDefined)
        first <- handoff.shouldScreensReconnect.waitUntil(identity).timed.map(_._1)
        _ <- handoff.shouldScreensReconnect.waitUntil(!_)
        second <- handoff.shouldScreensReconnect.waitUntil(identity).timed.map(_._1)
        duringSecond <- app.run(read)
      yield
        assertEquals(List(first, second).map(_.toUnit(SECONDS).round), List(60L, 60L))
        assertEquals((duringSecond.status, replayOf(duringSecond)), (Status.Ok, None))
    })

  test("reads come back here when a machine without an address takes the lease"):
    withHandoff { (fake, app) =>
      for
        _ <- fake.serving.set(Some(nextMachine)) *> fake.isNextReached.set(true)
        _ <- app.run(handoffRequest(supervisorToken))
        _ <- app.run(read).iterateUntil(replayOf(_).isDefined)
        _ <- fake.lease.set(Some(leaseOf(nextMachine).copy(machine = None)))
        here <- app.run(read).iterateUntil(replayOf(_).isEmpty)
      yield assertEquals(here.status, Status.Ok)
    }

  test("the bodies of waiting writes take 32 MB at most, and make room again"):
    TestControl.executeEmbed(withHandoff { (fake, app) =>
      for
        _ <- app.run(handoffRequest(supervisorToken))
        _ <- (IO.sleep(1.milli) *> fake.stopped.get).iterateUntil(identity)
        waiting <- app.run(chunked(1)).start.replicateA(32)
        _ <- IO.sleep(1.second)
        (waited, refused) <- app.run(chunked(1)).timed
        small <- app.run(write).start
        _ <- IO.sleep(1.second) *> fake.serving.set(Some(nextMachine))
        answers <- (small :: waiting).traverse(_.joinWithNever)
        after <- app.run(chunked(1))
      yield
        assertEquals(waited, Duration.Zero)
        assertEquals((refused.status, replayOf(refused)), (Status.ServiceUnavailable, None))
        assertEquals((after :: answers).map(replayOf).distinct, List(Some("instance=next")))
    })

  test("the calls between machines are not in the request log"):
    withHandoffIn(WriterHandoff.Timing()) { (fake, handoff) =>
      for
        lines <- Ref.of[IO, List[String]](Nil)
        app = handoff(
          fake.app,
          HttpRequestLogging(HttpRequestLogging.ServerName.App, line => lines.update(line :: _))
        )
        status <- app.run(handoffRequest(supervisorToken).withMethod(Method.GET))
        afterStatus <- lines.get
        _ <- app.run(read)
        afterRead <- lines.get
      yield
        assertEquals((status.status, afterStatus), (Status.Ok, Nil))
        assertEquals(afterRead.size, 2)
    }

  test("a process that does not end soon after the signal is halted"):
    TestControl.executeEmbed(
      for
        signal <- Deferred[IO, Throwable]
        halted <- Deferred[IO, Unit]
        reason = IllegalStateException("the log moved on")
        _ <- WriterHandoff.endProcess(Some(signal), halted.complete(()).void)(reason)
        signalled <- signal.tryGet
        (waited, _) <- halted.get.timed
      yield
        assertEquals(signalled, Some(reason))
        assertEquals(waited, 5.seconds)
    )

  test("a machine that does not say its state has a reason"):
    withHandoff { (_, app) =>
      for
        port <- freePort
        address = machineAt("old", port)
        answers <- MarcelServer
          .httpServer(host"127.0.0.1", port)
          .withHttpApp(app)
          .build
          .surround(
            List(secret, Array.fill[Byte](32)(8)).traverse(OtherMachine(address, _).handoffStatus)
          )
      yield assertEquals(
        answers.map(_.leftMap(_.getMessage)),
        List(
          Right(HandoffStatus(isWriter = true, hasProxyRequests = false)),
          Left("it answered 401 to /__marcel/admin/handoff")
        )
      )
    }

  test("a machine says that it writes the app, and whether the Fly proxy reached it"):
    withHandoff { (_, app) =>
      def status(token: String): IO[String] =
        app.run(handoffRequest(token).withMethod(Method.GET)).flatMap(_.as[String])
      for
        _ <- app.run(directRead)
        before <- status(supervisorToken)
        _ <- app.run(read)
        after <- status(supervisorToken)
      yield
        assertEquals(before, """{"isWriter":true,"hasProxyRequests":false}""")
        assertEquals(after, """{"isWriter":true,"hasProxyRequests":true}""")
    }

  test("only a machine with the app's secret may ask for the app"):
    withHandoff { (fake, app) =>
      val foreign =
        JwtCodec.sign(
          Array.fill[Byte](32)(8),
          RefTo[User](AuthMiddleware.InternalAdminSubject),
          Instant.now,
          1.hour
        )
      val person = JwtCodec.sign(secret, RefTo[User]("person"), Instant.now, 1.hour)
      for
        answers <- List(foreign, person).traverse(token => app.run(handoffRequest(token)))
        stops <- fake.stops.get
      yield
        assertEquals(answers.map(_.status), List(Status.Unauthorized, Status.Unauthorized))
        assertEquals(stops, 0)
    }

  test("a machine asks the holder, but not right after it had the app itself"):
    val holder = machineAt("old", port"2")
    val older = machineAt("older", port"3")
    val lease = LeaseBody(3L, "holder", Long.MaxValue, Some(holder), previousMachine = Some(older))
    assertEquals(LeaseRequest.holderToAsk(lease, nextMachine), Some(holder))
    assertEquals(LeaseRequest.holderToAsk(lease, holder), None)
    assertEquals(LeaseRequest.holderToAsk(lease, older), None)
    assertEquals(LeaseRequest.holderToAsk(lease.copy(machine = None), nextMachine), None)

  test("a machine leaves the app to the one before it only if it had the app last itself"):
    val holder = machineAt("old", port"2")
    val older = machineAt("older", port"3")
    val lease = LeaseBody(3L, "holder", 0L, Some(holder), previousMachine = Some(older))
    assertEquals(LeaseRequest.previousMachineOf(lease, holder), Some(older))
    assertEquals(LeaseRequest.previousMachineOf(lease, nextMachine), None)
    assertEquals(LeaseRequest.previousMachineOf(lease, older), None)
    assertEquals(
      LeaseRequest.previousMachineOf(lease.copy(previousMachine = Some(holder)), holder),
      None
    )

  private final case class ReportJob(reportId: String) derives MarcelCodec

  private def requestReport(id: String): EventDraft =
    EventDraft.JobRequested(
      jobType = "ReportJob",
      payload = ReportJob(id).asJson,
      context = Nil,
      runAt = Instant.EPOCH,
      groupKey = id
    )

  /** Runs each job until `release`; `started` has the ids of those that ran. */
  private final class ReportHandler(release: CountDownLatch)
      extends SingleStepJobHandler[Any, Unit, ReportJob]("ReportJob"):
    val started = AtomicReference(Vector.empty[String])

    def handle(job: ReportJob, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      started.updateAndGet(_ :+ job.reportId): Unit
      if release.await(10L, TimeUnit.SECONDS) then Right(List(member(s"report ${job.reportId}")))
      else Left(JobError.Permanent("never released"))

  private def member(name: String): EventDraft =
    EventDraft.EntityCreated(memberDef.name, Map("name" -> Json.fromString(name)))

  private val freshDatabase: IO[Path] =
    IO.blocking(JFiles.createTempDirectory("writer-handoff-spec-").resolve("app.db"))

  private def options(
      machine: MachineAddress,
      dbPath: Path,
      s3log: S3EventLog,
      jobHandlers: List[JobHandler[?, Unit, ?]]
  ): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(()),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = io.circe.Encoder.encodeUnit,
      dbPath = dbPath,
      entities = List(memberDef),
      ports = (),
      jobHandlers = jobHandlers,
      appId = Some(uuid),
      s3EventLog = Some(s3log),
      s3LeaseConfig = Some(S3EventLogConfig(ttlMs = 1000L, renewMs = 200L)),
      machine = Some(machine),
      authConfig = AuthConfig(secret)
    )

  private final class Holder(
      val runtime: Runtime[IO, Unit, Unit, Unit],
      val app: HttpApp[IO],
      val ended: IO[Throwable]
  ):
    def ask: IO[Unit] = app.run(handoffRequest(supervisorToken)).void
    def add(name: String): IO[Response[IO]] = app.run(write.withEntity(name))

  private def holder(
      dbPath: Path,
      s3log: S3EventLog,
      machine: MachineAddress = self,
      isNextServing: IO[Boolean] = IO.pure(false),
      jobHandlers: List[JobHandler[?, Unit, ?]] = Nil,
      maxJobWait: FiniteDuration = 5.seconds
  ): Resource[IO, Holder] =
    for
      ended <- Resource.eval(Deferred[IO, Throwable])
      runtime <- Runtime.create(options(machine, dbPath, s3log, jobHandlers))
      handoff <- WriterHandoff.create(
        None,
        machine,
        WriterHandoff.Writer(
          isWriter = runtime.isQuiesced.map(!_),
          pauseJobs = runtime.pauseJobs,
          quiesce = runtime.quiesce,
          takeBack = runtime.takeBack,
          liveLease = runtime.liveLease,
          statusOf = _ => isNextServing.map(isWriter => Right(HandoffStatus(isWriter, isWriter))),
          endProcess = ended.complete(_).void
        ),
        secret,
        WriterHandoff.Timing(leaseLookEvery = 300.millis, maxJobWait)
      )
      app = HttpApp[IO](
        _.as[String]
          .flatMap(name => runtime.append(member(name)).as(Response[IO](Status.Ok)))
          .recover { case WriteRefusal(refusal) => refusal }
      )
    yield Holder(runtime, handoff(app, logged = identity), ended.get)

  /** The next machine, which `die` cuts off from S3 as a crash does. */
  private def nextRuntime(
      s3: InMemoryS3Ops,
      promotion: Promotion = Promotion.AtBoot,
      jobHandlers: List[JobHandler[?, Unit, ?]] = Nil
  ): Resource[IO, (Runtime[IO, Unit, Unit, Unit], IO[Unit])] =
    for
      isDead <- Resource.eval(Ref.of[IO, Boolean](false))
      s3log = FaultyS3Ops.over(s3)(_ =>
        isDead.get.map(
          if _ then FaultyS3Ops.Fault.Fail(FaultyS3Ops.down) else FaultyS3Ops.Fault.Pass
        )
      )
      dbPath <- Resource.eval(freshDatabase)
      runtime <- Runtime.create(
        options(nextMachine, dbPath, s3log, jobHandlers),
        promotion
      )
    yield (runtime, isDead.set(true))

  private def membersIn(s3log: S3EventLog): IO[List[String]] =
    s3log
      .readContiguousTail(uuid)
      .map(_.collect {
        case created: Event.EntityCreated if created.entity == memberDef.name =>
          created.data("name").asString.get
      })

  test("the app comes back, and the writes that wait run, when the next machine dies early"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      dbPath <- freshDatabase
      statuses <- holder(dbPath, s3log).use { old =>
        for
          before <- old.add("before")
          _ <- old.ask
          _ <- old.runtime.isQuiesced.iterateUntil(identity)
          waiting <- old.add("waited").start
          waited <- nextRuntime(s3, Promotion.OnRequest).use((_, die) =>
            die *> waiting.joinWithNever
          )
          after <- old.add("after")
        yield List(before, waited, after).map(_.status)
      }
      members <- membersIn(s3log)
    yield
      assertEquals(statuses, List.fill(3)(Status.Ok))
      assertEquals(members, List("before", "waited", "after"))

  test("the process ends, and its next boot goes on, when the next machine dies after its boot"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      dbPath <- freshDatabase
      waited <- holder(dbPath, s3log).use { old =>
        for
          _ <- old.add("before")
          _ <- old.ask
          _ <- old.runtime.isQuiesced.iterateUntil(identity)
          waiting <- old.add("waited").start
          waited <- nextRuntime(s3).use((next, die) =>
            next.append(member("from its boot")) *> die *> old.ended *> waiting.joinWithNever
          )
        yield waited
      }
      again <- holder(dbPath, s3log).use(_.add("after"))
      members <- membersIn(s3log)
    yield
      assertEquals(waited.status, Status.ServiceUnavailable)
      assertEquals(again.status, Status.Ok)
      assertEquals(members, List("before", "from its boot", "after"))

  test("the process ends, and its next boot goes on, when the next machine dies while it serves"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      dbPath <- freshDatabase
      isNextServing <- Ref.of[IO, Boolean](false)
      (moved, afterEnd) <- holder(dbPath, s3log, isNextServing = isNextServing.get).use { old =>
        old.ask *> nextRuntime(s3).use { (next, die) =>
          for
            _ <- isNextServing.set(true)
            moved <- old.add("sent on")
            _ <- next.append(member("written there"))
            _ <- isNextServing.set(false) *> die *> old.ended
            afterEnd <- old.add("too late")
          yield (moved, afterEnd)
        }
      }
      again <- holder(dbPath, s3log).use(_.add("after"))
      members <- membersIn(s3log)
    yield
      assertEquals(replayOf(moved), Some("instance=next"))
      assertEquals((afterEnd.status, replayOf(afterEnd)), (Status.ServiceUnavailable, None))
      assertEquals(again.status, Status.Ok)
      assertEquals(members, List("written there", "after"))

  test("a next machine that dies and starts again leaves the app to the old one"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      port <- freePort
      dbPath <- freshDatabase
      (waited, startingAgain) <- holder(dbPath, s3log, machineAt("old", port)).use { old =>
        MarcelServer.httpServer(host"127.0.0.1", port).withHttpApp(old.app).build.surround {
          for
            _ <- old.ask
            _ <- old.runtime.isQuiesced.iterateUntil(identity)
            waiting <- old.add("waited").start
            _ <- nextRuntime(s3, Promotion.OnRequest).use((_, die) => die)
            startingAgain <- nextRuntime(s3).use((next, _) => next.append(member("next"))).start
            waited <- waiting.joinWithNever
            _ <- old.add("after")
          yield (waited, startingAgain)
        }
      }
      _ <- startingAgain.joinWithNever
      members <- membersIn(s3log)
    yield
      assertEquals(waited.status, Status.Ok)
      assertEquals(members, List("waited", "after", "next"))

  test("a machine that starts again takes the app at once when the one before it is gone"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      dbPath <- freshDatabase
      _ <- holder(dbPath, s3log).use(_.add("first"))
      _ <- nextRuntime(s3).use((next, _) => next.append(member("second")))
      _ <- nextRuntime(s3).use((next, _) => next.append(member("third"))).timeout(10.seconds)
      members <- membersIn(s3log)
    yield assertEquals(members, List("first", "second", "third"))

  test("a machine whose log moved on leaves the lease and HEAD alone"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      dbPath <- freshDatabase
      (resumption, before, after) <- holder(dbPath, s3log).use { old =>
        val stored = List("LEASE", "HEAD")
          .traverse(name =>
            s3.list("").map(_.filter(_.endsWith(s"/$name"))).flatMap(_.traverse(s3.stored))
          )
          .map(_.flatten.flatten.map(_._2))
        for
          _ <- old.runtime.quiesce
          _ <- nextRuntime(s3).use((next, _) => next.append(member("written there")))
          before <- stored
          resumption <- old.runtime.takeBack
          after <- stored
        yield (resumption, before, after)
      }
    yield
      assertEquals(resumption, WriterResumption.LogMovedOn)
      assertEquals(before.size, 2)
      assertEquals(after, before)

  test("a machine asks for the app only once it could prepare"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      port <- freePort
      dbPath <- freshDatabase
      canPrepare <- Ref.of[IO, Boolean](false)
      failures <- Ref.of[IO, Int](0)
      faulty = FaultyS3Ops.over(s3) {
        case FaultyS3Ops.Call.Get(key) if key.contains("/seg-") =>
          canPrepare.get.ifM(
            IO.pure(FaultyS3Ops.Fault.Pass),
            failures.update(_ + 1).as(FaultyS3Ops.Fault.Fail(FaultyS3Ops.down))
          )
        case _ => IO.pure(FaultyS3Ops.Fault.Pass)
      }
      old = machineAt("old", port)
      afterFailures <- serve(Some(old), port, s3log).surround {
        val add = Resource
          .fromAutoCloseable(IO(HttpClient.newHttpClient()))
          .use(send(_, s"${old.url}/__marcel/commands/add_member", Some(addMember("m"))))
          .map(_.statusCode)
        for
          _ <- add
          starting <- Runtime
            .create(options(nextMachine, dbPath, faulty, Nil))
            .use(_.append(member("written there")))
            .start
          _ <- (IO.sleep(20.millis) *> failures.get).iterateUntil(_ >= 2)
          afterFailures <- add
          _ <- canPrepare.set(true)
          _ <- starting.joinWithNever
        yield afterFailures
      }
      members <- membersIn(s3log)
    yield
      assertEquals(afterFailures, 200)
      assertEquals(members, List("m", "m", "written there"))

  test("an app without an S3 log or with a supervisor does not start with a machine"):
    freshDatabase.flatMap { dbPath =>
      def start(s3log: Option[S3EventLog], promotion: Promotion): IO[Boolean] =
        InMemoryS3Ops.fresh.flatMap((unused, _) =>
          MarcelServer
            .run(
              options(self, dbPath, unused, Nil).copy(s3EventLog = s3log),
              fs2.io.file.Path.fromNioPath(dbPath.getParent),
              host"127.0.0.1",
              port"0",
              indexRequirement = IndexRequirement.PublishedOrSource,
              promotion = promotion,
              viewsJar = None
            )
            .use_
            .attempt
            .map(_.left.exists(_.getMessage == "machine needs an s3EventLog and Promotion.AtBoot"))
        )
      InMemoryS3Ops.fresh.flatMap((s3log, _) =>
        (start(None, Promotion.AtBoot), start(Some(s3log), Promotion.OnRequest))
          .mapN(List(_, _))
          .assertEquals(List(true, true))
      )
    }

  test("a running job finishes here, writes go on meanwhile, and the next job runs there"):
    for
      (s3log, s3) <- InMemoryS3Ops.fresh
      dbPath <- freshDatabase
      release = CountDownLatch(1)
      here = ReportHandler(release)
      there = ReportHandler(release)
      written <- holder(dbPath, s3log, jobHandlers = List(here)).use { old =>
        for
          _ <- old.runtime.append(requestReport("first"))
          _ <- IO(here.started.get).iterateUntil(_.nonEmpty)
          _ <- old.ask
          _ <- IO.sleep(50.millis)
          _ <- old.runtime.append(requestReport("second"))
          written <- old.add("meanwhile")
          _ <- IO.sleep(100.millis)
          _ <- IO(release.countDown())
          _ <- nextRuntime(s3, jobHandlers = List(there))
            .use(_ =>
              IO.sleep(20.millis).untilM_(membersIn(s3log).map(_.contains("report second")))
            )
        yield written
      }
      members <- membersIn(s3log)
    yield
      assertEquals(written.status, Status.Ok)
      assertEquals((here.started.get, there.started.get), (Vector("first"), Vector("second")))
      assertEquals(members, List("meanwhile", "report first", "report second"))

  test("a job that runs too long keeps the app here, and other jobs run again"):
    for
      (s3log, _) <- InMemoryS3Ops.fresh
      dbPath <- freshDatabase
      release = CountDownLatch(1)
      handler = ReportHandler(release)
      _ <- holder(dbPath, s3log, jobHandlers = List(handler), maxJobWait = 200.millis).use { old =>
        for
          _ <- old.runtime.append(requestReport("long"))
          _ <- IO(handler.started.get).iterateUntil(_.nonEmpty)
          _ <- old.ask
          _ <- IO.sleep(50.millis)
          _ <- old.runtime.append(requestReport("other"))
          duringHold <- IO(handler.started.get)
          _ <- IO.sleep(20.millis).untilM_(IO(handler.started.get.size == 2))
          isQuiesced <- old.runtime.isQuiesced
          _ <- IO(release.countDown())
        yield
          assertEquals(duringHold, Vector("long"))
          assertEquals(handler.started.get, Vector("long", "other"))
          assert(!isQuiesced)
      }
    yield ()
