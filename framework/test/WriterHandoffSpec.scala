package marcel.test

import cats.effect.{IO, Ref, Resource}
import cats.syntax.all.*
import com.comcast.ip4s.{Port, host}
import io.circe.syntax.*
import io.circe.{Codec, Json}
import marcel.auth.{AuthConfig, AuthMiddleware, JwtCodec}
import marcel.boot.*
import marcel.core.*
import marcel.effects.{Clock, CommandPortRegistry}
import marcel.entity.*
import marcel.handlers.*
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
import java.nio.file.Files as JFiles
import java.time.Instant
import java.util.concurrent.{CompletableFuture, CompletionStage}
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

  // The servers must know their ports before they start.
  private val freePort: IO[Port] = IO.blocking {
    val socket = ServerSocket(0)
    try Port.fromInt(socket.getLocalPort).get
    finally socket.close()
  }

  private def serve(
      machine: MachineAddress,
      port: Port,
      s3log: S3EventLog
  ): Resource[IO, Unit] =
    for
      dir <- Resource.eval(IO.blocking(JFiles.createTempDirectory("writer-handoff-spec-")))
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
          appId = Some(uuid),
          s3EventLog = Some(s3log),
          machine = Some(machine),
          authConfig = AuthConfig(secret)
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
      command: Option[String]
  ): IO[HttpResponse[String]] =
    IO.interruptible {
      val request =
        HttpRequest.newBuilder(URI.create(url)).header("Content-Type", "application/json")
      command.foreach(body => request.POST(HttpRequest.BodyPublishers.ofString(body)))
      client.send(request.build(), HttpResponse.BodyHandlers.ofString())
    }

  private def addMember(name: String): String =
    CommandRequest(
      args = Json.obj("name" -> name.asJson),
      clientReqId = ClientReqId.fresh().value
    ).asJson.noSpaces

  /** Sends to `first`, and again to the machine it names, as the Fly proxy does. */
  private def throughProxy(
      client: HttpClient,
      first: MachineAddress,
      machines: List[MachineAddress],
      path: String,
      command: Option[String]
  ): IO[Int] =
    send(client, first.url + path, command).flatMap { answer =>
      val replay = answer.headers.firstValue("fly-replay")
      if replay.isEmpty then IO.pure(answer.statusCode)
      else
        val id = replay.get.stripPrefix("instance=")
        val machine = machines.find(_.flyMachineId == id).getOrElse(fail(s"no machine $id"))
        send(client, machine.url + path, command).map(_.statusCode)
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
      old = MachineAddress("old", s"http://127.0.0.1:$oldPort")
      next = MachineAddress("next", s"http://127.0.0.1:$nextPort")
      path = "/__marcel/commands/add_member"
      written <- Ref.of[IO, Vector[String]](Vector.empty)
      refused <- Ref.of[IO, Vector[Int]](Vector.empty)
      _ <- serve(old, oldPort, s3log).surround {
        val client = HttpClient.newHttpClient()
        def request(path: String, command: Option[String]): IO[Int] =
          throughProxy(client, old, List(old, next), path, command)
        def write(number: Int): IO[Unit] =
          request(path, Some(addMember(s"m$number"))).flatMap(status =>
            if status == 200 then written.update(_ :+ s"m$number")
            else refused.update(_ :+ status)
          )
        def writeFrom(number: Int): IO[Nothing] =
          write(number) >> IO.sleep(5.millis) >> writeFrom(number + 1)
        val read = request("/__marcel/auth/config", None).flatMap(status =>
          IO.whenA(status != 200)(refused.update(_ :+ status))
        )
        write(0) *> closedSocket(client, old).flatMap { socketClosed =>
          serve(next, nextPort, s3log).surround(
            (writeFrom(1).background, (read >> IO.sleep(5.millis)).foreverM.background).tupled
              .surround(socketClosed.timeout(10.seconds) *> IO.sleep(300.millis))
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
      // The last write can be cut off after its commit.
      assertEquals(logged.take(names.size).toVector, names)
      assertEquals(logged.distinct, logged)

  private val nextMachine = MachineAddress("next", "http://127.0.0.1:1")

  private def handoffRequest(token: String): Request[IO] =
    Request[IO](Method.POST, uri"/__marcel/admin/handoff")
      .withEntity(nextMachine.asJson.noSpaces)
      .putHeaders(Header.Raw(CIString("Authorization"), s"Bearer $token"))

  private val supervisorToken: String =
    JwtCodec.sign(secret, RefTo[User](AuthMiddleware.InternalAdminSubject), Instant.now, 1.hour)

  /** An app that refuses writes while its writer is stopped, and what the handoff did to it. */
  private final class FakeWriter(
      val stopped: Ref[IO, Boolean],
      val stops: Ref[IO, Int],
      val nextServes: Ref[IO, Boolean],
      val leaseIsFree: Ref[IO, Boolean],
      val bodies: Ref[IO, List[String]]
  ):
    val writer: WriterHandoff.Writer = WriterHandoff.Writer(
      quiesce = stops.update(_ + 1) *> stopped.set(true),
      unquiesce = stopped.set(false).as(true),
      isLeaseFree = leaseIsFree.get,
      isOtherWriter = _ => nextServes.get
    )
    val app: HttpApp[IO] = HttpApp(request =>
      if request.method == Method.GET then IO.pure(Response[IO](Status.Ok))
      else
        request.as[String].flatMap(body => bodies.update(body :: _)) *>
          stopped.get.map(if _ then WriteRefusal.reloading else Response[IO](Status.Ok))
    )

  private def withHandoff[A](
      use: (FakeWriter, HttpApp[IO]) => IO[A]
  ): IO[A] =
    (
      Ref.of[IO, Boolean](false),
      Ref.of[IO, Int](0),
      Ref.of[IO, Boolean](false),
      Ref.of[IO, Boolean](false),
      Ref.of[IO, List[String]](Nil)
    ).mapN(FakeWriter(_, _, _, _, _))
      .flatMap(fake =>
        WriterHandoff
          .create(None, fake.writer, secret, leaseLookEvery = 20.millis)
          .use(handoff => use(fake, handoff(fake.app)))
      )

  private val write = Request[IO](Method.POST, uri"/write")
  private val read = Request[IO](Method.GET, uri"/read")

  private def replayOf(response: Response[IO]): Option[String] =
    response.headers.get(CIString("fly-replay")).map(_.head.value)

  test("a write waits for the next machine while reads are answered here"):
    withHandoff { (fake, app) =>
      for
        accepted <- app.run(handoffRequest(supervisorToken))
        _ <- fake.stopped.get.iterateUntil(identity)
        waiting <- app.run(write).start
        duringRead <- app.run(read)
        repeated <- app.run(handoffRequest(supervisorToken))
        _ <- fake.nextServes.set(true)
        waited <- waiting.joinWithNever
        afterRead <- app.run(read)
        large <- app.run(write.withEntity(Array.fill[Byte](1_000_001)(1)))
        stops <- fake.stops.get
      yield
        assertEquals(accepted.status, Status.Accepted)
        assertEquals(repeated.status, Status.Accepted)
        assertEquals(stops, 1)
        assertEquals((duringRead.status, replayOf(duringRead)), (Status.Ok, None))
        assertEquals(replayOf(waited), Some("instance=next"))
        assertEquals(replayOf(afterRead), Some("instance=next"))
        assertEquals((large.status, replayOf(large)), (Status.ServiceUnavailable, None))
    }

  test("the waiting writes run here once the next machine lost its lease"):
    withHandoff { (fake, app) =>
      for
        _ <- app.run(handoffRequest(supervisorToken))
        _ <- fake.stopped.get.iterateUntil(identity)
        _ <- IO.sleep(100.millis)
        stoppedWhileLeaseIsHeld <- fake.stopped.get
        waiting <- app.run(write.withEntity("a row")).start
        _ <- IO.sleep(50.millis)
        _ <- fake.leaseIsFree.set(true)
        written <- waiting.joinWithNever
        bodies <- fake.bodies.get
      yield
        assert(stoppedWhileLeaseIsHeld)
        assertEquals(bodies, List("a row", "a row"))
        assertEquals((written.status, replayOf(written)), (Status.Ok, None))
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

  test("a machine asks the holder, but not after it handed the app over itself"):
    val holder = MachineAddress("old", "http://old")
    val lease =
      LeaseBody(3L, "holder", Long.MaxValue, Some(holder), previousMachine = Some("older"))
    assertEquals(OtherMachine.toAsk(lease, nextMachine), Some(holder))
    assertEquals(OtherMachine.toAsk(lease, holder), None)
    assertEquals(OtherMachine.toAsk(lease, MachineAddress("older", "http://older")), None)
    assertEquals(OtherMachine.toAsk(lease.copy(machine = None), nextMachine), None)
