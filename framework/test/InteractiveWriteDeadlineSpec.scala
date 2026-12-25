package marcel.test

import cats.effect.testkit.TestControl
import cats.effect.{IO, Ref, Resource}
import io.circe.syntax.*
import io.circe.{Codec, Encoder, Json}
import marcel.boot.*
import marcel.core.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.*
import marcel.schema.*
import marcel.server.*
import marcel.appaccess.DeclaredAccess
import marcel.transport.CommandRequest
import marcel.effects.{Clock, CommandPortRegistry}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.{circeEntityDecoder, circeEntityEncoder}
import org.http4s.implicits.*
import org.http4s.server.websocket.WebSocketBuilder2

import java.nio.file.Files as JFiles
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}
import scala.concurrent.duration.*

import FaultyS3Ops.{Call, Fault}

class InteractiveWriteDeadlineSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val uuid = "44444444-4444-4444-4444-444444444444"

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

  private final class AddMemberHandler
      extends CommandHandler[Any, Unit, Any, AddMemberArgs, Unit](AddMemberSpec):
    val runs = new AtomicInteger(0)
    def handle(args: AddMemberArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val _ = runs.incrementAndGet()
      Right(
        List(EventDraft.EntityCreated(memberDef.name, Map("name" -> Json.fromString(args.name))))
      )

  private val schema = SchemaDoc(
    entities = List(SchemaEntityDoc.fromEntityDef(memberDef, Version(1))),
    commands = List(SchemaCommandDoc(AddMemberSpec.name.value)),
    secrets = Nil,
    crons = Nil,
    queries = Nil
  )

  private val appDefs: Map[EntityName, EntityDef[?]] =
    (Runtime.systemEntities ++ List(memberDef)).map(e => e.name -> e).toMap

  private final case class Fixture(
      canonical: S3EventLog,
      s3: InMemoryS3Ops,
      faulty: S3EventLog,
      faults: Ref[IO, Call => IO[Fault]]
  ):
    def failSegments: IO[Unit] =
      faults.set(call =>
        IO.pure(if call.isSegment then Fault.Fail(FaultyS3Ops.down) else Fault.Pass)
      )
    def heal: IO[Unit] = faults.set(_ => IO.pure(Fault.Pass))

    def segmentCount: IO[Int] = s3.list("").map(_.count(_.contains("/seg-")))

    def members: IO[List[String]] =
      canonical
        .readContiguousTail(uuid)
        .map(_.collect {
          case created: Event.EntityCreated if created.entity == memberDef.name =>
            created.data("name").asString.getOrElse("")
        })

  private def newFixture: IO[Fixture] =
    for
      (canonical, s3) <- InMemoryS3Ops.fresh
      faults <- Ref.of[IO, Call => IO[Fault]](_ => IO.pure(Fault.Pass))
      faulty = FaultyS3Ops.over(s3)(call => faults.get.flatMap(_(call)))
    yield Fixture(canonical, s3, faulty, faults)

  private def commandRoute(
      fixture: Fixture,
      handler: AddMemberHandler,
      beforeShipQueueHandoff: IO[Unit] = IO.unit,
      beforeRequests: Runtime[IO, Unit, Unit, Unit] => IO[Unit] = _ => IO.unit
  ): Resource[IO, String => IO[(Status, Json, FiniteDuration)]] =
    for
      path <- Resource.eval(IO(JFiles.createTempFile("interactive-write-", ".db")))
      runtime <- Runtime.create(
        RuntimeOptions[Unit, Unit, Unit](
          appPublicUrl = AppPublicUrl.forScenarios,
          commandPorts = CommandPortRegistry(()),
          readPolicy = ReadPolicy.unsafeUnfiltered,
          authContextEncoder = Encoder.encodeUnit,
          dbPath = path,
          entities = List(memberDef),
          ports = (),
          handlers = List(handler),
          appId = Some(uuid),
          s3EventLog = Some(fixture.faulty),
          s3LeaseConfig = Some(S3EventLogConfig()),
          beforeShipQueueHandoff = beforeShipQueueHandoff
        )
      )
      _ <- Resource.eval(beforeRequests(runtime))
      webDir <- Resource.eval(IO(JFiles.createTempDirectory("interactive-write-web-")))
      ws <- Resource.eval(WebSocketBuilder2[IO])
    yield
      val app = MarcelServer
        .routes(
          runtime,
          schema,
          ReadPolicy.unsafeUnfiltered,
          Encoder.encodeUnit,
          appDefs,
          access = DeclaredAccess.inviteOnly,
          scopeRegistry = ScopeRegistry.empty,
          adminJobsEnabled = false,
          webDir = fs2.io.file.Path.fromNioPath(webDir),
          ws = ws,
          servedIndex = TestServedIndex.of(webDir)
        )
        .orNotFound
      clientReqId =>
        val request = Request[IO](Method.POST, uri"/__marcel/commands/add_member").withEntity(
          CommandRequest(AddMemberArgs("A").asJson, clientReqId = clientReqId).asJson
        )
        for
          startedAt <- IO.monotonic
          response <- app.run(request)
          body <- response.as[Json]
          answeredAt <- IO.monotonic
        yield (response.status, body, answeredAt - startedAt)

  private def answer(status: Status, body: Json, wait: FiniteDuration) =
    (status, body.hcursor.get[String]("error").toOption, wait)

  private val outcomeUnknownAtDeadline =
    (Status.GatewayTimeout, Some("OUTCOME_UNKNOWN"), 30.seconds)

  private def armedOnce(effect: IO[Unit]): IO[Unit] =
    val isArmed = AtomicBoolean(true)
    IO.defer(IO.whenA(isArmed.getAndSet(false))(effect))

  test("a command held by S3 past the deadline answers unknown, and a resend lands on it"):
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        handler = AddMemberHandler()
        outcome <- commandRoute(fixture, handler).use { post =>
          for
            _ <- fixture.failSegments
            first <- post("request-a")
            resent <- post("request-a")
            _ <- fixture.heal
            _ <- IO.sleep(10.seconds)
            settled <- post("request-a")
          yield (answer.tupled(first), answer.tupled(resent), settled._1, handler.runs.get)
        }
        members <- fixture.members
        segments <- fixture.segmentCount
      yield assertEquals(
        (outcome, members, segments),
        (
          (outcomeUnknownAtDeadline, outcomeUnknownAtDeadline, Status.Ok, 1),
          List("A"),
          1
        )
      )
    )

  test("a command whose handoff outlasts the deadline answers at it, and a resend lands on it"):
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        handler = AddMemberHandler()
        outcome <- commandRoute(
          fixture,
          handler,
          beforeShipQueueHandoff = armedOnce(IO.sleep(60.seconds))
        ).use { post =>
          for
            stalled <- post("request-a")
            _ <- IO.sleep(40.seconds)
            resent <- post("request-a")
          yield (answer.tupled(stalled), resent._1, handler.runs.get)
        }
        members <- fixture.members
        segments <- fixture.segmentCount
      yield assertEquals(
        (outcome, members, segments),
        ((outcomeUnknownAtDeadline, Status.Ok, 1), List("A"), 1)
      )
    )

  test("a command refused before the deadline keeps its own answer"):
    TestControl.executeEmbed(
      for
        fixture <- newFixture
        handler = AddMemberHandler()
        refused <- commandRoute(fixture, handler, beforeRequests = _.quiesce).use(_("request-a"))
      yield assertEquals(
        (answer.tupled(refused), handler.runs.get),
        ((Status.ServiceUnavailable, Some("RELOADING"), Duration.Zero), 0)
      )
    )

  test("a sign-up whose handoff outlasts the deadline answers unknown at it"):
    TestControl.executeEmbed(
      for
        isStalling <- Ref.of[IO, Boolean](false)
        stall = isStalling.get.flatMap(IO.whenA(_)(IO.sleep(60.seconds)))
        outcome <- AccessRoutesStand
          .resource(AppAccessFixtures.openSignUpAccess, beforeShipQueueHandoff = stall)
          .use { stand =>
            isStalling.set(true) *>
              stand
                .post(
                  uri"/__marcel/auth/register",
                  Json
                    .obj("email" -> "ana@example.com".asJson, "password" -> "hunter2hunter2".asJson)
                )
                .flatMap(response => response.as[Json].map((response.status, _)))
                .timed
          }
      yield
        val (waited, (status, body)) = outcome
        assertEquals(answer(status, body, waited), outcomeUnknownAtDeadline)
    )
