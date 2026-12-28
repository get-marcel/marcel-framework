package marcel.test

import cats.effect.{Deferred, IO, Ref, Resource}
import io.circe.syntax.*
import io.circe.{Codec, Encoder, Json}
import marcel.appaccess.DeclaredAccess
import marcel.auth.{AuthConfig, AuthMiddleware, ExternalIdentity, JwtCodec, Password}
import marcel.boot.*
import marcel.core.*
import marcel.codec.*
import marcel.effects.{CommandPortRegistry, IdempotentWriteEffect}
import marcel.entity.User
import marcel.handlers.*
import marcel.jobs.{JobCtx, JobError, SingleStepJobHandler}
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.Shipper
import marcel.server.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.circeEntityDecoder
import org.http4s.headers.Authorization
import org.http4s.implicits.*
import org.http4s.server.websocket.WebSocketBuilder2

import java.nio.file.Files as JFiles
import java.time.Instant
import scala.concurrent.duration.*

/** Until its upload completes, a commit is visible only to the writer. */
class ConfirmedReadsSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private final class HeldShipper(
      isHolding: Ref[IO, Boolean],
      reached: Deferred[IO, Unit],
      released: Deferred[IO, Unit]
  ) extends Shipper:
    def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
      isHolding.get.flatMap(IO.whenA(_)(reached.complete(()) *> released.get))

    def during[W, P](write: IO[W])(whilePending: IO[P]): IO[(W, P)] =
      isHolding.set(true) *> write.background.use { written =>
        for
          _ <- IO.race(written.flatMap(_.embedError), reached.get)
          pending <- whilePending
          _ <- released.complete(())
          result <- written.flatMap(_.embedError)
        yield (result, pending)
      }

    def around[A](write: IO[Any])(read: IO[A]): IO[(A, A)] =
      during(write)(read).flatMap((_, pending) => read.map(pending -> _))

  private val heldShipper: IO[HeldShipper] =
    for
      isHolding <- Ref.of[IO, Boolean](false)
      reached <- Deferred[IO, Unit]
      released <- Deferred[IO, Unit]
    yield HeldShipper(isHolding, reached, released)

  test("a new password logs in only after its commit is confirmed"):
    val email = AppAccessFixtures.stewardEmail
    val identity = ExternalIdentity("google", "steward-subject")
    for
      shipper <- heldShipper
      statuses <- AccessRoutesStand
        .resource(AppAccessFixtures.openSignUpAccess, shipper = Some(shipper))
        .use { stand =>
          def loginStatuses =
            for
              withOld <- stand.passwordLogin(email, "old-password-1")
              withNew <- stand.passwordLogin(email, "new-password-2")
            yield (withOld.status, withNew.status)
          for
            _ <- stand.seedCredential(email, Password.hashUnsafe("old-password-1"), identity)
            session <- stand.sessionOf(email)
            change = stand
              .post(
                uri"/__marcel/auth/change-password",
                Json.obj(
                  "currentPassword" -> "old-password-1".asJson,
                  "newPassword" -> "new-password-2".asJson
                ),
                Some(session)
              )
            observed <- shipper.around(change)(loginStatuses)
          yield observed
        }
    yield assertEquals(
      statuses,
      ((Status.Ok, Status.Unauthorized), (Status.Unauthorized, Status.Ok))
    )

  test("a password change that verified a replaced password is refused"):
    val email = AppAccessFixtures.stewardEmail
    val identity = ExternalIdentity("google", "steward-subject")
    for
      shipper <- heldShipper
      isFirstPending <- Ref.of[IO, Boolean](false)
      secondVerified <- Deferred[IO, Unit]
      observed <- AccessRoutesStand
        .resource(
          AppAccessFixtures.openSignUpAccess,
          shipper = Some(shipper),
          beforeShipQueueAdmission =
            isFirstPending.get.flatMap(IO.whenA(_)(secondVerified.complete(()).void))
        )
        .use { stand =>
          def change(session: ResponseCookie, newPassword: String): IO[(Status, Json)] =
            stand
              .post(
                uri"/__marcel/auth/change-password",
                Json.obj(
                  "currentPassword" -> "old-password-1".asJson,
                  "newPassword" -> newPassword.asJson
                ),
                Some(session)
              )
              .flatMap(response => response.as[Json].map(response.status -> _))
          for
            _ <- stand.seedCredential(email, Password.hashUnsafe("old-password-1"), identity)
            session <- stand.sessionOf(email)
            startSecond = isFirstPending.set(true) *>
              change(session, "third-password-3").start <* secondVerified.get
            (first, secondRunning) <- shipper.during(change(session, "new-password-2"))(startSecond)
            second <- secondRunning.joinWithNever
            withFirst <- stand.passwordLogin(email, "new-password-2")
            withSecond <- stand.passwordLogin(email, "third-password-3")
          yield (first, second, withFirst.status, withSecond.status)
        }
    yield assertEquals(
      observed,
      (
        (Status.Ok, Json.obj("ok" -> true.asJson)),
        (Status.Unauthorized, Json.obj("error" -> "INVALID_CREDENTIALS".asJson)),
        Status.Ok,
        Status.Unauthorized
      )
    )

  private val note = EntityDef[Json](
    name = EntityName("note"),
    fields = Map("text" -> FieldDef.Str(required = true))
  )

  final case class CountArgs() derives Codec.AsObject

  private object CountNotesSpec extends QuerySpec[Any, Unit, CountArgs, Unit, Int]:
    override val name: QueryName = QueryName("count_notes")
    def access: AccessRule[Any, Unit, CountArgs, Unit] = AccessRule.public[Any, CountArgs]

  private object CountNotes
      extends ServerQueryHandler[Any, Unit, Any, CountArgs, Unit, Int](CountNotesSpec):
    def run(args: CountArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, Int] = Right(noteCount(db.rawDb))

  private def noteCount(rows: RawDb): Int = rows.get(note.name).fold(0)(_.size)

  final case class RemindJob() derives MarcelCodec

  private object Remind extends SingleStepJobHandler[Any, Unit, RemindJob]("RemindJob"):
    def handle(job: RemindJob, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] = Right(Nil)

  private val secret = Array.fill[Byte](32)(7)

  private def noteApp(
      shipper: Shipper
  ): Resource[IO, (Runtime[IO, Unit, Unit, Unit], HttpApp[IO])] =
    for
      path <- Resource.eval(IO(JFiles.createTempFile("confirmed-reads-", ".db")))
      options = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        dbPath = path,
        entities = List(note),
        queries = List(CountNotes),
        commandPorts = CommandPortRegistry(()),
        ports = (),
        readPolicy = ReadPolicy.unsafeUnfiltered,
        authContextEncoder = Encoder.encodeUnit,
        jobHandlers = List(Remind),
        startJobWorker = false,
        adminJobsEnabled = true,
        shipperOverride = Some(shipper)
      )
      runtime <- Runtime.create(options)
      webDir <- Resource.eval(IO(JFiles.createTempDirectory("confirmed-reads-web-")))
      sockets <- Resource.eval(WebSocketBuilder2[IO])
    yield
      val routes = MarcelServer.routes(
        runtime,
        MarcelServer.schemaDoc(options),
        options.readPolicy,
        Encoder.encodeUnit,
        Runtime.entityDefsByName(options.entities),
        access = DeclaredAccess.inviteOnly,
        scopeRegistry = ScopeRegistry.empty,
        adminJobsEnabled = true,
        webDir = fs2.io.file.Path.fromNioPath(webDir),
        ws = sockets,
        servedIndex = TestServedIndex.of(webDir)
      )
      (runtime, AuthMiddleware(AuthConfig(secret = secret), runtime.currentDb)(routes).orNotFound)

  private final case class Observed(
      query: Either[List[OperationError], Json],
      entityRows: Int,
      adminJobs: Int,
      hasNextWake: Boolean,
      eventCount: Long,
      currentDb: Int,
      stateAtEnd: Int
  )

  private def observe(runtime: Runtime[IO, Unit, Unit, Unit], app: HttpApp[IO]): IO[Observed] =
    val token = JwtCodec.sign(
      secret,
      RefTo[User](AuthMiddleware.InternalAdminSubject),
      Instant.now(),
      1.hour
    )
    def get(path: Uri): IO[Json] =
      app
        .run(
          Request[IO](Method.GET, path)
            .putHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, token)))
        )
        .flatMap(_.as[Json])
    for
      query <- runtime.invokeQueryByName(CountNotesSpec.name, CountArgs().asJson)
      rows <- get(uri"/__marcel/db/note")
      jobs <- get(uri"/__marcel/admin/jobs")
      wake <- get(uri"/__marcel/admin/next-wake")
      stats <- get(uri"/__marcel/admin/stats")
      current <- runtime.currentDb
      atEnd <- runtime.stateAt(EventId("ffffffff-ffff-7fff-bfff-ffffffffffff"))
    yield Observed(
      query,
      rows.asObject.fold(-1)(_.size),
      jobs.hcursor.downField("jobs").values.fold(-1)(_.size),
      wake.hcursor.get[Option[Long]]("nextWakeAt").toOption.flatten.isDefined,
      stats.hcursor.get[Long]("eventCount").getOrElse(-1L),
      noteCount(current.rawDb),
      noteCount(atEnd)
    )

  test("queries, data routes and admin screens show a commit only after it is confirmed"):
    val drafts = List(
      EventDraft.EntityCreated(note.name, Map("text" -> "hello".asJson)),
      EventDraft.JobRequested(
        jobType = "RemindJob",
        payload = RemindJob().asJson,
        context = Nil,
        runAt = Instant.parse("2100-01-01T00:00:00Z"),
        groupKey = "remind"
      )
    )
    for
      shipper <- heldShipper
      observed <- noteApp(shipper).use((runtime, app) =>
        shipper.around(runtime.appendBatch(drafts))(
          observe(runtime, app).product(runtime.writerDb.map(db => noteCount(db.rawDb)))
        )
      )
    yield assertEquals(
      observed,
      (
        (Observed(Right(0.asJson), 0, 0, hasNextWake = false, 0, 0, 0), 1),
        (Observed(Right(1.asJson), 1, 1, hasNextWake = true, 2, 1, 1), 1)
      )
    )
