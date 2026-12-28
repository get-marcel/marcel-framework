package marcel.test

import cats.effect.{IO, Resource}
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
import marcel.jobs.{JobCtx, JobError, JobWorker, SingleStepJobHandler, TrackedJob}
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.ShipQueue
import marcel.server.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.circeEntityDecoder
import org.http4s.headers.Authorization
import org.http4s.implicits.*
import org.http4s.server.websocket.WebSocketBuilder2

import java.nio.file.Files as JFiles
import java.time.Instant
import java.util.concurrent.atomic.{AtomicLong, AtomicReference}
import scala.concurrent.duration.*

/** Until its upload completes, a commit is visible only to the writer. */
class ConfirmedReadsSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  test("a new password logs in only after its commit is confirmed"):
    val email = AppAccessFixtures.stewardEmail
    val identity = ExternalIdentity("google", "steward-subject")
    for
      shipper <- HeldShipper.create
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
      shipper <- HeldShipper.create
      observed <- AccessRoutesStand
        .resource(AppAccessFixtures.openSignUpAccess, shipper = Some(shipper))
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
            startSecond = change(session, "third-password-3").start <* shipper.awaitQueued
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

  private final class Remind(seenNotes: Int => Unit = _ => ())
      extends SingleStepJobHandler[Any, Unit, RemindJob]("RemindJob"):
    def handle(job: RemindJob, ctx: JobCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      seenNotes(noteCount(db.rawDb))
      Right(Nil)

  private val secret = Array.fill[Byte](32)(7)

  private def noteOptions(
      shipper: HeldShipper,
      maxInflight: Int = ShipQueue.DefaultMaxInflight
  ): Resource[IO, RuntimeOptions[Unit, Unit, Unit]] =
    Resource
      .eval(IO(JFiles.createTempFile("confirmed-reads-", ".db")))
      .map(path =>
        shipper.holding(
          RuntimeOptions[Unit, Unit, Unit](
            appPublicUrl = AppPublicUrl.forScenarios,
            dbPath = path,
            entities = List(note),
            queries = List(CountNotes),
            commandPorts = CommandPortRegistry(()),
            ports = (),
            readPolicy = ReadPolicy.unsafeUnfiltered,
            authContextEncoder = Encoder.encodeUnit,
            jobHandlers = List(Remind()),
            startJobWorker = false,
            adminJobsEnabled = true,
            shipQueueMaxInflight = maxInflight
          )
        )
      )

  private def noteApp(
      shipper: HeldShipper
  ): Resource[IO, (Runtime[IO, Unit, Unit, Unit], HttpApp[IO])] =
    for
      options <- noteOptions(shipper)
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
      shipper <- HeldShipper.create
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

  private final case class QueuedJob(
      shipper: HeldShipper,
      seenNotes: IO[List[Int]],
      ticking: IO[Option[RefTo[TrackedJob]]],
      endLease: IO[Unit],
      recover: IO[Option[RefTo[TrackedJob]]]
  )

  /** Queues a claimed job's handler behind a note's open upload. */
  private def withQueuedJob[A](
      maxInflight: Int = ShipQueue.DefaultMaxInflight
  )(test: QueuedJob => IO[A]): IO[A] =
    val seen = AtomicReference(List.empty[Int])
    val elapsedMs = AtomicLong(0L)
    HeldShipper.create.flatMap { shipper =>
      noteOptions(shipper, maxInflight).flatMap(Runtime.create(_)).use { runtime =>
        def worker(hooks: JobWorker.Hooks) = new JobWorker[Unit](
          runtime = runtime,
          handlers = Map("RemindJob" -> Remind(count => seen.updateAndGet(_ :+ count): Unit)),
          ports = (),
          clock = WallClock.now.map(_.plusMillis(elapsedMs.get)),
          hooks = hooks
        )
        val addNote = runtime.append(
          EventDraft.EntityCreated(note.name, Map("text" -> "hello".asJson))
        )
        for
          _ <- runtime.append(
            EventDraft.JobRequested(
              jobType = "RemindJob",
              payload = RemindJob().asJson,
              context = Nil,
              runAt = Instant.EPOCH,
              groupKey = "remind"
            )
          )
          ticking <- worker(
            JobWorker.Hooks.noop.copy(beforeHandlerSnapshot = shipper.pend(addNote).void)
          ).tick.start
          _ <- shipper.awaitQueued
          result <- test(
            QueuedJob(
              shipper,
              IO(seen.get),
              ticking.joinWithNever,
              endLease = IO(elapsedMs.set(JobWorker.DefaultLeaseMs)),
              recover = worker(JobWorker.Hooks.noop).tick
            )
          )
        yield result
      }
    }

  List(1, 4).foreach { maxInflight =>
    test(s"a job's handler runs only on confirmed commits, with $maxInflight in flight"):
      withQueuedJob(maxInflight) { queued =>
        for
          whilePending <- queued.seenNotes
          _ <- queued.shipper.release
          _ <- queued.ticking
          confirmed <- queued.seenNotes
        yield assertEquals((whilePending, confirmed), (Nil, List(1)))
      }
  }

  test("a job's handler never runs on a commit whose upload failed"):
    val refused = RuntimeException("S3 refused the upload")
    withQueuedJob() { queued =>
      for
        _ <- queued.shipper.fail(refused)
        ticked <- queued.ticking.attempt
        seen <- queued.seenNotes
      yield
        assertEquals(ticked.left.map(_.getCause), Left(refused))
        assertEquals(seen, Nil)
    }

  test("a job whose lease ends while it waits runs only once, in its next attempt"):
    withQueuedJob() { queued =>
      for
        _ <- queued.endLease
        _ <- queued.shipper.release
        _ <- queued.ticking
        lapsed <- queued.seenNotes
        recovered <- queued.recover
        seen <- queued.seenNotes
      yield
        assertEquals(lapsed, Nil)
        assert(recovered.isDefined)
        assertEquals(seen, List(1))
    }
