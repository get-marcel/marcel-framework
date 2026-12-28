package marcel.test

import cats.effect.{Deferred, FiberIO, IO, Ref as CatsRef}
import cats.syntax.all.*
import io.circe.{Codec, Json}
import marcel.async.JobPrincipal
import marcel.boot.*
import marcel.core.*
import marcel.entity.*
import marcel.effects.{Clock, CommandPortRegistry}
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.{EventStore, Shipper}
import marcel.server.*
import marcel.webhooks.*
import munit.CatsEffectSuite

import java.nio.file.{Files as JFiles, Path}
import java.time.Instant
import scala.concurrent.duration.*

/** A command may read a commit that S3 has not confirmed, but nobody is answered from it before S3
  * confirms it.
  */
class UnconfirmedCommandsSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val seats = 2
  private val soldOut = OperationError.defect(DefectCode.HandlerThrew, "sold out")

  private val booking = EntityDef[Json](
    name = EntityName("booking"),
    fields = Map(
      "person" -> FieldDef.Str(required = true),
      "photo" -> FieldDef.File(required = false)
    ),
    uniqueness = List(UniqueKey(List("person")))
  )

  private def bookings(rows: RawDb): Int = rows.get(booking.name).fold(0)(_.size)

  final case class BookArgs(person: String) derives Codec.AsObject

  private object BookSpec extends CommandSpec[Any, Unit, BookArgs, Unit]:
    override val name: CommandName = CommandName("book")
    def access: AccessRule[Any, Unit, BookArgs, Unit] = AccessRule.public[Any, BookArgs]
    def validate(args: BookArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: BookArgs, db: TypedDb[Any]) = Nil

  private object Book extends CommandHandler[Any, Unit, Any, BookArgs, Unit](BookSpec):
    def handle(args: BookArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      if bookings(db.rawDb) >= seats then Left(soldOut)
      else
        Right(
          List(
            EventDraft.EntityCreated(booking.name, Map("person" -> Json.fromString(args.person)))
          )
        )

  private abstract class Checking(commandName: String)
      extends CommandHandler[Any, Unit, Any, BookArgs, Unit](
        new CommandSpec[Any, Unit, BookArgs, Unit]:
          override val name: CommandName = CommandName(commandName)
          def access: AccessRule[Any, Unit, BookArgs, Unit] = AccessRule.public[Any, BookArgs]
          def validate(args: BookArgs, db: TypedDb[Any], clock: Clock) = Nil
          def optimisticHint(args: BookArgs, db: TypedDb[Any]) = Nil
      )

  private object FragileCommand extends Checking("fragile"):
    def handle(args: BookArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] = throwOnceBooked(db)

  /** Uploads once a booking exists; the app has no file storage. */
  private object BookWithPhoto extends Checking("bookWithPhoto"):
    def handle(args: BookArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      if bookings(db.rawDb) == 0 then Right(Nil)
      else
        val photo = StoredFileRef.upload(FileContent("a.png", Some("image/png"), Vector[Byte](1)))
        val data = Map(
          "person" -> Json.fromString(args.person),
          "photo" -> Json.fromString(StoredFileRef.keyOf(photo.file))
        )
        Right(List(photo.draft, EventDraft.EntityCreated(booking.name, data)))

  private def throwOnceBooked(db: TypedDb[Any]): Either[OperationError, List[EventDraft]] =
    if bookings(db.rawDb) > 0 then throw new IllegalStateException("saw a booking")
    Right(Nil)

  /** Throws once a booking exists, so its refusal leaves no event. */
  private object Fragile extends WebhookHandler[Any, Any]("fragile"):
    def verify: WebhookVerifier = WebhookVerifier.none
    def handle(req: WebhookRequest, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] = throwOnceBooked(db)

  private final case class Stand(
      runtime: Runtime[IO, Unit, Unit, Unit],
      path: Path,
      endUpload: Either[Throwable, Unit] => IO[Unit],
      segments: IO[List[List[String]]]
  ):
    def book(person: String): IO[Either[Throwable, Unit]] = send(Book, person)

    def send(
        handler: CommandHandler[Any, Unit, Any, BookArgs, Unit],
        person: String
    ): IO[Either[Throwable, Unit]] =
      runtime.invoke(handler, BookArgs(person), clientReqId = ClientReqId(person)).void.attempt

    /** Each incident's kind and name, and its error code or exception class. */
    def incidents: IO[List[(String, String, String)]] =
      IO(
        runtime.incidents
          .since(0L)
          ._2
          .map(incident => (incident.kind, incident.name, incident.message.takeWhile(_ != ':')))
      )

    /** Starts a booking and returns once the local log has it. */
    def startBooking(person: String): IO[FiberIO[Either[Throwable, Unit]]] =
      book(person).start <* EventStore
        .readAll(path)
        .map(_.exists {
          case invoked: Event.CommandInvoked => invoked.clientReqId.value == person
          case rejected: Event.CommandRejected => rejected.clientReqId.value == person
          case _ => false
        })
        .iterateUntil(identity)

  /** The first upload stays open until `endUpload`; later ones are confirmed at once. */
  private def withStand[A](test: Stand => IO[A]): IO[A] =
    for
      path <- IO(JFiles.createTempFile("unconfirmed-commands-", ".db"))
      ended <- Deferred[IO, Either[Throwable, Unit]]
      segments <- CatsRef.of[IO, List[List[String]]](Nil)
      shipper = new Shipper:
        def ship(firstSeq: Long, lastSeq: Long, events: List[Event]): IO[Unit] =
          val people = events.collect {
            case invoked: Event.CommandInvoked => invoked.clientReqId.value
            case rejected: Event.CommandRejected => rejected.clientReqId.value
          }
          segments
            .updateAndGet(_ :+ people)
            .flatMap(all => IO.whenA(all.sizeIs == 1)(ended.get.rethrow))
      result <- Runtime
        .create(
          RuntimeOptions[Unit, Unit, Unit](
            appPublicUrl = AppPublicUrl.forScenarios,
            commandPorts = CommandPortRegistry(()),
            readPolicy = ReadPolicy.denyAll,
            authContextEncoder = io.circe.Encoder.encodeUnit,
            dbPath = path,
            entities = List(booking),
            ports = (),
            handlers = List(Book, FragileCommand, BookWithPhoto),
            webhooks = List(Fragile),
            shipperOverride = Some(shipper)
          )
        )
        .use(runtime => test(Stand(runtime, path, ended.complete(_).void, segments.get)))
    yield result

  private def stillWaiting(answers: List[FiberIO[?]]): IO[Boolean] =
    answers.traverse(_.join.timeout(200.millis).attempt).map(_.forall(_.isLeft))

  test("commands that read an unconfirmed booking are answered with it, in one segment"):
    withStand { stand =>
      for
        answers <- List("ana", "bruno", "carla").traverse(stand.startBooking)
        areWaiting <- stillWaiting(answers)
        confirmedEarly <- stand.runtime.state.map(bookings)
        _ <- stand.endUpload(Right(()))
        results <- answers.traverse(_.joinWithNever)
        confirmed <- stand.runtime.state.map(bookings)
        segments <- stand.segments
      yield
        assert(areWaiting)
        assertEquals(confirmedEarly, 0)
        assertEquals(
          results.map(_.leftMap { case CommandRejectedError(errors) => errors }),
          List(Right(()), Right(()), Left(List(soldOut)))
        )
        assertEquals(confirmed, 2)
        assertEquals(segments, List(List("ana"), List("bruno", "carla")))
    }

  test("when S3 refuses the first booking, nobody hears ok or sold out"):
    val refused = new RuntimeException("S3 refused the upload")
    withStand { stand =>
      for
        answers <- List("ana", "bruno", "carla").traverse(stand.startBooking)
        _ <- stand.endUpload(Left(refused))
        results <- answers.traverse(_.joinWithNever)
        confirmed <- stand.runtime.state.map(bookings)
        afterwards <- stand.book("davi")
      yield
        assertEquals(results, List.fill(3)(Left(refused)))
        assertEquals(confirmed, 0)
        assert(afterwards.left.exists(_.isInstanceOf[Runtime.WritePoisonedException]))
    }

  private final case class Refusal(
      title: String,
      ask: Stand => IO[Either[Throwable, Any]],
      answer: Either[String, Any],
      incidents: List[(String, String, String)]
  )

  private def appendIf(condition: RawDb => Boolean, drafts: List[EventDraft])(
      stand: Stand
  ): IO[Either[Throwable, Any]] =
    stand.runtime
      .appendInternalWithDraftsWhenAdmitted(
        db => IO.pure(condition(db.rawDb)),
        builders = Nil,
        drafts = drafts,
        principal = JobPrincipal.unprivilegedSystem
      )
      .attempt

  private val refusals = List(
    Refusal(
      "a webhook that throws",
      _.runtime
        .invokeWebhook(
          Fragile.name,
          WebhookRequest("{}".getBytes, Map.empty, Map.empty),
          ClientReqId("poke")
        )
        .attempt,
      Left("saw a booking"),
      List(("handler", "__webhook.fragile", "IllegalStateException"))
    ),
    Refusal(
      "a condition that no longer holds",
      appendIf(bookings(_) == 0, drafts = Nil),
      Right(None),
      Nil
    ),
    Refusal(
      "an internal append of a job that no handler runs",
      appendIf(
        _ => true,
        List(EventDraft.JobRequested("Unknown", Json.obj(), Nil, Instant.EPOCH))
      ),
      Left("JOB_HANDLER_UNREGISTERED"),
      List(("defect", "async append", "JOB_HANDLER_UNREGISTERED"))
    ),
    Refusal(
      "a batch that repeats a unique value",
      _.runtime
        .appendBatch(
          List(EventDraft.EntityCreated(booking.name, Map("person" -> Json.fromString("ana"))))
        )
        .attempt,
      Left("UNIQUENESS_VIOLATION"),
      Nil
    ),
    Refusal(
      "an upload without file storage",
      _.send(BookWithPhoto, "photo"),
      Left("FILE_STORAGE_MISSING"),
      List(("defect", "bookWithPhoto", "FILE_STORAGE_MISSING"))
    )
  )

  private def shown(answer: Either[Throwable, Any]): Either[String, Any] = answer.leftMap {
    case CommandRejectedError(errors) => errors.map(OperationError.code).mkString(",")
    case thrown => thrown.getMessage
  }

  refusals.foreach { refusal =>
    test(s"${refusal.title} leaves no event, and still waits for the commit it read"):
      withStand { stand =>
        for
          ana <- stand.startBooking("ana")
          refused <- refusal.ask(stand).start
          isWaiting <- stillWaiting(List(refused))
          incidentsEarly <- stand.incidents
          _ <- stand.endUpload(Right(()))
          _ <- ana.joinWithNever
          answer <- refused.joinWithNever
          incidents <- stand.incidents
          segments <- stand.segments
        yield
          assert(isWaiting)
          assertEquals(incidentsEarly, Nil)
          assertEquals(shown(answer), refusal.answer)
          assertEquals(incidents, refusal.incidents)
          assertEquals(segments, List(List("ana")))
      }

    test(s"${refusal.title} reports a failed write when S3 refuses the commit it read"):
      withStand { stand =>
        for
          ana <- stand.startBooking("ana")
          refused <- refusal.ask(stand).start
          _ <- stillWaiting(List(refused))
          _ <- stand.endUpload(Left(new RuntimeException("S3 refused the upload")))
          _ <- ana.joinWithNever
          answer <- refused.joinWithNever
          incidents <- stand.incidents
        yield
          assert(answer.left.exists(_.isInstanceOf[Runtime.WritePoisonedException]), answer)
          assertEquals(incidents, Nil)
      }
  }

  private val thrownIncident =
    List(("handler", "fragile", "IllegalStateException"))

  List(
    ("confirms", Right(()), thrownIncident),
    ("refuses", Left(new RuntimeException("S3 refused the upload")), Nil)
  ).foreach { (verdict, ended, expected) =>
    test(s"a command's throw is an incident only after S3 confirms: S3 $verdict"):
      withStand { stand =>
        for
          _ <- stand.startBooking("ana")
          thrown <- stand.send(FragileCommand, "poke").start
          isWaiting <- stillWaiting(List(thrown))
          incidentsEarly <- stand.incidents
          _ <- stand.endUpload(ended)
          _ <- thrown.joinWithNever
          incidents <- stand.incidents
        yield
          assert(isWaiting)
          assertEquals(incidentsEarly, Nil)
          assertEquals(incidents, expected)
      }
  }

  test("a caller that gives up does not lose the incident of its command"):
    withStand { stand =>
      for
        _ <- stand.startBooking("ana")
        thrown <- stand.send(FragileCommand, "poke").start
        _ <- stillWaiting(List(thrown))
        _ <- thrown.cancel
        incidentsEarly <- stand.incidents
        _ <- stand.endUpload(Right(()))
        incidents <- stand.incidents.iterateUntil(_.nonEmpty).timeout(5.seconds)
      yield
        assertEquals(incidentsEarly, Nil)
        assertEquals(incidents, thrownIncident)
    }
