package marcel.test

import cats.effect.{Deferred, FiberIO, IO, Ref as CatsRef}
import cats.syntax.all.*
import io.circe.{Codec, Json}
import marcel.async.JobPrincipal
import marcel.boot.*
import marcel.core.*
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
    fields = Map("person" -> FieldDef.Str(required = true))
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

  /** Throws once a booking exists, so its refusal leaves no event. */
  private object Fragile extends WebhookHandler[Any, Any]("fragile"):
    def verify: WebhookVerifier = WebhookVerifier.none
    def handle(req: WebhookRequest, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      if bookings(db.rawDb) > 0 then throw new IllegalStateException("saw a booking")
      Right(Nil)

  private final case class Stand(
      runtime: Runtime[IO, Unit, Unit, Unit],
      path: Path,
      endUpload: Either[Throwable, Unit] => IO[Unit],
      segments: IO[List[List[String]]]
  ):
    def book(person: String): IO[Either[Throwable, Unit]] =
      runtime.invoke(Book, BookArgs(person), clientReqId = ClientReqId(person)).void.attempt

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
            handlers = List(Book),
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

  private def pokeFragile(stand: Stand): IO[Either[Throwable, Any]] =
    stand.runtime
      .invokeWebhook(
        Fragile.name,
        WebhookRequest("{}".getBytes, Map.empty, Map.empty),
        ClientReqId("poke")
      )
      .attempt

  /** Takes effect only while no booking exists. */
  private def appendIfNoBooking(stand: Stand): IO[Either[Throwable, Any]] =
    stand.runtime
      .appendInternalWithDraftsWhenAdmitted(
        db => IO.pure(bookings(db.rawDb) == 0),
        builders = Nil,
        drafts = Nil,
        principal = JobPrincipal.unprivilegedSystem
      )
      .attempt

  List(
    "a webhook that throws" -> pokeFragile,
    "a condition that no longer holds" -> appendIfNoBooking
  ).foreach { (refusal, run) =>
    test(s"$refusal answers without an event, and still waits for the commit it read"):
      withStand { stand =>
        for
          ana <- stand.startBooking("ana")
          refused <- run(stand).start
          isWaiting <- stillWaiting(List(refused))
          _ <- stand.endUpload(Right(()))
          _ <- ana.joinWithNever
          answer <- refused.joinWithNever
        yield
          assert(isWaiting)
          assert(answer.fold(_.getMessage == "saw a booking", _ == None), answer)
      }

    test(s"$refusal reports a failed write when S3 refuses the commit it read"):
      withStand { stand =>
        for
          ana <- stand.startBooking("ana")
          refused <- run(stand).start
          _ <- stillWaiting(List(refused))
          _ <- stand.endUpload(Left(new RuntimeException("S3 refused the upload")))
          _ <- ana.joinWithNever
          answer <- refused.joinWithNever
        yield assert(answer.left.exists(_.isInstanceOf[Runtime.WritePoisonedException]), answer)
      }
  }
