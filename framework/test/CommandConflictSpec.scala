package marcel.test

import cats.effect.IO
import io.circe.{Codec, Json}
import io.circe.syntax.*
import marcel.boot.*
import marcel.core.*
import marcel.effects.{Clock, CommandPortRegistry}
import marcel.handlers.*
import marcel.i18n.TestMessages
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.server.*
import munit.CatsEffectSuite

import java.nio.file.Files
import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.*

/** Which concurrent commits make a command handler run again. */
class CommandConflictSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val counter = EntityName("counter")
  private val counterDef =
    EntityDef[Json](
      name = counter,
      fields = Map("count" -> FieldDef.Num(required = true, NumberKind.Integer))
    )

  final case class NoArgs() derives Codec.AsObject

  private object DecideSpec extends CommandSpec[Any, Unit, NoArgs, Unit]:
    override val name: CommandName = CommandName("decide")
    def access: AccessRule[Any, Unit, NoArgs, Unit] = AccessRule.public[Any, NoArgs]
    def validate(args: NoArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: NoArgs, db: TypedDb[Any]) = Nil

  /** Its first run waits for `resume` once `decide` has read the state. */
  private final class ParkedHandler(decide: RawDb => Either[OperationError, EventDraft])
      extends CommandHandler[Any, Unit, Any, NoArgs, Unit](DecideSpec):
    val runs = AtomicInteger(0)
    val hasRead = CountDownLatch(1)
    val resume = CountDownLatch(1)

    def handle(args: NoArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val draft = decide(db.rawDb)
      if runs.incrementAndGet() == 1 then
        hasRead.countDown()
        resume.await()
      draft.map(List(_))

  private def created(ref: String, count: Int): EventDraft =
    EventDraft.EntityCreated(
      counter,
      Map("count" -> count.asJson),
      Some(RefTarget.Resolved(RefTo[Json](ref)))
    )

  private def counted(ref: String, count: Int): EventDraft =
    EventDraft.FieldUpdated(counter, Ref(ref), Map("count" -> count.asJson))

  private def countAt(db: RawDb, ref: String): Int =
    db(counter)(Ref(ref))("count").as[Int].fold(throw _, identity)

  private def countOf(db: RawDb): Int =
    TypedDb.detached[Any](db).view(using counterDef).count

  private final case class Race(
      runs: Int,
      rejection: List[OperationError],
      counts: Map[Ref, Int]
  )

  /** Runs `decide`, with `concurrent` committed after its first read. */
  private def racing(
      decide: RawDb => Either[OperationError, EventDraft],
      concurrent: EventDraft
  ): IO[Race] =
    val handler = ParkedHandler(decide)
    for
      directory <- IO.blocking(Files.createTempDirectory("command-conflict-spec-"))
      options = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = directory.resolve("app.db"),
        entities = List(counterDef),
        ports = (),
        handlers = List(handler)
      )
      (rejection, counts) <- Runtime.create(options).use { runtime =>
        for
          _ <- runtime.appendBatch(List(created("a", 10), created("b", 20)))
          command <- runtime.invoke(handler, NoArgs(), clientReqId = ClientReqId("race")).start
          _ <- IO.blocking(handler.hasRead.await())
          _ <- runtime.appendBatch(List(concurrent)).guarantee(IO(handler.resume.countDown()))
          rejection <- command.joinWithNever.as(Nil).recover { case CommandRejectedError(errors) =>
            errors.toList
          }
          state <- runtime.state
        yield (rejection, state(counter).keys.map(ref => ref -> countAt(state, ref.value)).toMap)
      }
    yield Race(handler.runs.get, rejection, counts)

  test("a commit to another row does not run a lookup by id again"):
    racing(db => Right(counted("a", countAt(db, "a") + 1)), counted("b", 21))
      .assertEquals(Race(1, Nil, Map(Ref("a") -> 11, Ref("b") -> 21)))

  test("a commit to the row looked up runs the handler again, on its new value"):
    racing(db => Right(counted("a", countAt(db, "a") + 1)), counted("a", 100))
      .assertEquals(Race(2, Nil, Map(Ref("a") -> 101, Ref("b") -> 20)))

  test("a commit to a row that was read and not written runs the handler again"):
    racing(db => Right(counted("a", countAt(db, "b"))), counted("b", 50))
      .assertEquals(Race(2, Nil, Map(Ref("a") -> 50, Ref("b") -> 50)))

  test("a row created where a lookup found none runs the handler again"):
    racing(
      db => Right(counted("a", if db(counter).contains(Ref("c")) then 1 else 0)),
      created("c", 30)
    ).assertEquals(Race(2, Nil, Map(Ref("a") -> 1, Ref("b") -> 20, Ref("c") -> 30)))

  test("a created row runs a handler that counted the rows again"):
    racing(
      db => Right(counted("a", countOf(db))),
      created("c", 30)
    ).assertEquals(Race(2, Nil, Map(Ref("a") -> 3, Ref("b") -> 20, Ref("c") -> 30)))

  test("a creation under a limit is rejected when a concurrent one takes the last place"):
    val full = OperationError.Form("FULL", TestMessages.text("Only three counters fit."))
    racing(
      db => Either.cond(countOf(db) < 3, created("d", 40), full),
      created("c", 30)
    ).assertEquals(
      Race(2, List(full), Map(Ref("a") -> 10, Ref("b") -> 20, Ref("c") -> 30))
    )
