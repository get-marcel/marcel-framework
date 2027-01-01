package marcel.test

import java.nio.file.Files as JFiles
import java.time.Instant

import cats.effect.{IO, Resource}
import io.circe.Encoder
import io.circe.syntax.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.{Clock, CommandPortRegistry}
import marcel.entity.*
import marcel.handlers.*
import marcel.i18n.{Message, TestMessages}
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.server.*
import marcel.transport.SeenPosition
import munit.CatsEffectSuite

/** Commands without a `Patch`, sent by a form that says when it showed each argument. */
class SeenArgumentsSpec extends CatsEffectSuite:
  import SeenArgumentsSpec.*

  private type App = Runtime[IO, Unit, Unit, Unit]

  private def runtime(policy: ReadPolicy.Aux[Schema, Unit] = EveryoneReads): Resource[IO, App] =
    Resource
      .eval(IO(JFiles.createTempDirectory("seen-arguments-").resolve("app.db")))
      .flatMap(path =>
        Runtime.create(
          RuntimeOptions[Unit, Unit, Unit](
            appPublicUrl = AppPublicUrl.forScenarios,
            commandPorts = CommandPortRegistry(()),
            readPolicy = policy,
            authContextEncoder = Encoder.encodeUnit,
            dbPath = path,
            entities = List(MarcelEntity.of[Budget], MarcelEntity.of[Memo]),
            ports = (),
            handlers = List(
              pureHandler(SetBudget),
              pureHandler(SetQuietly),
              pureHandler(SetPicky),
              pureHandler(RemoveBudget)
            )
          )
        )
      )

  private def now(rt: App): IO[SeenPosition] =
    rt.currentDb.map(db => SeenPosition(db.basis.cursorOrStart, Nil))

  private def save(
      rt: App,
      seen: SeenPosition,
      limit: Int,
      mode: String = "warn",
      spec: CommandSpec[?, ?, BudgetArgs, ?] = SetBudget,
      id: ClientReqId = ClientReqId.fresh()
  ): IO[List[OperationError]] =
    val args = BudgetArgs("food", limit, mode)
    send(rt, spec, args, List("category", "limit", "mode").map(_ -> seen).toMap, id)

  private def send[A: Encoder](
      rt: App,
      spec: CommandSpec[?, ?, A, ?],
      args: A,
      seen: Map[String, SeenPosition] = Map.empty,
      id: ClientReqId = ClientReqId.fresh()
  ): IO[List[OperationError]] =
    rt.invokeByNameCommit(spec.name, args.asJson, clientReqId = id, seen = seen).attempt.map {
      case Right(_) => Nil
      case Left(rejected: CommandRejectedError) => rejected.errors
      case Left(error) => throw error
    }

  private def rows(rt: App): IO[List[(Int, String, Int)]] =
    rt.currentDb.map(_.view[Budget].all.map(row => (row.limit, row.mode, row.saves)))

  private def budgetRef(rt: App): IO[RefTo[Budget]] = rt.currentDb.map(_.view[Budget].all.head.id)

  private def factsOf(errors: List[OperationError]): ConflictFacts =
    errors.collectFirst { case error: OperationError.Conflict => error.facts }.flatten.get

  test("a limit someone else changed refuses the save, and the next one confirms over it"):
    runtime().use { rt =>
      for
        _ <- save(rt, SeenPosition(EventId.logStart, Nil), 500)
        opened <- now(rt)
        _ <- save(rt, opened, 800)
        refused <- save(rt, opened, 600)
        kept <- rows(rt)
        confirmed <- save(rt, SeenPosition(factsOf(refused).at, Nil), 600)
        stored <- rows(rt)
      yield
        assertEquals(
          refused,
          List(
            OperationError.Conflict(
              Some("limit"),
              "EDIT_CONFLICT",
              limitChanged(800),
              facts = Some(factsOf(refused))
            )
          )
        )
        assertEquals(
          factsOf(refused).changes,
          List(ConflictFacts.Change("limit", Some(500.asJson), 800.asJson))
        )
        assertEquals(kept, List((800, "warn", 2)))
        assertEquals(confirmed, Nil)
        assertEquals(stored, List((600, "warn", 3)))
    }

  test("a field the person left alone keeps the newer value, and a counter is no conflict"):
    runtime().use { rt =>
      for
        _ <- save(rt, SeenPosition(EventId.logStart, Nil), 500)
        opened <- now(rt)
        _ <- save(rt, opened, 500, "block")
        saved <- save(rt, opened, 600)
        stored <- rows(rt)
      yield
        assertEquals(saved, Nil)
        assertEquals(stored, List((600, "block", 3)))
    }

  test("a refusal stores nothing and says which fields the person left alone"):
    runtime().use { rt =>
      for
        _ <- save(rt, SeenPosition(EventId.logStart, Nil), 500)
        opened <- now(rt)
        _ <- save(rt, opened, 800, "block")
        refused <- save(rt, opened, 600)
        stored <- rows(rt)
      yield
        assertEquals(factsOf(refused).changes.map(_.field), List("limit"))
        assertEquals(
          factsOf(refused).untouched,
          List(ConflictFacts.Untouched("mode", "block".asJson))
        )
        assertEquals(stored, List((800, "block", 2)))
    }

  test("a row created meanwhile refuses the save"):
    runtime().use { rt =>
      for
        opened <- now(rt)
        _ <- save(rt, opened, 800)
        refused <- save(rt, opened, 600)
      yield
        assertEquals(factsOf(refused).kind, Conflict.Kind.Created)
        assertEquals(
          factsOf(refused).changes,
          List(ConflictFacts.Change("limit", None, 800.asJson))
        )
    }

  test("a row deleted meanwhile refuses the save, and the next one creates it again"):
    runtime().use { rt =>
      for
        _ <- save(rt, SeenPosition(EventId.logStart, Nil), 500)
        opened <- now(rt)
        ref <- budgetRef(rt)
        _ <- send(rt, RemoveBudget, RemoveArgs(ref))
        refused <- save(rt, opened, 600)
        gone <- rows(rt)
        created <- save(rt, SeenPosition(factsOf(refused).at, Nil), 600)
        stored <- rows(rt)
      yield
        assertEquals(factsOf(refused).kind, Conflict.Kind.Removed)
        assertEquals(
          refused.map { case error: OperationError.Conflict => error.field; case _ => None },
          List(None)
        )
        assertEquals(gone, Nil)
        assertEquals(created, Nil)
        assertEquals(stored, List((600, "warn", 1)))
    }

  test("the person's own saves since the form opened are no conflict"):
    val own = ClientReqId.fresh()
    runtime().use { rt =>
      for
        _ <- save(rt, SeenPosition(EventId.logStart, Nil), 500)
        opened <- now(rt)
        _ <- save(rt, opened, 800, id = own)
        saved <- save(rt, opened.copy(own = List(own)), 600)
        stored <- rows(rt)
      yield
        assertEquals(saved, Nil)
        assertEquals(stored.map(_._1), List(600))
    }

  test("the spec decides by looking at the conflict, and its answer covers the whole save"):
    runtime().use { rt =>
      for
        _ <- save(rt, SeenPosition(EventId.logStart, Nil), 500)
        opened <- now(rt)
        _ <- save(rt, opened, 500, "block")
        overwritten <- save(rt, opened, 500, "off", SetPicky)
        afterMode <- rows(rt)
        _ <- save(rt, opened, 800, "off", SetQuietly)
        refused <- save(rt, opened, 600, "none", SetPicky)
        stored <- rows(rt)
      yield
        assertEquals(overwritten, Nil)
        assertEquals(afterMode.map(_._2), List("off"))
        assertEquals(factsOf(refused).changes.map(_.field).sorted, List("limit", "mode"))
        assertEquals(stored.map(row => (row._1, row._2)), List((800, "off")))
    }

  test("a command that declares nothing, or a save without positions, overwrites"):
    runtime().use { rt =>
      for
        _ <- save(rt, SeenPosition(EventId.logStart, Nil), 500)
        opened <- now(rt)
        _ <- save(rt, opened, 800)
        quiet <- save(rt, opened, 600, spec = SetQuietly)
        oldTab <- send(rt, SetBudget, BudgetArgs("food", 700, "warn"))
        stored <- rows(rt)
      yield
        assertEquals((quiet, oldTab), (Nil, Nil))
        assertEquals(stored.map(_._1), List(700))
    }

  test("a position this log never had counts as a row the person did not see"):
    runtime().use { rt =>
      for
        _ <- save(rt, SeenPosition(EventId.logStart, Nil), 500)
        refused <- save(rt, SeenPosition(EventId("another-log"), Nil), 600)
      yield assertEquals(factsOf(refused).changes.map(_.seen), List(None))
    }

  test("a row the sender may not read is not compared, so nothing in it is revealed"):
    runtime(NobodyReads).use { rt =>
      for
        _ <- save(rt, SeenPosition(EventId.logStart, Nil), 500)
        opened <- now(rt)
        _ <- save(rt, opened, 800)
        saved <- save(rt, opened, 600)
      yield assertEquals(saved, Nil)
    }

object SeenArgumentsSpec:
  type Schema = (budgets: Budget, memos: Memo)

  def limitChanged(current: Int): Message =
    TestMessages.text("Someone else set this limit to {current}.", "current" -> current)

  val limitGone: Message = TestMessages.text("Someone else removed this limit.")

  @uniqueKeys("category")
  final case class Budget(
      id: RefTo[Budget],
      createdAt: Instant,
      updatedAt: Instant,
      category: String,
      limit: Int,
      mode: String,
      saves: Int
  ) extends Entity[Budget] derives MarcelCodec, MarcelEntity

  object Budget extends MarcelEntityCompanion[Budget]

  final case class NewBudget(category: String, limit: Int, mode: String, saves: Int)
      derives MarcelCodec

  final case class Memo(id: RefTo[Memo], createdAt: Instant, updatedAt: Instant, body: String)
      extends Entity[Memo] derives MarcelCodec, MarcelEntity

  final case class BudgetArgs(category: String, limit: Int, mode: String) derives MarcelCodec

  abstract class CreateOrUpdate extends CommandSpec[Schema, Unit, BudgetArgs, Unit]:
    def access = AccessRule.public[Schema, BudgetArgs]
    def validate(args: BudgetArgs, db: TypedDb[Schema], clock: Clock) = Nil
    def optimisticHint(args: BudgetArgs, db: TypedDb[Schema]) =
      db.budgets.all.find(_.category == args.category) match
        case Some(row) =>
          List(
            row
              .update(_.copy(limit = args.limit, mode = args.mode, saves = row.saves + 1))
              .draft
          )
        case None =>
          List(Budget.create(NewBudget(args.category, args.limit, args.mode, 1)).draft)

  object SetBudget extends CreateOrUpdate:
    override def whenDataChangedSinceSeen(conflict: Conflict[BudgetArgs]) =
      conflict.current(_.limit).fold(Reject(limitGone))(limit => Reject(limitChanged(limit)))

  object SetQuietly extends CreateOrUpdate

  object SetPicky extends CreateOrUpdate:
    override def whenDataChangedSinceSeen(conflict: Conflict[BudgetArgs]) =
      if conflict.changed(_.limit) then Reject(TestMessages.text("Look again.")) else Overwrite

  final case class RemoveArgs(budgetId: RefTo[Budget]) derives MarcelCodec

  object RemoveBudget extends CommandSpec[Schema, Unit, RemoveArgs, Unit]:
    def access = AccessRule.public[Schema, RemoveArgs]
    def validate(args: RemoveArgs, db: TypedDb[Schema], clock: Clock) = Nil
    def optimisticHint(args: RemoveArgs, db: TypedDb[Schema]) =
      List(EventDraft.deleteEntity[Budget](args.budgetId))

  private def policyOf(budgets: ReadRule[Schema, Unit, Budget]): ReadPolicy.Aux[Schema, Unit] =
    new ReadPolicy[Schema]:
      type AuthContext = Unit
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Schema]): Unit = ()
      def rules = ReadRules.exhaustive[Schema, Unit](
        ReadRuleEntry.of[Schema, Unit, Budget](budgets),
        ReadRuleEntry.of[Schema, Unit, Memo](ReadRule.public)
      )

  val EveryoneReads: ReadPolicy.Aux[Schema, Unit] = policyOf(ReadRule.public)
  val NobodyReads: ReadPolicy.Aux[Schema, Unit] = policyOf(ReadRule.hidden)
