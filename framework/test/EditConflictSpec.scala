package marcel.test

import java.nio.file.Files as JFiles
import java.time.Instant

import cats.data.NonEmptyVector
import cats.effect.{IO, Resource}
import io.circe.{Decoder, Encoder, Json}
import io.circe.syntax.*
import marcel.async.Optimistic
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.{Clock, CommandPortRegistry, SystemClock}
import marcel.entity.*
import marcel.forms.FormPath
import marcel.handlers.*
import marcel.i18n.TestMessages
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.server.*
import marcel.testkit.row
import marcel.transport.SeenArgument
import munit.CatsEffectSuite

import scala.compiletime.testing.typeCheckErrors

class EditConflictSpec extends CatsEffectSuite:
  import EditConflictSpec.*

  private type App = Runtime[IO, Unit, Unit, Unit]

  private def runtime(policy: ReadPolicy.Aux[Schema, Unit]): Resource[IO, App] =
    Resource
      .eval(IO(JFiles.createTempDirectory("edit-conflict-").resolve("app.db")))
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
            handlers = List(CreateBudget, EditBudget, OverwriteBudget, EditUnlessRemoved)
          )
        )
      )

  private def send[A: Encoder](rt: App, spec: CommandSpec[?, ?, A, ?], args: A): IO[List[Event]] =
    rt.invokeByName(spec.name, args.asJson, clientReqId = ClientReqId.fresh())

  private def refusal(sent: IO[List[Event]]): IO[List[OperationError]] =
    sent.attempt.map {
      case Left(rejected: CommandRejectedError) => rejected.errors
      case other => fail(s"expected a rejection, got $other")
    }

  private def created(rt: App): IO[Budget] =
    for
      events <- send(rt, CreateBudgetCommand, CreateBudgetCommand(500))
      ref = events.collectFirst { case event: Event.EntityCreated => event.ref.value }.get
      budget <- stored(rt, RefTo(ref))
    yield budget

  private def stored(rt: App, ref: RefTo[Budget]): IO[Budget] =
    rt.currentDb.map(_.view[Budget].find(ref).get)

  private def limitOf(seen: Budget, limit: Int): EditBudgetCommand =
    EditBudgetCommand(Patch.fromRow[BudgetDetails](seen).set(_.limit, limit))

  private def withoutFacts(errors: List[OperationError]): List[OperationError] =
    errors.map {
      case error: OperationError.Conflict => error.copy(facts = None)
      case error => error
    }

  private def changedIn(args: Any, db: TypedDb[?]): List[String] =
    PatchConflicts.in(args, db, RowReader.EveryRow, ShownRows.Unplaced).changes.map(_.field)

  private val conflict =
    List(OperationError.Conflict(Some("budget/limit"), "EDIT_CONFLICT", budgetChanged))

  test("an edit of the value the person saw lands, and the same edit over a newer one is refused"):
    runtime(EveryoneReads).use { rt =>
      for
        seen <- created(rt)
        _ <- send(rt, EditBudgetCommand, limitOf(seen, 800))
        refused <- refusal(send(rt, EditBudgetCommand, limitOf(seen, 600)))
        kept <- stored(rt, seen.id)
        _ <- send(rt, EditBudgetCommand, limitOf(kept, 600))
        confirmed <- stored(rt, seen.id)
      yield
        assertEquals(withoutFacts(refused), conflict)
        assertEquals(kept.limit, 800)
        assertEquals(confirmed.limit, 600)
    }

  test("a change of another field, or to the very value the edit sets, is no conflict"):
    runtime(EveryoneReads).use { rt =>
      for
        seen <- created(rt)
        note = Patch.fromRow[BudgetDetails](seen).set(_.note, Some("groceries"))
        _ <- send(rt, EditBudgetCommand, EditBudgetCommand(note))
        _ <- send(rt, EditBudgetCommand, limitOf(seen, 800))
        _ <- send(rt, EditBudgetCommand, limitOf(seen, 800))
        budget <- stored(rt, seen.id)
      yield
        assertEquals(budget.note, Some("groceries"))
        assertEquals(budget.limit, 800)
    }

  test("Overwrite stores the edit over a newer value, with or without what the person saw"):
    runtime(EveryoneReads).use { rt =>
      for
        seen <- created(rt)
        _ <- send(rt, EditBudgetCommand, limitOf(seen, 800))
        fromRow = Patch.fromRow[BudgetDetails](seen).set(_.limit, 600)
        _ <- send(rt, OverwriteBudgetCommand, OverwriteBudgetCommand(fromRow))
        unseen = Patch.of[BudgetDetails](seen.id).set(_.limit, 700)
        _ <- send(rt, OverwriteBudgetCommand, OverwriteBudgetCommand(unseen))
        budget <- stored(rt, seen.id)
      yield assertEquals(budget.limit, 700)
    }

  test("Reject refuses a patch that does not say what the person saw, naming the fix"):
    runtime(EveryoneReads).use { rt =>
      for
        seen <- created(rt)
        unseen = Patch.of[BudgetDetails](seen.id).set(_.limit, 600)
        refused <- refusal(send(rt, EditBudgetCommand, EditBudgetCommand(unseen)))
      yield refused match
        case List(OperationError.Defect(DefectCode.UnverifiableEdit, Some(diagnostic))) =>
          assert(diagnostic.contains("budget/limit"), diagnostic)
          assert(diagnostic.contains("Patch.fromRow"), diagnostic)
        case other => fail(s"expected one defect, got $other")
    }

  test("a row the sender may not read is refused as forbidden whatever it holds"):
    runtime(NobodyReads).use { rt =>
      for
        seen <- created(rt)
        right <- refusal(send(rt, EditBudgetCommand, limitOf(seen, 600)))
        wrong <- refusal(send(rt, EditBudgetCommand, limitOf(seen.copy(limit = 1), 600)))
        same <- refusal(send(rt, EditBudgetCommand, limitOf(seen, seen.limit)))
      yield
        assertEquals(right.map(OperationError.code), List("FORBIDDEN"))
        assertEquals(wrong, right)
        assertEquals(same, right)
    }

  test("a decision that depends on the conflict never lets a row the sender may not read through"):
    runtime(NobodyReads).use { rt =>
      for
        seen <- created(rt)
        edit = Patch.fromRow[BudgetDetails](seen).set(_.limit, 600)
        refused <- refusal(
          send(rt, EditUnlessRemovedCommand, EditUnlessRemovedCommand(edit))
        )
        kept <- stored(rt, seen.id)
      yield
        assertEquals(refused.map(OperationError.code), List("FORBIDDEN"))
        assertEquals(kept.limit, 500)
    }

  test("a patch conflict is answered before the command validates or runs"):
    val refused = UnreachableEdit.handleOn(
      rowsOf(budgetOf(800)),
      limitOf(budgetOf(500), 600),
      None,
      (),
      SystemClock,
      (),
      RowReader.EveryRow,
      ShownRows.Unplaced
    )
    assertEquals(refused.left.toOption.map(withoutFacts), Some(conflict))

  test("a deleted row is left for the write to refuse"):
    val missing = budgetOf(500).copy(id = RefTo("gone"))
    runtime(EveryoneReads).use(rt =>
      refusal(send(rt, EditBudgetCommand, limitOf(missing, 600)))
        .map(errors => assertEquals(errors.map(OperationError.code), List("MISSING_REF")))
    )

  private def dispatched(
      args: EditBudgetCommand,
      spec: CommandSpec[Any, Unit, EditBudgetCommand, Unit] = EditBudgetCommand,
      seen: Map[String, SeenArgument] = Map.empty
  ): Either[List[OperationError], (Optimistic.State, Optimistic.Pending)] =
    val defs = List(MarcelEntity.of[Budget], MarcelEntity.of[Memo]).map(d => d.name -> d).toMap
    Optimistic.dispatch(
      Optimistic.State(rowsOf(budgetOf(800)), Nil),
      defs,
      spec,
      args,
      None,
      ClientReqId.fresh(),
      SystemClock,
      seen = seen
    )

  test("the browser leaves to the server what it would refuse a form that showed older rows"):
    val edit = limitOf(budgetOf(500), 600)
    val (older, latest) = (EventId("older"), EventId.logStart)
    def note(at: EventId, wasLeftAlone: Boolean) = Map("note" -> SeenArgument(at, wasLeftAlone))
    val sent = dispatched(edit, seen = note(older, wasLeftAlone = false))
    assertEquals(sent.map(_._2.events), Right(Nil))
    assert(dispatched(edit, seen = note(latest, wasLeftAlone = true)).isLeft)
    val invalid = limitOf(budgetOf(800), 600)
    def checked(seen: Map[String, SeenArgument]) = dispatched(invalid, RefusedEdit, seen)
    assertEquals(checked(note(older, wasLeftAlone = true)).map(_._2.events), Right(Nil))
    assert(checked(note(older, wasLeftAlone = false)).isLeft)
    assert(checked(note(latest, wasLeftAlone = true)).isLeft)

  test("the browser sends the position of a patched field instead of the value it showed"):
    def edit(seen: Int) =
      val row = Patch.fromRow[BudgetDetails](budgetOf(seen))
      EditBudgetCommand(row.set(_.limit, 600).set(_.note, Some("n")))
    def sent(seen: Int, placed: String*): Either[List[OperationError], Option[Json]] =
      val positions = placed.map(_ -> SeenArgument(EventId("older"), wasLeftAlone = false)).toMap
      dispatched(edit(seen), seen = positions).map((_, pending) =>
        pending.argsJson.hcursor.downField("budget").downField("seen").focus
      )
    val noteAlone = Json.obj("note" -> Json.Null)
    assertEquals(sent(800), Right(Some(noteAlone.deepMerge(Json.obj("limit" -> 800.asJson)))))
    assertEquals(sent(800, "budget/limit"), Right(Some(noteAlone)))
    assertEquals(sent(800, "budget/limit", "budget/note"), Right(None))
    assertEquals(sent(500, "budget/limit", "budget/note").left.map(withoutFacts), Left(conflict))

  test("the browser refuses a conflict it already knows and leaves a defect to the server"):
    assertEquals(
      dispatched(limitOf(budgetOf(500), 600)).left.toOption.map(withoutFacts),
      Some(conflict)
    )
    assert(dispatched(limitOf(budgetOf(800), 600)).isRight)
    val unseen = Patch.of[BudgetDetails](budgetOf(800).id).set(_.limit, 600)
    assert(dispatched(EditBudgetCommand(unseen)).isRight)

  test("a provisional ref the person saw holds back a compared edit, not one that wins anyway"):
    val provisional = Some("local:00000000-0000-0000-0000-00000000000a:0")
    def codes(sent: Either[List[OperationError], ?]): List[String] =
      sent.left.toOption.toList.flatten.map(OperationError.code)
    val seen = Patch.fromRow[BudgetDetails](budgetOf(800).copy(note = provisional))
    val edit = EditBudgetCommand(seen.set(_.note, Some("x")))
    assertEquals(codes(dispatched(edit)), List("REFERENCED_ENTITY_PENDING"))
    assert(dispatched(edit, OverwritingEdit).isRight)
    val written = EditBudgetCommand(seen.set(_.note, provisional))
    assertEquals(codes(dispatched(written, OverwritingEdit)), List("REFERENCED_ENTITY_PENDING"))

  test("a patch nested in a list is checked and named after the argument that holds it"):
    val patch = Patch.fromRow[BudgetDetails](budgetOf(500)).set(_.limit, 600)
    assertEquals(
      changedIn(EditBudgetsCommand(List(patch)), rowsOf(budgetOf(800))),
      List("budgets/limit")
    )

  test("a command whose arguments are the patch itself is checked too"):
    val patch = Patch.fromRow[BudgetDetails](budgetOf(500)).set(_.limit, 600)
    assertEquals(changedIn(patch, rowsOf(budgetOf(800))), List("args/limit"))

  test("a set seen in another order is no conflict"):
    val stored = Board(RefTo("bo-1"), Instant.EPOCH, Instant.EPOCH, Set("a", "b", "c"))
    val json = Json.obj(
      "ref" -> "bo-1".asJson,
      "fields" -> Json.obj("tags" -> List("d").asJson),
      "seen" -> Json.obj("tags" -> List("c", "b", "a").asJson)
    )
    val patch = json.as[Patch[BoardDetails]].fold(throw _, identity)
    def changedOver(board: Board): List[String] =
      changedIn(patch, marcel.testkit.TestDb.of[(boards: Board, memos: Memo)](row(board)))
    assertEquals(changedOver(stored), Nil)
    assertEquals(changedOver(stored.copy(tags = Set("a"))), List("args/tags"))

  test("a generic spec that hides its Patch from the compiler refuses a conflict as a defect"):
    def sentOver(stored: Budget) = HiddenEdit.handleOn(
      rowsOf(stored),
      limitOf(budgetOf(500), 600),
      None,
      (),
      SystemClock,
      (),
      RowReader.EveryRow,
      ShownRows.Unplaced
    )
    assert(sentOver(budgetOf(500)).isRight)
    sentOver(budgetOf(800)) match
      case Left(
            List(OperationError.Defect(DefectCode.UndeclaredConflictDecision, Some(diagnostic)))
          ) =>
        assert(diagnostic.contains("override def whenDataChangedSinceSeen"), diagnostic)
      case other => fail(s"expected one defect, got $other")

  test("a patch and the decision over it see the same conflict"):
    val decided = PickyEdit.whenDataChangedSinceSeen
    def conflictOver(stored: Budget, edit: Patch[BudgetDetails]): Conflict[EditBudgetCommand] =
      val changes =
        PatchConflicts.in(
          EditBudgetCommand(edit),
          rowsOf(stored),
          RowReader.EveryRow,
          ShownRows.Unplaced
        )
      Conflict(
        ConflictFacts(
          Conflict.Kind.Changed,
          changes.changes,
          ComparedArguments(EventId.logStart, Nil, Map.empty)
        )
      )
    val limit = Patch.fromRow[BudgetDetails](budgetOf(500)).set(_.limit, 600)
    val note = Patch.fromRow[BudgetDetails](budgetOf(500)).set(_.note, Some("x"))
    val over = conflictOver(budgetOf(800), limit)
    assertEquals(over.seen(budgetLimit), Some(500))
    assertEquals(over.current(budgetLimit), Some(800))
    assertEquals(decided(over), Reject(budgetChanged))
    val noted = conflictOver(budgetOf(500).copy(note = Some("y")), note)
    assertEquals(noted.changed(budgetLimit), false)
    assertEquals(decided(noted), Overwrite)

  test("the wire form carries what was seen of the changed fields only, and reads back"):
    val patch = Patch.fromRow[BudgetDetails](budgetOf(500)).set(_.note, Some("x"))
    assertEquals(
      patch.asJson,
      Json.obj(
        "ref" -> "b-1".asJson,
        "fields" -> Json.obj("note" -> "x".asJson),
        "seen" -> Json.obj("note" -> Json.Null)
      )
    )
    assertEquals(patch.asJson.as[Patch[BudgetDetails]], Right(patch))
    assertNotEquals(patch, Patch.of[BudgetDetails](RefTo("b-1")).set(_.note, Some("x")))

  test("the decoder refuses a seen name outside the shape"):
    val json = Json.obj(
      "ref" -> "b-1".asJson,
      "fields" -> Json.obj(),
      "seen" -> Json.obj("ownerId" -> "u-1".asJson)
    )
    assertEquals(
      json.as[Patch[BudgetDetails]].left.map(_.message),
      Left("'ownerId' is not an editable field")
    )

  test("a command with a Patch argument at any depth and no decision does not compile"):
    val direct = typeCheckErrors("""
      object Undeclared extends CommandSpec[Any, Unit, EditBudgetCommand, Unit]:
        def access = AccessRule.public[Any, EditBudgetCommand]
        def validate(args: EditBudgetCommand, db: TypedDb[Any], clock: Clock) = Nil
        def optimisticHint(args: EditBudgetCommand, db: TypedDb[Any]) = Nil
    """).map(_.message).mkString
    assert(direct.startsWith("Undeclared edits through a Patch (EditBudgetCommand.budget)"), direct)
    assert(
      direct.contains(
        "override def whenDataChangedSinceSeen(conflict: Conflict[EditBudgetCommand])"
      ),
      direct
    )
    val nested = typeCheckErrors("""
      val undeclared = new CommandSpec[Any, Unit, EditBudgetsCommand, Unit]:
        def access = AccessRule.public[Any, EditBudgetsCommand]
        def validate(args: EditBudgetsCommand, db: TypedDb[Any], clock: Clock) = Nil
        def optimisticHint(args: EditBudgetsCommand, db: TypedDb[Any]) = Nil
    """).map(_.message).mkString
    assert(nested.contains("edits through a Patch (EditBudgetsCommand.budgets"), nested)

  test("a Patch in a container the framework cannot look into does not compile"):
    val vector = typeCheckErrors("""
      object Hidden extends CommandSpec[Any, Unit, EditManyCommand, Unit]:
        def access = AccessRule.public[Any, EditManyCommand]
        override def whenDataChangedSinceSeen(conflict: Conflict[EditManyCommand]) =
          Reject(budgetChanged)
        def validate(args: EditManyCommand, db: TypedDb[Any], clock: Clock) = Nil
        def optimisticHint(args: EditManyCommand, db: TypedDb[Any]) = Nil
    """).map(_.message).mkString
    assert(vector.startsWith("Hidden holds a Patch in EditManyCommand.budgets"), vector)
    val wrapper = typeCheckErrors("""
      object Hidden extends CommandSpec[Any, Unit, EditWrappedCommand, Unit]:
        def access = AccessRule.public[Any, EditWrappedCommand]
        override def whenDataChangedSinceSeen(conflict: Conflict[EditWrappedCommand]) =
          Reject(budgetChanged)
        def validate(args: EditWrappedCommand, db: TypedDb[Any], clock: Clock) = Nil
        def optimisticHint(args: EditWrappedCommand, db: TypedDb[Any]) = Nil
    """).map(_.message).mkString
    assert(wrapper.startsWith("Hidden holds a Patch in EditWrappedCommand.budgets"), wrapper)

  test("a Patch in a case class of a sealed trait, an option, a map or an opaque type is found"):
    val patch = Patch.fromRow[BudgetDetails](budgetOf(500)).set(_.limit, 600)
    val holders = List(
      EditNestedCommand(Change.Edit(patch), None, Map.empty, Edits(Nil)),
      EditNestedCommand(Change.Skip, Some(patch), Map.empty, Edits(Nil)),
      EditNestedCommand(Change.Skip, None, Map("a" -> patch), Edits(Nil)),
      EditNestedCommand(Change.Skip, None, Map.empty, Edits(List(patch)))
    )
    assertEquals(
      holders.map(args => changedIn(args, rowsOf(budgetOf(800))).size),
      List.fill(4)(1)
    )

object EditConflictSpec:
  type Schema = (budgets: Budget, memos: Memo)

  val budgetChanged = TestMessages.text("Someone else changed this budget.")

  final case class Budget(
      id: RefTo[Budget],
      createdAt: Instant,
      updatedAt: Instant,
      limit: Int,
      note: Option[String]
  ) extends Entity[Budget] derives MarcelCodec, MarcelEntity

  object Budget extends MarcelEntityCompanion[Budget]

  final case class Memo(id: RefTo[Memo], createdAt: Instant, updatedAt: Instant, body: String)
      extends Entity[Memo] derives MarcelCodec, MarcelEntity

  final case class Board(
      id: RefTo[Board],
      createdAt: Instant,
      updatedAt: Instant,
      tags: Set[String]
  ) extends Entity[Board] derives MarcelCodec, MarcelEntity

  final case class BoardDetails(tags: Set[String]) extends PatchShape[Board] derives PatchSchema

  final case class NewBudget(limit: Int, note: Option[String]) derives MarcelCodec

  final case class BudgetDetails(limit: Int, note: Option[String]) extends PatchShape[Budget]
      derives PatchSchema

  def budgetOf(limit: Int): Budget =
    Budget(RefTo("b-1"), Instant.EPOCH, Instant.EPOCH, limit, None)

  def rowsOf(budget: Budget): TypedDb[Any] =
    marcel.testkit.TestDb.of[Schema](row(budget))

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

  final case class CreateBudgetCommand(limit: Int) derives MarcelCodec

  object CreateBudgetCommand extends CommandSpec[Any, Unit, CreateBudgetCommand, Unit]:
    def access = AccessRule.public[Any, CreateBudgetCommand]
    def validate(args: CreateBudgetCommand, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: CreateBudgetCommand, db: TypedDb[Any]) =
      List(Budget.create(NewBudget(args.limit, None)).draft)

  final case class EditBudgetCommand(budget: Patch[BudgetDetails]) derives MarcelCodec

  object EditBudgetCommand extends CommandSpec[Any, Unit, EditBudgetCommand, Unit]:
    def access = AccessRule.public[Any, EditBudgetCommand]
    override def whenDataChangedSinceSeen(conflict: Conflict[EditBudgetCommand]) =
      Reject(budgetChanged)
    def validate(args: EditBudgetCommand, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: EditBudgetCommand, db: TypedDb[Any]) =
      List(EventDraft.updateEntity(args.budget))

  object OverwritingEdit extends CommandSpec[Any, Unit, EditBudgetCommand, Unit]:
    def access = AccessRule.public[Any, EditBudgetCommand]
    override def whenDataChangedSinceSeen(conflict: Conflict[EditBudgetCommand]) =
      Overwrite
    def validate(args: EditBudgetCommand, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: EditBudgetCommand, db: TypedDb[Any]) = Nil

  val budgetLimit: FormPath[EditBudgetCommand, Int] =
    FormPath.within[EditBudgetCommand](_.budget)(_.limit)

  object PickyEdit extends CommandSpec[Any, Unit, EditBudgetCommand, Unit]:
    def access = AccessRule.public[Any, EditBudgetCommand]
    override def whenDataChangedSinceSeen(conflict: Conflict[EditBudgetCommand]) =
      if conflict.changed(budgetLimit) then Reject(budgetChanged) else Overwrite
    def validate(args: EditBudgetCommand, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: EditBudgetCommand, db: TypedDb[Any]) = Nil

  final case class EditManyCommand(budgets: NonEmptyVector[Patch[BudgetDetails]])
      derives MarcelCodec

  final class Wrapper(val patch: Patch[BudgetDetails])

  object Wrapper:
    given Encoder[Wrapper] = Encoder[Patch[BudgetDetails]].contramap(_.patch)
    given Decoder[Wrapper] = Decoder[Patch[BudgetDetails]].map(Wrapper(_))

  final case class EditWrappedCommand(budgets: Wrapper) derives MarcelCodec

  opaque type Edits = List[Patch[BudgetDetails]]

  object Edits:
    def apply(patches: List[Patch[BudgetDetails]]): Edits = patches
    given Encoder[Edits] = Encoder.encodeList[Patch[BudgetDetails]]
    given Decoder[Edits] = Decoder.decodeList[Patch[BudgetDetails]]

  enum Change derives MarcelCodec:
    case Edit(budget: Patch[BudgetDetails])
    case Skip

  final case class EditNestedCommand(
      change: Change,
      other: Option[Patch[BudgetDetails]],
      byName: Map[String, Patch[BudgetDetails]],
      edits: Edits
  ) derives MarcelCodec

  object EditNested extends CommandSpec[Any, Unit, EditNestedCommand, Unit]:
    def access = AccessRule.public[Any, EditNestedCommand]
    override def whenDataChangedSinceSeen(conflict: Conflict[EditNestedCommand]) =
      Reject(budgetChanged)
    def validate(args: EditNestedCommand, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: EditNestedCommand, db: TypedDb[Any]) = Nil

  final case class OverwriteBudgetCommand(budget: Patch[BudgetDetails]) derives MarcelCodec

  object OverwriteBudgetCommand extends CommandSpec[Any, Unit, OverwriteBudgetCommand, Unit]:
    def access = AccessRule.public[Any, OverwriteBudgetCommand]
    override def whenDataChangedSinceSeen(conflict: Conflict[OverwriteBudgetCommand]) =
      Overwrite
    def validate(args: OverwriteBudgetCommand, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: OverwriteBudgetCommand, db: TypedDb[Any]) =
      List(EventDraft.updateEntity(args.budget))

  final case class EditUnlessRemovedCommand(budget: Patch[BudgetDetails]) derives MarcelCodec

  object EditUnlessRemovedCommand extends CommandSpec[Any, Unit, EditUnlessRemovedCommand, Unit]:
    def access = AccessRule.public[Any, EditUnlessRemovedCommand]
    override def whenDataChangedSinceSeen(conflict: Conflict[EditUnlessRemovedCommand]) =
      if conflict.kind == Conflict.Kind.Removed then Reject(budgetChanged) else Overwrite
    def validate(args: EditUnlessRemovedCommand, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: EditUnlessRemovedCommand, db: TypedDb[Any]) =
      List(EventDraft.updateEntity(args.budget))

  final case class EditBudgetsCommand(budgets: List[Patch[BudgetDetails]]) derives MarcelCodec

  object EditBudgetsCommand extends CommandSpec[Any, Unit, EditBudgetsCommand, Unit]:
    def access = AccessRule.public[Any, EditBudgetsCommand]
    override def whenDataChangedSinceSeen(conflict: Conflict[EditBudgetsCommand]) =
      Reject(budgetChanged)
    def validate(args: EditBudgetsCommand, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: EditBudgetsCommand, db: TypedDb[Any]) =
      args.budgets.map(EventDraft.updateEntity(_))

  abstract class GenericSpec[A: Encoder: Decoder] extends CommandSpec[Any, Unit, A, Unit]:
    def access = AccessRule.public[Any, A]
    def validate(args: A, db: TypedDb[Any], clock: Clock) = Nil

  object HiddenEditCommand extends GenericSpec[EditBudgetCommand]:
    def optimisticHint(args: EditBudgetCommand, db: TypedDb[Any]) =
      List(EventDraft.updateEntity(args.budget))

  object HiddenEdit extends PureHandler[Any, Unit, EditBudgetCommand](HiddenEditCommand)
  object EditUnlessRemoved
      extends PureHandler[Any, Unit, EditUnlessRemovedCommand](EditUnlessRemovedCommand)

  object RefusedEdit extends GenericSpec[EditBudgetCommand]:
    override def whenDataChangedSinceSeen(conflict: Conflict[EditBudgetCommand]) =
      Reject(budgetChanged)
    override def validate(args: EditBudgetCommand, db: TypedDb[Any], clock: Clock) =
      List(OperationError.Form("LOW_LIMIT", budgetChanged))
    def optimisticHint(args: EditBudgetCommand, db: TypedDb[Any]) = Nil

  object UnreachableEditCommand extends GenericSpec[EditBudgetCommand]:
    override def whenDataChangedSinceSeen(conflict: Conflict[EditBudgetCommand]) =
      Reject(budgetChanged)
    override def validate(args: EditBudgetCommand, db: TypedDb[Any], clock: Clock) =
      throw new AssertionError("validated an edit in conflict")
    def optimisticHint(args: EditBudgetCommand, db: TypedDb[Any]) = Nil

  object UnreachableEdit extends PureHandler[Any, Unit, EditBudgetCommand](UnreachableEditCommand)
  object CreateBudget extends PureHandler[Any, Unit, CreateBudgetCommand](CreateBudgetCommand)
  object EditBudget extends PureHandler[Any, Unit, EditBudgetCommand](EditBudgetCommand)
  object OverwriteBudget
      extends PureHandler[Any, Unit, OverwriteBudgetCommand](OverwriteBudgetCommand)
