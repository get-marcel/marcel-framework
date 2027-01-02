package marcel.test

import java.time.Instant

import io.circe.Json
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.Clock
import marcel.entity.*
import marcel.forms.*
import marcel.i18n.{I18n, Messages, TestMessages, t}
import marcel.page.*
import marcel.policy.*
import marcel.read.*
import marcel.testkit.{TestDb, row}
import marcel.transport.SeenArgument
import marcel.ui.Input
import munit.FunSuite

class EditConflictFormSpec extends FunSuite:
  import EditConflictFormSpec.*

  override def beforeEach(context: BeforeEach): Unit = I18n.install(Messages.source)

  private type Form = CommandFormHandle[Any, Unit, EditPlanCommand]

  private val name = FormPath.within[EditPlanCommand](_.plan)(_.name)
  private val limit = FormPath.within[EditPlanCommand](_.plan)(_.limit)
  private val note = FormPath.within[EditPlanCommand](_.plan)(_.note)
  private val status = FormPath.within[EditPlanCommand](_.plan)(_.status)

  private val form: Form =
    CommandFormHandle.from[Any, Unit, EditPlanCommand, Unit](EditPlan).editing(_.plan, planId)

  private def refusedAgo(conflict: EditConflict): EditConflict =
    conflict.copy(refusedAt = conflict.refusedAt.minusMillis(1500))

  // Unlike the second click of a double click.
  private def deliberate(form: Form): Form =
    form.copy(editConflict = form.editConflict.map(refusedAgo))

  private def dbWith(plan: Plan): TypedDb[Any] =
    TestDb.of[(plans: Plan, others: Other)](row(plan))

  private def open(form: Form, plan: Plan): Form =
    form.bind(dbWith(plan)) match
      case SliceOne.Found(bound) => bound
      case other => fail(s"Expected an open form, got $other")

  private def typed(form: Form, field: String, raw: String): Form =
    form.setInput(field, Input.Observation(raw))

  private def sent(form: Form, plan: Plan): (Form, ClientReqId, Json) =
    form.submit(None, dbWith(plan), ()) match
      case (sent, PageEffect.Command(_, args: EditPlanCommand, Some(reqId))) =>
        (sent, reqId, (args: EditPlanCommand).plan.asJson)
      case (rejected, other) => fail(s"Expected a command, got $other with ${rejected.errors}")

  private def seenIn(patch: Json): Json =
    patch.hcursor.downField("seen").focus.getOrElse(Json.Null)

  private def refused[B](form: Form, reqId: ClientReqId, field: FormPath[EditPlanCommand, B]) =
    form.reject(
      reqId,
      List(OperationError.Conflict(Some(field.name), FrameworkErrors.EditConflict, planChanged))
    )

  private def messages[B](form: Form, field: FormPath[EditPlanCommand, B]): List[String] =
    form.errorsOf(field).map(error => t(error.message))

  test("a save carries the value each field showed before its first edit"):
    val edited = typed(open(form, plan("A")), name.name, "mine")
    val stillEditing = typed(open(edited, plan("B")), name.name, "mine too")
    val withNote = typed(stillEditing, note.name, "n")
    val (_, _, patch) = sent(withNote, plan("B"))
    assertEquals(seenIn(patch), Json.obj("name" -> "A".asJson, "note" -> Json.Null))

  test("a refused field names the current value, and saving again confirms over it"):
    val (saving, reqId, _) = sent(typed(open(form, plan("A")), name.name, "mine"), plan("A"))
    val conflicted = refused(saving, reqId, name)
    val beforeItArrives = open(conflicted, plan("A"))
    assertEquals(
      messages(beforeItArrives, name),
      List("This value changed while you were editing.")
    )
    val shown = open(conflicted, plan("B"))
    assertEquals(shown.valueOf(name.name), "mine")
    assertEquals(messages(shown, name), List("Current value: B"))
    val (_, _, patch) = sent(deliberate(shown), plan("B"))
    assertEquals(seenIn(patch), Json.obj("name" -> "B".asJson))

  test("the page reads the conflict and puts the current value back with one call"):
    val edited = typed(typed(open(form, plan("A")), name.name, "mine"), limit.name, "7")
    val (saving, reqId, _) = sent(edited, plan("A"))
    val facts = ConflictFacts(
      Conflict.Kind.Changed,
      List(
        ConflictFacts.Change(name.name, Some("A".asJson), "B".asJson),
        ConflictFacts.Change(limit.name, Some(1.asJson), 3.asJson)
      ),
      ComparedArguments(EventId("e9"), Nil, Map.empty)
    )
    val conflicted = open(saving.reject(reqId, facts.refusal(planChanged)), plan("B"))
    val conflict = conflicted.conflict.get
    assertEquals(conflict.seen(name), Some("A"))
    assertEquals(conflict.current(name), Some("B"))
    assertEquals(conflict.changed(note), false)
    assertEquals(conflicted.conflictMessage, Some(planChanged))
    assertEquals(conflicted.formErrors.map(_.message), List(planChanged))
    assertEquals(conflicted.useCurrent(note), conflicted)
    val settled = open(conflicted.useCurrent(name), plan("B"))
    assertEquals(settled.valueOf(name.name), "B")
    assertEquals(settled.valueOf(limit.name), "7")
    assertEquals(settled.conflict.map(_.changed(name)), Some(false))
    assertEquals(settled.conflict.map(_.changed(limit)), Some(true))
    assertEquals(typed(settled, limit.name, "8").conflict, None)

  test("the page reads the current value of a conflict from the row, as the next save does"):
    val edited = typed(open(form, plan("A")), name.name, "mine")
    val (saving, reqId, _) = sent(typed(edited, note.name, "n"), plan("A"))
    val facts = ConflictFacts(
      Conflict.Kind.Changed,
      List(
        ConflictFacts.Change(name.name, Some("A".asJson), "B".asJson),
        ConflictFacts.Change(note.name, Some(Json.Null), "other".asJson)
      ),
      ComparedArguments(EventId("e9"), Nil, Map.empty)
    )
    val conflicted = saving.reject(reqId, facts.refusal(planChanged))
    assertEquals(open(conflicted, plan("A")).conflict.flatMap(_.current(name)), Some("B"))
    val now = open(conflicted, plan("C").copy(note = Some("newest")))
    assertEquals(now.conflict.flatMap(_.current(name)), Some("C"))
    assertEquals(now.conflict.flatMap(_.current(note)), Some(Some("newest")))
    assertEquals(now.conflict.flatMap(_.seen(name)), Some("A"))
    val (_, _, patch) = sent(deliberate(now), plan("C").copy(note = Some("newest")))
    assertEquals(seenIn(patch), Json.obj("name" -> "C".asJson, "note" -> "newest".asJson))

  private def dbAt(position: String, name: String): TypedDb[Any] =
    CommittedState(dbWith(plan(name)).rawDb, EventId(position), log = None).db

  private def openAt(form: Form, position: String, name: String): Form =
    form.bind(dbAt(position, name)).toOption.getOrElse(fail("Expected an open form"))

  private def positionsSent(form: Form, db: TypedDb[Any]): Map[String, String] =
    form.submit(None, db, ())._2 match
      case command @ PageEffect.Command(_, _, _) => command.seen.map(_ -> _.at.value)
      case other => fail(s"Expected a command, got $other")

  test("a save names the position of the row each field showed before its first edit"):
    val edited = typed(openAt(form, "e1", "A"), name.name, "mine")
    val withNote = typed(openAt(edited, "e2", "B"), note.name, "n")
    assertEquals(
      positionsSent(withNote, dbAt("e3", "C")),
      Map(name.name -> "e1", note.name -> "e2")
    )
    assertEquals(
      positionsSent(typed(open(form, plan("A")), name.name, "mine"), dbWith(plan("A"))),
      Map.empty[String, String]
    )

  test("the save that confirms over a conflict names the row that brought the newer value"):
    val edited = typed(openAt(form, "e1", "A"), name.name, "mine")
    val (saving, effect) = edited.submit(None, dbAt("e1", "A"), ())
    val conflicted = deliberate(openAt(refused(saving, reqIdOf(effect), name), "e2", "B"))
    assertEquals(positionsSent(conflicted, dbAt("e2", "B")), Map(name.name -> "e2"))

  test("a field edited again while its save is in flight rests on the saved value, not a position"):
    val edited = typed(openAt(form, "e1", "A"), name.name, "B")
    val (saving, effect) = edited.submit(None, dbAt("e1", "A"), ())
    val retyped = typed(openAt(saving, "e1", "B"), name.name, "C")
    val saved = retyped.confirm(reqIdOf(effect))
    assertEquals(positionsSent(saved, dbAt("e3", "B")), Map.empty[String, String])

  test("a form that clears on confirm gets back the position its edit rested on"):
    val edited = typed(openAt(form.clearOnConfirm, "e1", "A"), name.name, "mine")
    val (saving, effect) = edited.submit(None, dbAt("e1", "A"), ())
    val failed = openAt(saving, "e2", "B").fail(reqIdOf(effect))
    assertEquals(positionsSent(failed, dbAt("e2", "B")), Map(name.name -> "e1"))

  test("a value the person saw only in a preview is sent, as no position holds it"):
    val previewed = dbAt("e1", "A").previewing(dbWith(plan("B")).rawDb)
    val opened = form.bind(previewed).toOption.get
    val edited = typed(typed(opened, name.name, "mine"), note.name, "n")
    assertEquals(positionsSent(edited, previewed), Map(note.name -> "e1"))
    val (_, _, patch) = sent(edited, plan("A"))
    assertEquals(seenIn(patch), Json.obj("name" -> "B".asJson, "note" -> Json.Null))

  test("an edit of an ephemeral row names no position, as the log never held the row"):
    val pointer = Pointer(RefTo[Pointer]("c-1"), Instant.EPOCH, Instant.EPOCH, 1)
    val rows = TestDb.of[(pointers: Pointer, others: Other)](row(pointer)).rawDb
    val edited = CommandFormHandle
      .from[Any, Unit, MovePointerCommand, Unit](MovePointer)
      .editing(_.pointer, pointer.id)
      .setInput("pointer/x", Input.Observation("3"))
    edited.submit(None, CommittedState(rows, EventId("e1"), log = None).db, ())._2 match
      case command @ PageEffect.Command(_, args: MovePointerCommand, _) =>
        assertEquals(command.seen, Map.empty[String, SeenArgument])
        assertEquals(seenIn(args.pointer.asJson), Json.obj("x" -> 1.asJson))
      case other => fail(s"Expected a command, got $other")

  private def reqIdOf(effect: PageEffect[?, ?, ?]): ClientReqId = effect match
    case PageEffect.Command(_, _, Some(reqId)) => reqId
    case other => fail(s"Expected a command, got $other")

  test("beside a patch, a plain argument the page filled with its default is left alone"):
    val mixed = CommandFormHandle
      .from[Any, Unit, EditAndTell, Unit](EditAndTell)
      .editing(_.plan, planId)
      .setValue(_.message, None)
      .setValue(_.copies, 1)
      .shownAt(EventId("e1"))
    val edited = mixed.setInput("plan/name", Input.Observation("mine"))
    def leftAlone(form: CommandFormHandle[Any, Unit, EditAndTell]): Set[String] =
      form.submit(None, dbWith(plan("A")), ())._2 match
        case command @ PageEffect.Command(_, _, _) => command.seen.filter(_._2.wasLeftAlone).keySet
        case other => fail(s"Expected a command, got $other")
    assertEquals(leftAlone(edited), Set("message", "copies"))
    val picked = edited.chooseValue(_.copies, 1)
    assertEquals(leftAlone(picked), Set("message"))

  test("the second click of a double click confirms nothing, a later save does"):
    val edited = typed(open(form, plan("A")), name.name, "mine")
    val (saving, reqId, _) = sent(edited, plan("A"))
    val shown = open(refused(saving, reqId, name), plan("B"))
    val (ignored, effect) = shown.submit(None, dbWith(plan("B")), ())
    assertEquals(effect, PageEffect.None)
    assertEquals(messages(ignored, name), List("Current value: B"))
    val (_, _, patch) = sent(deliberate(ignored), plan("B"))
    assertEquals(seenIn(patch), Json.obj("name" -> "B".asJson))

  test("a save stopped by an invalid field keeps the conflict of another one on screen"):
    val edited = typed(typed(open(form, plan("A")), name.name, "mine"), limit.name, "7")
    val (saving, reqId, _) = sent(edited, plan("A"))
    val conflicted = typed(open(refused(saving, reqId, name), plan("B")), limit.name, "many")
    val (stopped, effect) = deliberate(conflicted).submit(None, dbWith(plan("B")), ())
    assertEquals(effect, PageEffect.None)
    assertEquals(stopped.errors.keySet, Set(name.name, limit.name))
    assertEquals(messages(stopped, name), List("Current value: B"))
    assertEquals(stopped.openEditConflict, Some(reqId))
    val (confirming, _, patch) = sent(typed(stopped, limit.name, "8"), plan("B"))
    assertEquals(seenIn(patch), Json.obj("limit" -> 1.asJson, "name" -> "B".asJson))
    assertEquals(confirming.openEditConflict, None)

  test("an edit set before the first bind is sent with what the row showed at that bind"):
    val early = open(form.setDraft(name.name, "mine"), plan("A"))
    val (_, _, patch) = sent(early, plan("B"))
    assertEquals(seenIn(patch), Json.obj("name" -> "A".asJson))

  test("the second click on a refused row action does nothing, another row or a later click runs"):
    type RenamePlan = ActionHandle[Any, Unit, EditPlanCommand]
    def ran(action: RenamePlan, row: Plan): (RenamePlan, Option[ClientReqId]) =
      val patch = Patch.fromRow[PlanDetails](row).set(_.name, "mine")
      action.run(EditPlanCommand(patch), None, dbWith(row), ()) match
        case (sent, PageEffect.Command(_, _, reqId)) => (sent, reqId)
        case (kept, _) => (kept, None)
    val (running, reqId) = ran(EditPlan.action, plan("A"))
    val refusal =
      OperationError.Conflict(Some(name.name), FrameworkErrors.EditConflict, planChanged)
    val conflicted = running.reject(reqId.get, List(refusal))
    assertEquals(conflicted.lastError, Some("Someone else changed this plan."))
    val (ignored, second) = ran(conflicted, plan("B"))
    assertEquals(second, None)
    assertEquals(ignored, conflicted)
    assert(ran(conflicted, plan("B").copy(id = RefTo[Plan]("p-2")))._2.isDefined)
    val later: RenamePlan =
      conflicted.copy(editConflict = conflicted.editConflict.map(refusedAgo))
    assert(ran(later, plan("B"))._2.isDefined)

  test("typing back the original value, or the newer one, leaves nothing to save"):
    val edited = typed(open(form, plan("A")), name.name, "mine")
    val restored = typed(open(edited, plan("B")), name.name, "A")
    assertEquals(restored.hasEdits, false)
    val (unsent, effect) = restored.submit(None, dbWith(plan("B")), ())
    assertEquals(effect, PageEffect.None)
    assertEquals(unsent.valueOf(name.name), "B")
    val (saving, reqId, _) = sent(edited, plan("A"))
    val accepted = typed(open(refused(saving, reqId, name), plan("B")), name.name, "B")
    assertEquals(accepted.hasEdits, false)
    assertEquals(accepted.openEditConflict, None)

  test("editing a refused field again rests on the value the person was shown"):
    val (saving, reqId, _) = sent(typed(open(form, plan("A")), name.name, "mine"), plan("A"))
    val again = typed(open(refused(saving, reqId, name), plan("B")), name.name, "ours")
    assertEquals(messages(again, name), Nil)
    val (_, _, patch) = sent(open(again, plan("C")), plan("C"))
    assertEquals(seenIn(patch), Json.obj("name" -> "B".asJson))

  test("a number, an emptied field and an enum each say their current value"):
    val before = plan("A").copy(note = Some("n"))
    val edits = typed(
      typed(typed(open(form, before), limit.name, "7"), note.name, "x"),
      status.name,
      "Closed"
    )
    val (saving, reqId, _) = sent(edits, before)
    val conflicted = saving.reject(
      reqId,
      List(limit.name, note.name, status.name).map(field =>
        OperationError.Conflict(Some(field), FrameworkErrors.EditConflict, planChanged)
      )
    )
    val now = open(conflicted, before.copy(limit = 9, note = None, status = PlanStatus.Paused))
    assertEquals(messages(now, limit), List("Current value: 9"))
    assertEquals(messages(now, note), List("This field was emptied while you were editing."))
    assertEquals(messages(now, status), List("Current value: Paused"))

  test("a field edited again while its save is in flight rests on the saved value"):
    val (saving, reqId, _) = sent(typed(open(form, plan("A")), name.name, "B"), plan("A"))
    val retyped = typed(open(saving, plan("B")), name.name, "C")
    val (_, _, patch) = sent(open(retyped.confirm(reqId), plan("B")), plan("B"))
    assertEquals(seenIn(patch), Json.obj("name" -> "B".asJson))

  test("a form that clears on confirm gets its edit and what it rested on back"):
    val clearing = typed(open(form.clearOnConfirm, plan("A")), name.name, "mine")
    val (saving, reqId, _) = sent(clearing, plan("A"))
    val failed = open(saving, plan("B")).fail(reqId)
    val (_, _, patch) = sent(open(failed, plan("B")), plan("B"))
    assertEquals(seenIn(patch), Json.obj("name" -> "A".asJson))

object EditConflictFormSpec:
  val planId: RefTo[Plan] = RefTo[Plan]("p-1")
  val planChanged = TestMessages.text("Someone else changed this plan.")

  enum PlanStatus derives EnumCodec:
    case Open, Paused, Closed

  final case class Plan(
      id: RefTo[Plan],
      createdAt: Instant,
      updatedAt: Instant,
      name: String,
      limit: Int,
      note: Option[String],
      status: PlanStatus
  ) extends Entity[Plan] derives MarcelCodec, MarcelEntity

  final case class Other(id: RefTo[Other], createdAt: Instant, updatedAt: Instant)
      extends Entity[Other] derives MarcelCodec, MarcelEntity

  @ephemeral
  final case class Pointer(id: RefTo[Pointer], createdAt: Instant, updatedAt: Instant, x: Int)
      extends Entity[Pointer] derives MarcelCodec, MarcelEntity

  final case class PointerPlace(x: Int) extends PatchShape[Pointer] derives PatchSchema

  final case class MovePointerCommand(pointer: Patch[PointerPlace]) derives MarcelCodec

  object MovePointer extends CommandSpec[Any, Unit, MovePointerCommand, Unit]:
    def access = AccessRule.public[Any, MovePointerCommand]
    override def whenDataChangedSinceSeen(conflict: Conflict[MovePointerCommand]) =
      Reject(planChanged)
    def validate(args: MovePointerCommand, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: MovePointerCommand, db: TypedDb[Any]) =
      List(EventDraft.updateEntity(args.pointer))

  def plan(name: String): Plan =
    Plan(planId, Instant.EPOCH, Instant.EPOCH, name, 1, None, PlanStatus.Open)

  final case class PlanDetails(name: String, limit: Int, note: Option[String], status: PlanStatus)
      extends PatchShape[Plan] derives PatchSchema

  final case class EditPlanCommand(plan: Patch[PlanDetails]) derives MarcelCodec

  final case class EditAndTell(
      plan: Patch[PlanDetails],
      message: Option[String],
      copies: Int = 1
  ) derives MarcelCodec

  object EditAndTell extends CommandSpec[Any, Unit, EditAndTell, Unit]:
    def access = AccessRule.public[Any, EditAndTell]
    override def whenDataChangedSinceSeen(conflict: Conflict[EditAndTell]) = Reject(planChanged)
    def validate(args: EditAndTell, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: EditAndTell, db: TypedDb[Any]) =
      List(EventDraft.updateEntity(args.plan))

  object EditPlan extends CommandSpec[Any, Unit, EditPlanCommand, Unit]:
    def access = AccessRule.public[Any, EditPlanCommand]
    override def whenDataChangedSinceSeen(conflict: Conflict[EditPlanCommand]) = Reject(planChanged)
    def validate(args: EditPlanCommand, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: EditPlanCommand, db: TypedDb[Any]) =
      List(EventDraft.updateEntity(args.plan))
