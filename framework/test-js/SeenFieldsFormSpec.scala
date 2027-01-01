package marcel.test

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
import marcel.shell.*
import marcel.transport.SeenArgument
import marcel.ui.{Input, Select}
import marcel.values.DateInterval
import munit.FunSuite

import java.time.LocalDate

/** What a form without a `Patch` remembers about when it showed each field. */
class SeenFieldsFormSpec extends FunSuite:
  import SeenFieldsFormSpec.*

  override def beforeEach(context: BeforeEach): Unit = I18n.install(Messages.source)

  private val scan = HandleScan.derived[AppPage]

  private def shown(form: Form, at: String): Form =
    scan.transform(AppPage.Budget(Model(form)), HandleEvent.Shown(EventId(at))) match
      case AppPage.Budget(model) => model.save

  private def opened(limit: Int, at: String): Form =
    shown(SetBudget.form.reset.setValue(_.limit, limit).setValue(_.mode, "warn"), at)

  private def typed(form: Form, limit: String): Form =
    form.setInput(_.limit, Input.Observation(limit))

  private def sent(form: Form): (Form, ClientReqId, Map[String, SeenArgument]) =
    form.submit match
      case (saving, command @ PageEffect.Command(_, _, Some(reqId))) =>
        (saving, reqId, command.seen)
      case (rejected, other) => fail(s"expected a command, got $other with ${rejected.errors}")

  private def positions(form: Form): Map[String, String] =
    sent(form)._3.view.mapValues(_.at.value).toMap

  private def leftAlone(form: Form): Set[String] =
    sent(form)._3.filter(_._2.wasLeftAlone).keySet

  private def saved(form: Form): Form =
    val (saving, reqId, _) = sent(form)
    saving.confirm(reqId)

  private def deliberate(form: Form): Form =
    form.copy(editConflict =
      form.editConflict.map(open => open.copy(refusedAt = open.refusedAt.minusMillis(1500)))
    )

  private def refused(
      form: Form,
      kind: Conflict.Kind,
      changes: List[ConflictFacts.Change],
      newer: Map[String, Json] = Map.empty,
      compared: List[String] = List("days", "limit", "mode"),
      duringTheSave: Form => Form = identity
  ): Form =
    val (saving, reqId, _) = sent(form)
    val facts = ConflictFacts(kind, changes, ComparedArguments(EventId("e9"), compared, newer))
    shown(duringTheSave(saving).reject(reqId, facts.refusal(limitChanged)), "e10")

  private val limitOver800 =
    List(ConflictFacts.Change("limit", Some(500.asJson), 800.asJson))

  test("a save says when each field was filled; typing keeps it, filling again renews it"):
    val form = typed(opened(500, "e1"), "600")
    assertEquals(
      positions(shown(form, "e5")),
      Map("limit" -> "e1", "mode" -> "e1", "days" -> "e1")
    )
    val refilled = shown(form.setValue(_.limit, 700), "e5")
    assertEquals(positions(refilled)("limit"), "e5")
    assertEquals(positions(refilled)("mode"), "e1")
    val settled = opened(500, "e1")
    assert(shown(settled, "e5") eq settled)

  test("a field is left alone only while it holds the stored value the page put in it"):
    val form = opened(500, "e1")
    assertEquals(leftAlone(form), Set("limit", "mode"))
    assertEquals(leftAlone(typed(form, "600")), Set("mode"))
    assertEquals(leftAlone(typed(typed(form, "600"), "500")), Set("limit", "mode"))
    val blank = typed(shown(SetBudget.form, "e1").chooseValue(_.mode, "warn"), "500")
    assertEquals(leftAlone(blank), Set.empty)
    assertEquals(positions(blank), Map("limit" -> "e1", "mode" -> "e1", "days" -> "e1"))

  test("a field the page never filled rests on when the person first edits or picks it"):
    val blank = shown(SetBudget.form, "e1")
    val edited = shown(typed(blank, "800"), "e5")
    val form = shown(typed(edited.chooseValue(_.mode, "block"), "900"), "e7")
    assertEquals(positions(form), Map("limit" -> "e5", "mode" -> "e7", "days" -> "e1"))
    assertEquals(leftAlone(form), Set.empty)

  test("a value filled and sent in one step is not compared with the rows of an older view"):
    val form = opened(500, "e1").setValue(_.limit, 900)
    assertEquals(positions(form), Map("mode" -> "e1", "days" -> "e1"))

  test("a form filled and sent at once gets its own positions back when the save fails"):
    val (saving, reqId, _) =
      sent(SetBudget.form.clearOnConfirm.setValue(_.limit, 500).setValue(_.mode, "warn"))
    val failed = shown(shown(saving, "e1").fail(reqId), "e5")
    assertEquals(positions(failed)("limit"), "e1")

  test("choosing an option keeps when the field was filled, and the field is not left alone"):
    val form = opened(500, "e1")
    val chosen = List(
      form.setSelectInput(_.mode, Select.Observation(Right(Some("block")))),
      form.chooseValue(_.mode, "block")
    )
    chosen.foreach { form =>
      assertEquals(form.valueOf(_.mode), "block")
      assertEquals(positions(shown(form, "e5"))("mode"), "e1")
      assertEquals(leftAlone(form), Set("limit"))
    }

  test("after a save the form shows what it stored, and a field edited meanwhile does not"):
    val form = typed(opened(500, "e1"), "600")
    assertEquals(leftAlone(shown(saved(form), "e7")), Set("limit", "mode", "days"))
    assertEquals(positions(shown(saved(form), "e7"))("limit"), "e1")
    val (saving, reqId, _) = sent(form)
    val edited = typed(saving, "650").confirm(reqId)
    assertEquals(edited.valueOf(_.limit), "650")
    assertEquals(leftAlone(edited), Set("mode", "days"))

  test("a save that kept a newer value shows it, and picking the old one again is a change"):
    val (saving, reqId, _) = sent(typed(opened(500, "e1"), "600"))
    val kept = ComparedArguments(
      EventId("e9"),
      List("limit", "mode"),
      Map("mode" -> "block".asJson)
    )
    val form = scan.transform(
      AppPage.Budget(Model(saving)),
      HandleEvent.Confirm(reqId, Some(kept))
    ) match
      case AppPage.Budget(model) => shown(model.save, "e10")
    assertEquals(form.valueOf(_.mode), "block")
    assertEquals(form.valueOf(_.limit), "600")
    assertEquals(leftAlone(form), Set("limit", "mode", "days"))
    assertEquals(positions(form), Map("limit" -> "e9", "mode" -> "e9", "days" -> "e1"))
    val picked = form.chooseValue(_.mode, "warn")
    assertEquals(picked.valueOf(_.mode), "warn")
    assertEquals(leftAlone(picked), Set("limit", "days"))

  test("picking the value a field already shows counts as choosing it"):
    val form = opened(500, "e1").chooseValue(_.mode, "warn")
    assertEquals(leftAlone(form), Set("limit"))
    assertEquals(positions(form)("mode"), "e1")

  test("a newer value kept during an edit of its field stays hidden and the edit is a change"):
    val (saving, reqId, _) = sent(typed(opened(500, "e1"), "600"))
    val kept =
      ComparedArguments(EventId("e9"), List("limit", "mode"), Map("mode" -> "block".asJson))
    val form = saving.chooseValue(_.mode, "ignore").confirm(reqId, Some(kept))
    assertEquals(form.valueOf(_.mode), "ignore")
    assertEquals(positions(form)("mode"), "e1")
    assertEquals(leftAlone(form), Set("limit", "days"))

  test("a field the page filled during the save is left alone at its new value"):
    val (saving, reqId, _) = sent(typed(opened(500, "e1"), "600"))
    val filled = shown(saving.setValue(_.limit, 900).confirm(reqId), "e7")
    assertEquals(leftAlone(filled), Set("limit", "mode", "days"))
    assertEquals(positions(filled)("limit"), "e7")
    val stored = ComparedArguments(EventId("e9"), List("limit", "mode"), Map.empty)
    val during = shown(saving.setValue(_.limit, 900), "e7").confirm(reqId, Some(stored))
    assertEquals(positions(during), Map("limit" -> "e7", "mode" -> "e9", "days" -> "e1"))

  test("a form that clears on confirm gets its positions back when the save fails"):
    val (saving, reqId, _) = sent(opened(500, "e1").clearOnConfirm)
    val failed = shown(saving, "e5").fail(reqId)
    assertEquals(positions(failed)("limit"), "e1")

  test("a refused field keeps the person's text beside the current value"):
    val form = refused(typed(opened(500, "e1"), "600"), Conflict.Kind.Changed, limitOver800)
    assertEquals(form.valueOf(_.limit), "600")
    assertEquals(form.errorsOf(_.limit).map(error => t(error.message)), List("Current value: 800"))
    assertEquals(form.conflict.flatMap(_.seen(_.limit)), Some(500))
    assertEquals(form.conflict.flatMap(_.current(_.limit)), Some(800))
    assertEquals(form.conflictMessage, Some(limitChanged))
    assertEquals(form.submit._2, PageEffect.None)
    assertEquals(positions(deliberate(form))("limit"), "e9")
    assertEquals(typed(form, "650").conflict, None)
    assertEquals(positions(typed(form, "650"))("limit"), "e9")

  test("one call swaps the person's text for the current value"):
    val form = refused(typed(opened(500, "e1"), "600"), Conflict.Kind.Changed, limitOver800)
      .useCurrent(_.limit)
    assertEquals(form.valueOf(_.limit), "800")
    assertEquals(form.errorsOf(_.limit), Nil)
    assertEquals(form.conflict, None)
    assertEquals(form.openEditConflict, None)
    assertEquals(positions(form)("limit"), "e9")

  test("a refusal fills the fields the person left alone with the newer value"):
    val week = DateInterval.Exclusive
      .of(LocalDate.parse("2027-01-04"), LocalDate.parse("2027-01-11"))
      .toOption
      .get
    val form = refused(
      typed(opened(500, "e1"), "600"),
      Conflict.Kind.Changed,
      limitOver800,
      Map("mode" -> "block".asJson, "days" -> week.asJson)
    )
    assertEquals(form.valueOf(_.mode), "block")
    assertEquals(form.valueOf("days.start"), "2027-01-04")
    assertEquals(form.valueOf("days.end"), "2027-01-11")
    assertEquals(
      positions(deliberate(form)),
      Map("limit" -> "e9", "mode" -> "e9", "days" -> "e9")
    )

  test("a refusal renews what was compared, except a field edited during the save"):
    val form = refused(
      typed(opened(500, "e1"), "600"),
      Conflict.Kind.Changed,
      limitOver800,
      Map("mode" -> "block".asJson),
      compared = List("limit", "mode"),
      duringTheSave = _.chooseValue(_.mode, "ignore")
    )
    assertEquals(form.valueOf(_.mode), "ignore")
    assertEquals(
      positions(deliberate(form)),
      Map("limit" -> "e9", "mode" -> "e1", "days" -> "e1")
    )

  test("a deleted row leaves the form as it is, and saving again rests on the deletion"):
    val form = refused(typed(opened(500, "e1"), "600"), Conflict.Kind.Removed, Nil)
    assertEquals(form.valueOf(_.limit), "600")
    assertEquals(form.formErrors.map(_.message), List(limitChanged))
    assertEquals(form.conflict.map(_.kind), Some(Conflict.Kind.Removed))
    assertEquals(form.submit._2, PageEffect.None)
    assertEquals(
      positions(deliberate(form)),
      Map("limit" -> "e9", "mode" -> "e9", "days" -> "e9")
    )
    assertEquals(typed(form, "650").conflict, None)

object SeenFieldsFormSpec:
  type Form = CommandFormHandle[Any, Unit, SetBudget]

  val limitChanged = TestMessages.text("Someone else changed this limit.")

  final case class Model(save: Form)

  enum AppPage:
    case Budget(model: Model)

  final case class SetBudget(limit: Int, mode: String, days: Option[DateInterval.Exclusive])
      derives MarcelCodec

  object SetBudget extends CommandSpec[Any, Unit, SetBudget, Unit]:
    def access = AccessRule.public[Any, SetBudget]
    override def whenDataChangedSinceSeen(conflict: Conflict[SetBudget]) = Reject(limitChanged)
    def validate(args: SetBudget, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: SetBudget, db: TypedDb[Any]) = Nil
    def form: Form = CommandFormHandle.from[Any, Unit, SetBudget, Unit](SetBudget)
