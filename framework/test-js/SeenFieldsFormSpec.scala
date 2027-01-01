package marcel.test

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
import marcel.transport.SeenPosition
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
    scan.transform(AppPage.Budget(Model(form)), HandleEvent.Shown(position(at))) match
      case AppPage.Budget(model) => model.save

  private def position(at: String): SeenPosition = SeenPosition(EventId(at), Nil)

  private def opened(limit: Int, at: String): Form =
    shown(SetBudget.form.reset.setValue(_.limit, limit).setValue(_.mode, "warn"), at)

  private def typed(form: Form, limit: String): Form =
    form.setInput(_.limit, Input.Observation(limit))

  private def sent(form: Form): (Form, ClientReqId, Map[String, SeenPosition]) =
    form.submit match
      case (saving, command @ PageEffect.Command(_, _, Some(reqId))) =>
        (saving, reqId, command.seen)
      case (rejected, other) => fail(s"expected a command, got $other with ${rejected.errors}")

  private def positions(form: Form): Map[String, String] =
    sent(form)._3.view.mapValues(_.at.value).toMap

  private def deliberate(form: Form): Form =
    form.copy(editConflict =
      form.editConflict.map(open => open.copy(refusedAt = open.refusedAt.minusMillis(1500)))
    )

  private def refused(
      form: Form,
      kind: Conflict.Kind,
      changes: List[ConflictFacts.Change],
      untouched: List[ConflictFacts.Untouched] = Nil
  ): Form =
    val (saving, reqId, _) = sent(form)
    val facts = ConflictFacts(kind, changes, untouched, EventId("e9"))
    shown(saving.reject(reqId, facts.refusal(limitChanged)), "e10")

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

  test("choosing an option keeps when the field was filled"):
    val chosen = opened(500, "e1").setSelectInput(_.mode, Select.Observation(Right(Some("block"))))
    assertEquals(chosen.valueOf(_.mode), "block")
    assertEquals(positions(shown(chosen, "e5"))("mode"), "e1")

  test("after a save the form rests on what it stored"):
    val (saving, reqId, _) = sent(typed(opened(500, "e1"), "600"))
    val (_, _, seen) = sent(shown(saving.confirm(reqId), "e7"))
    assertEquals(seen("limit"), SeenPosition(EventId("e1"), List(reqId)))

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
      List(
        ConflictFacts.Untouched("mode", "block".asJson),
        ConflictFacts.Untouched("days", week.asJson)
      )
    )
    assertEquals(form.valueOf(_.mode), "block")
    assertEquals(form.valueOf("days.start"), "2027-01-04")
    assertEquals(form.valueOf("days.end"), "2027-01-11")
    assertEquals(
      positions(deliberate(form)),
      Map("limit" -> "e9", "mode" -> "e9", "days" -> "e9")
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
