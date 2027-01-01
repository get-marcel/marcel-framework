package marcel.test

import io.circe.Json
import marcel.codec.*
import marcel.core.*
import marcel.effects.Clock
import marcel.entity.*
import marcel.forms.*
import marcel.i18n.{I18n, Message, Messages, TestMessages, t}
import marcel.page.*
import marcel.policy.*
import marcel.read.*
import marcel.ui.FormUi
import munit.FunSuite
import tyrian.render

import java.time.Instant

import scala.compiletime.testing.typeCheckErrors

class WhenRejectedShowsSpec extends FunSuite:
  import WhenRejectedShowsSpec.*

  override def beforeEach(context: BeforeEach): Unit = I18n.install(Messages.source)

  private val amount = FormPath.select[SaveExpense, Int](_.amount)
  private val reason = FormPath.select[SaveExpense, Option[String]](_.overrideReason)

  private def refusedWith(errors: OperationError*): Form =
    val filled: Form = SaveExpense.form.setDraft("amount", "900").setDraft("note", "Lunch")
    val (sent, _) = filled.submit
    sent.reject(sent.lastReqId.get, errors.toList)

  // What the shell does after a drawing that showed every field but these.
  private def drawnWithout(form: Form, fields: String*): Form =
    form.fieldRefusal.fold(form)(form.unshown(_, fields.toSet))

  private def texts(errors: List[ValidationError]): List[String] =
    errors.map(error => t(error.message))

  private def fieldHtml(form: Form, field: FormPath[SaveExpense, ?]): String =
    FormUi.fieldErrorsPath[Nothing, SaveExpense, Any](form, field).render

  test("one refusal marks two fields and says its message once"):
    val form = refusedWith(budgetBlocked)
    assertEquals(texts(form.errorsOf(amount)), List("Over the budget."))
    assertEquals(texts(form.errorsOf(reason)), List("Over the budget."))
    assertEquals(form.formErrors, Nil)
    assert(fieldHtml(form, amount).contains("""role="alert""""))
    assert(!fieldHtml(form, reason).contains("""role="alert""""))
    assert(fieldHtml(form, reason).contains("sr-only"))

  test("editing either field answers the whole refusal"):
    val form = refusedWith(budgetBlocked)
    assertEquals(form.setDraft("amount", "10").errors, Map.empty)
    assertEquals(form.setDraft("overrideReason", "Party").errors, Map.empty)
    assertEquals(form.setDraft("note", "Dinner").errors.keySet, Set("amount", "overrideReason"))

  test("the message moves to the first field that the page shows"):
    val form = drawnWithout(refusedWith(budgetBlocked), "amount")
    assert(fieldHtml(form, reason).contains("""role="alert""""))
    assertEquals(form.formErrors, Nil)

  test("with no marked field on the page, the message joins the general errors"):
    val form = drawnWithout(refusedWith(budgetBlocked), "amount", "overrideReason")
    assertEquals(texts(form.formErrors), List("Over the budget."))
    assertEquals(form.errors, Map.empty)
    assertEquals(form.fieldRefusal, None)

  test("a hidden field is no defect when another one shows the message"):
    assertEquals(drawnWithout(refusedWith(budgetBlocked), "overrideReason").fieldRefusal, None)

  test("a hidden field that the command did not choose stays unexplained"):
    val technical = OperationError.Field("personId", "REF_NOT_FOUND", TestMessages.text("No"))
    val form = drawnWithout(refusedWith(technical), "personId")
    assert(form.fieldRefusal.isDefined)
    assertEquals(form.formErrors, Nil)

  test("the command changes a message and leaves other refusals alone"):
    val duplicate = OperationError.Form(FrameworkErrors.UniquenessViolation, TestMessages.text("x"))
    assertEquals(texts(refusedWith(duplicate).formErrors), List("Already saved."))
    val other = OperationError.Form("OTHER", TestMessages.text("Something else."))
    assertEquals(texts(refusedWith(other).formErrors), List("Something else."))

  test("two refusals keep their own fields and messages"):
    val form =
      refusedWith(budgetBlocked, OperationError.Field("note", "RUDE", TestMessages.text("Rude.")))
    assertEquals(texts(form.errorsOf(_.note)), List("Rude."))
    assertEquals(
      form.setDraft("note", "Ok").errors.keySet,
      Set("amount", "overrideReason")
    )

  test("two refusals the command turns into the same one are said once"):
    val twice = List(limit, OperationError.Form("LIMIT", TestMessages.text("Other limit.")))
    assertEquals(texts(refusedWith(twice*).formErrors), List("Over 500."))

  test(
    "edit conflicts, an outdated page, an unreachable server and defects do not reach the command"
  ):
    val elsewhere = List(
      OperationError.Conflict(None, FrameworkErrors.EditConflict, TestMessages.text("Changed.")),
      OperationError.Form(FrameworkErrors.OutdatedPage, TestMessages.text("Reload.")),
      OperationError.offline,
      OperationError.serverUnavailable,
      OperationError.Defect(DefectCode.InvalidArgs, None)
    )
    val shown = Rejection.shownBy(Loud, SaveExpense(1, None, ""), elsewhere)
    assertEquals(shown, elsewhere.map(Rejection.of[SaveExpense](_)))

  test("a command that throws shows the refusal as it came"):
    val shown = Rejection.shownBy(Throwing, SaveExpense(1, None, ""), List(budgetBlocked))
    assertEquals(shown, List(Rejection.of[SaveExpense](budgetBlocked)))

  test("a refusal keeps the original error"):
    val shown = Rejection.shownBy(SaveExpense, SaveExpense(1, None, ""), List(budgetBlocked))
    assertEquals(shown.map(_.error), List(budgetBlocked))

  test("a button shows the message, from the preview and from the server alike"):
    val action: ActionHandle[Any, Unit, SaveExpense] = SaveExpense.action
    val db = TypedDb.detached[Any](Map.empty)
    val (local, effect) = action.run(SaveExpense(-1, None, ""), None, db, ())
    assertEquals(effect, PageEffect.None)
    assertEquals(local.lastError.map(_.toString), Some("Over 500."))
    val (sent, _) = action.run(SaveExpense(1, None, ""), None, db, ())
    val refused = sent.reject(sent.lastReqId.get, List(limit))
    assertEquals(refused.lastError.map(_.toString), Some("Over 500."))

  test("a field of a Patch is marked by its path"):
    val rejection = Rejection
      .of[EditExpense](budgetBlocked)
      .at(FormPath.within[EditExpense](_.expense)(_.title))
      .at(_.isUrgent)
    assertEquals(rejection.fields, List("expense/title", "isUrgent"))

  test("only a field of the command can be marked"):
    assert(typeCheckErrors("Rejection.of[SaveExpense](budgetBlocked).at(_.amont)").nonEmpty)
    val computed = typeCheckErrors("Rejection.of[SaveExpense](budgetBlocked).at(_.amount + 1)")
    assert(computed.exists(_.message.contains("Select a field of SaveExpense")), computed)
    assert(typeCheckErrors("Rejection.of[SaveExpense](budgetBlocked).at()").nonEmpty)

object WhenRejectedShowsSpec:
  type Form = CommandFormHandle[Any, Unit, SaveExpense]

  val budgetBlocked: OperationError =
    OperationError.Conflict(None, "BUDGET_BLOCKED", TestMessages.text("Over the budget."))
  val limit: OperationError =
    OperationError.Form("LIMIT", TestMessages.text("Limit."))

  final case class SaveExpense(amount: Int, overrideReason: Option[String], note: String)
      derives MarcelCodec

  trait Spec extends CommandSpec[Any, Unit, SaveExpense, Unit]:
    def access = AccessRule.public[Any, SaveExpense]
    def validate(args: SaveExpense, db: TypedDb[Any], clock: Clock) =
      if args.amount < 0 then List(limit) else Nil
    def optimisticHint(args: SaveExpense, db: TypedDb[Any]): List[EventDraft] = Nil

  object SaveExpense extends Spec:
    override def whenRejectedShows(args: SaveExpense, rejection: Rejection[SaveExpense]) =
      rejection.code match
        case "BUDGET_BLOCKED" => rejection.at(_.amount, _.overrideReason)
        case "LIMIT" => rejection.withMessage(TestMessages.text("Over 500."))
        case FrameworkErrors.UniquenessViolation =>
          rejection.withMessage(TestMessages.text("Already saved."))
        case _ => rejection

  object Loud extends Spec:
    override def whenRejectedShows(args: SaveExpense, rejection: Rejection[SaveExpense]) =
      rejection.at(_.note).withMessage(TestMessages.text("Loud."))

  object Throwing extends Spec:
    override def whenRejectedShows(args: SaveExpense, rejection: Rejection[SaveExpense]) =
      throw IllegalStateException("broken")

  final case class Expense(
      id: RefTo[Expense],
      createdAt: Instant,
      updatedAt: Instant,
      title: String
  ) extends Entity[Expense] derives MarcelCodec, MarcelEntity

  final case class ExpenseDetails(title: String) extends PatchShape[Expense] derives PatchSchema

  final case class EditExpense(expense: Patch[ExpenseDetails], isUrgent: Boolean)
      derives MarcelCodec
