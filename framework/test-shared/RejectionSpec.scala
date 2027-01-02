package marcel.test

import java.time.Instant

import marcel.codec.*
import marcel.core.*
import marcel.effects.Clock
import marcel.entity.*
import marcel.forms.FormPath
import marcel.i18n.{CopyText, FrameworkCopy, Message, TestMessages}
import marcel.policy.*
import marcel.read.TypedDb
import munit.FunSuite

import scala.compiletime.testing.typeCheckErrors

class RejectionSpec extends FunSuite:
  import RejectionSpec.*

  private val args = SaveExpense(1, None, "")
  private val blocked = Rejection.of[SaveExpense](budgetBlocked)

  private def shownBy(spec: Spec, errors: OperationError*): List[Rejection[SaveExpense]] =
    Rejection.shownBy(spec, args, errors.toList, (hookName, failure) => fail(hookName, failure))

  test("a refusal starts with the message, the field and the code of its error"):
    val note = OperationError.Field("note", "RUDE", TestMessages.text("Rude."))
    val rejection = Rejection.of[SaveExpense](note)
    assertEquals(
      (rejection.code, rejection.message, rejection.fields, rejection.isCustomized),
      ("RUDE", TestMessages.text("Rude."), List("note"), false)
    )

  test("at marks fields in place of the refusal's own, and a second call adds more"):
    val note = OperationError.Field("note", "RUDE", TestMessages.text("Rude."))
    val rejection = Rejection.of[SaveExpense](note).at(_.amount)
    assertEquals((rejection.fields, rejection.isCustomized), (List("amount"), true))
    assertEquals(
      rejection.at(_.overrideReason, _.amount).fields,
      List("amount", "overrideReason")
    )

  test("a field of a Patch is marked by its path"):
    val rejection = Rejection
      .of[EditExpense](budgetBlocked)
      .at(FormPath.within[EditExpense](_.expense)(_.title))
      .at(_.isUrgent)
    assertEquals(rejection.fields, List("expense/title", "isUrgent"))

  test("a new message keeps the fields and the original error"):
    val copy: CopyText[EmptyTuple] = FrameworkCopy.saveFailed
    val rejection = blocked.at(_.amount).withMessage(copy)
    assertEquals(
      (rejection.message, rejection.fields, rejection.error, rejection.isCustomized),
      (Message(copy), List("amount"), budgetBlocked, true)
    )

  test("only a field of the command can be marked"):
    assert(typeCheckErrors("Rejection.of[SaveExpense](budgetBlocked).at(_.amont)").nonEmpty)
    val computed = typeCheckErrors("Rejection.of[SaveExpense](budgetBlocked).at(_.amount + 1)")
    assert(computed.exists(_.message.contains("Select a field of SaveExpense")), computed)
    assert(typeCheckErrors("Rejection.of[SaveExpense](budgetBlocked).at()").nonEmpty)
    val wholePatch = typeCheckErrors("Rejection.of[EditExpense](budgetBlocked).at(_.expense)")
    assert(wholePatch.exists(_.message.contains("FormPath.within[EditExpense](_.expense)")))

  test("the command chooses what shows, and a refusal it leaves alone stays as it came"):
    val other = OperationError.Form("OTHER", TestMessages.text("Something else."))
    assertEquals(
      shownBy(SaveExpense, budgetBlocked, other),
      List(blocked.at(_.amount, _.overrideReason), Rejection.of[SaveExpense](other))
    )

  test("two refusals the command turns into the same one are said once"):
    val month = OperationError.Form("MONTH_LIMIT", TestMessages.text("Other limit."))
    assertEquals(
      shownBy(SaveExpense, limit, month),
      List(Rejection.of[SaveExpense](limit).withMessage(TestMessages.text("Over 500.")))
    )

  test("two refusals the command leaves alone both show, even when they are equal"):
    val other = OperationError.Form("OTHER", TestMessages.text("Something else."))
    assertEquals(shownBy(SaveExpense, other, other), List.fill(2)(Rejection.of[SaveExpense](other)))

  List(
    OperationError.Conflict(None, FrameworkErrors.EditConflict, TestMessages.text("Changed.")),
    OperationError.Form(FrameworkErrors.OutdatedPage, TestMessages.text("Reload.")),
    OperationError.offline,
    OperationError.serverUnavailable,
    OperationError.Form(FrameworkErrors.CommandHttpError, TestMessages.text("HTTP 500")),
    OperationError.Conflict(None, FrameworkErrors.InvariantThrew, TestMessages.text("Broken.")),
    OperationError.Form(FrameworkErrors.WriteConstraintThrew, TestMessages.text("Broken.")),
    OperationError.Form(FrameworkErrors.FileUploadFailed, TestMessages.text("Try again.")),
    OperationError.Conflict(None, FrameworkErrors.FileUploadConflict, TestMessages.text("Again.")),
    OperationError.Form(FrameworkErrors.ReferencedEntityPending, TestMessages.text("Wait.")),
    OperationError.Defect(DefectCode.InvalidArgs, None)
  ).foreach { error =>
    test(s"${error.code} does not reach the command, and a rule beside it does"):
      assertEquals(
        shownBy(Loud, error, limit),
        List(
          Rejection.of[SaveExpense](error),
          Rejection.of[SaveExpense](limit).at(_.note).withMessage(TestMessages.text("Loud."))
        )
      )
  }

  test("a command that throws shows the refusal as it came and reports the failure"):
    var reported = List.empty[(String, String)]
    val shown = Rejection.shownBy(
      Throwing,
      args,
      List(budgetBlocked),
      (hookName, failure) => reported :+= (hookName, failure.getMessage)
    )
    assertEquals(shown, List(blocked))
    assertEquals(reported, List(("Throwing.whenRejectedShows", "broken")))

object RejectionSpec:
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
        case "LIMIT" | "MONTH_LIMIT" => rejection.withMessage(TestMessages.text("Over 500."))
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
