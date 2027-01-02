package marcel.test

import marcel.core.{OperationError, Rejection}
import marcel.forms.*
import marcel.i18n.{Locale, TestMessages}
import marcel.schema.FormHandle
import munit.FunSuite

class MarkedRefusalSpec extends FunSuite:
  import RejectionSpec.*

  private val overBudget = Rejection.of[SaveExpense](budgetBlocked)

  private def marked(rejection: Rejection[SaveExpense]): MarkedRefusal =
    MarkedRefusal.of(rejection).get

  private def refusedWith(rejections: Rejection[SaveExpense]*): FormHandle[SaveExpense] =
    FormHandle[SaveExpense](Locale.En)
      .setDraft("amount", "900")
      .setDraft("note", "Lunch")
      .withRefusals(rejections.toList.map(marked), Nil)

  private def budgetErrorAt(field: String): ValidationError =
    ValidationError.Field(
      field,
      ValidationCode.fromServer("BUDGET_BLOCKED"),
      TestMessages.text("Over the budget.")
    )

  private def speakers(form: FormHandle[SaveExpense]): List[String] =
    form.markedRefusals.map(_.speaker)

  test("a refusal that names no field marks none"):
    assertEquals(MarkedRefusal.of(overBudget), None)

  test("each marked field holds the error, and the first one speaks"):
    val refusal = marked(overBudget.at(_.amount, _.overrideReason))
    assertEquals(refusal.errors, List(budgetErrorAt("amount"), budgetErrorAt("overrideReason")))
    assertEquals(refusal.speaker, "amount")

  test("a refused form has the errors of its marked fields and the general ones"):
    val general = ValidationError.Form(ValidationCode.fromServer("CLOSED"), TestMessages.text("No"))
    val form = FormHandle[SaveExpense](Locale.En)
      .withRefusals(List(marked(overBudget.at(_.amount, _.overrideReason))), List(general))
    assertEquals(
      form.errors,
      Map(
        "amount" -> List(budgetErrorAt("amount")),
        "overrideReason" -> List(budgetErrorAt("overrideReason"))
      )
    )
    assertEquals(form.errorsOf(_.amount), List(budgetErrorAt("amount")))
    assertEquals(form.formErrors, List(general))

  test("editing either field answers the whole refusal, and another field does not"):
    val form = refusedWith(overBudget.at(_.amount, _.overrideReason))
    assertEquals(form.setDraft("amount", "10").errors, Map.empty)
    assertEquals(form.setDraft("overrideReason", "Party").errors, Map.empty)
    assertEquals(form.setDraft("note", "Dinner").errors.keySet, Set("amount", "overrideReason"))

  test("two refusals with the same text that share a field are answered apart"):
    val form = refusedWith(
      overBudget.at(_.amount, _.overrideReason),
      overBudget.at(_.overrideReason, _.note)
    )
    assertEquals(form.errorsOf(_.overrideReason), List(budgetErrorAt("overrideReason")))
    assertEquals(form.setDraft("amount", "10").errors.keySet, Set("overrideReason", "note"))

  test("a field that gets an error of its own ends the whole refusal"):
    val form = refusedWith(overBudget.at(_.amount, _.overrideReason))
    val own = ValidationError.Field("amount", ValidationCode.MustBePositive)
    assertEquals(form.validateField("amount", List(own)).errors, Map("amount" -> List(own)))
    assertEquals(
      form.rejectSelect("amount").errors,
      Map("amount" -> List(ValidationError.Field("amount", ValidationCode.InvalidSelectValue)))
    )
    assertEquals(form.validateField("amount", Nil).errors, form.errors)

  test("the first field that the page shows speaks, at each drawing"):
    val form = refusedWith(overBudget.at(_.amount, _.overrideReason))
    val onSecond = form.spokenOutside(Set("amount"))
    assertEquals(speakers(onSecond), List("overrideReason"))
    assertEquals(speakers(onSecond.spokenOutside(Set("overrideReason"))), List("amount"))
    assertEquals(onSecond.errors, form.errors)

  test("with no marked field on the page, a chosen message joins the general errors"):
    val form = refusedWith(overBudget.at(_.amount, _.overrideReason))
      .spokenOutside(Set("amount", "overrideReason"))
    assertEquals(form.errors, Map.empty)
    assertEquals(
      form.formErrors,
      List(
        ValidationError.Form(
          ValidationCode.fromServer("BUDGET_BLOCKED"),
          TestMessages.text("Over the budget.")
        )
      )
    )

  test("a field that the command did not choose never moves to the general errors"):
    val technical = OperationError.Field("note", "REF_NOT_FOUND", TestMessages.text("No"))
    val form = refusedWith(Rejection.of[SaveExpense](technical), overBudget.at(_.amount))
    val moved = form.spokenOutside(Set("note"))
    assertEquals(moved.errors, form.errors)
    assertEquals(moved.formErrors, Nil)
    val chosen = form.errors.view.mapValues(_.forall(form.isChosen)).toMap
    assertEquals(chosen, Map("note" -> false, "amount" -> true))

  test("an error the server gave is external until an edit answers it"):
    val form = refusedWith(overBudget.at(_.amount))
    assertEquals((form.hasExternalError("amount"), form.hasExternalError("note")), (true, false))
    assert(!form.setDraft("amount", "10").hasExternalError("amount"))
