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

  private val budgetErrorAtFoot: ValidationError =
    ValidationError.Form(
      ValidationCode.fromServer("BUDGET_BLOCKED"),
      TestMessages.text("Over the budget.")
    )

  private def speakers(form: FormHandle[SaveExpense]): List[Option[String]] =
    form.markedRefusals.map(_.speaker(_ => true))

  test("a refusal that names no field marks none"):
    assertEquals(MarkedRefusal.of(overBudget), None)

  test("each marked field holds the error, and the first one speaks"):
    val refusal = marked(overBudget.at(_.amount, _.overrideReason))
    assertEquals(refusal.errors, List(budgetErrorAt("amount"), budgetErrorAt("overrideReason")))
    assertEquals(refusal.speaker(_ => true), Some("amount"))

  test("one field speaks when the first one cannot show the message, and none when none can"):
    val refusal = marked(overBudget.at(_.amount, _.overrideReason, _.note))
    assertEquals(refusal.speaker(_ != "amount"), Some("overrideReason"))
    assertEquals(refusal.placedOutside(Set("overrideReason")).speaker(_ != "amount"), Some("note"))
    assertEquals(refusal.speaker(_ => false), None)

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
    val onSecond = form.withRefusalsOutside(Set("amount"))
    assertEquals(speakers(onSecond), List(Some("overrideReason")))
    val onFirst = onSecond.withRefusalsOutside(Set("overrideReason"))
    assertEquals(speakers(onFirst), List(Some("amount")))
    assertEquals(onSecond.errors, form.errors)
    assertEquals(onSecond.formErrors, Nil)

  test("a message is at the foot while the page hides its fields, and returns with them"):
    val form = refusedWith(overBudget.at(_.amount, _.overrideReason))
    val hidden = form.withRefusalsOutside(Set("amount", "overrideReason"))
    assertEquals(hidden.errors, Map.empty)
    assertEquals(hidden.formErrors, List(budgetErrorAtFoot))
    assertEquals(speakers(hidden), List(None))
    val shownAgain = hidden.withRefusalsOutside(Set.empty)
    assertEquals(shownAgain.errors, form.errors)
    assertEquals(shownAgain.formErrors, Nil)
    assertEquals(speakers(shownAgain), List(Some("amount")))

  test("a message at the foot is answered as a marked one: by its fields, not by another"):
    val general = ValidationError.Form(ValidationCode.fromServer("CLOSED"), TestMessages.text("No"))
    val hidden = FormHandle[SaveExpense](Locale.En)
      .withRefusals(List(marked(overBudget.at(_.amount))), List(general))
      .withRefusalsOutside(Set("amount"))
    assertEquals(hidden.formErrors, List(general, budgetErrorAtFoot))
    assertEquals(hidden.setDraft("note", "Dinner").formErrors, List(budgetErrorAtFoot))
    assertEquals(hidden.setDraft("amount", "10").formErrors, Nil)
    assertEquals(hidden.clearErrors.formErrors, Nil)

  test("a field of a refusal that the command left alone never moves to the general errors"):
    val technical = OperationError.Field("note", "REF_NOT_FOUND", TestMessages.text("No"))
    val form = refusedWith(Rejection.of[SaveExpense](technical), overBudget.at(_.amount))
    val hidden = form.withRefusalsOutside(Set("note"))
    assertEquals(hidden.errors, form.errors)
    assertEquals(hidden.formErrors, Nil)
    val customized = form.errors.view.mapValues(_.forall(form.isCustomized)).toMap
    assertEquals(customized, Map("note" -> false, "amount" -> true))

  test("an error the server gave is external until an edit answers it"):
    val form = refusedWith(overBudget.at(_.amount))
    assertEquals((form.hasExternalError("amount"), form.hasExternalError("note")), (true, false))
    assert(!form.setDraft("amount", "10").hasExternalError("amount"))
