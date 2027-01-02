package marcel.test

import marcel.core.*
import marcel.forms.*
import marcel.i18n.{I18n, Messages, TestMessages, t}
import marcel.page.*
import marcel.read.TypedDb
import marcel.shell.MarcelTyrianApp
import marcel.ui.{FormUi, Select, SelectError}
import munit.FunSuite
import tyrian.render

class WhenRejectedShowsSpec extends FunSuite:
  import RejectionSpec.*

  private type Form = CommandFormHandle[Any, Unit, SaveExpense]

  override def beforeEach(context: BeforeEach): Unit = I18n.install(Messages.source)

  private val amount = FormPath.select[SaveExpense, Int](_.amount)
  private val reason = FormPath.select[SaveExpense, Option[String]](_.overrideReason)

  private def refusedWith(errors: OperationError*): Form =
    val filled: Form = SaveExpense.form.setDraft("amount", "900").setDraft("note", "Lunch")
    val (sent, _) = filled.submit
    sent.reject(sent.lastReqId.get, errors.toList)

  private def drawnWith(form: Form, fields: FormPath[SaveExpense, ?]*): Form =
    var next = form
    val deliver: List[FieldRefusals.UnshownFields] => Unit = found =>
      next = found.foldLeft(next)((form, unshown) => form.unshown(unshown.refusal, unshown.fields))
    FieldRefusals.listen(deliver)
    try
      FieldRefusals.pass(form.fieldRefusal.toList)(fields.foreach(field => fieldHtml(form, field)))
    finally FieldRefusals.unlisten(deliver)
    next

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

  test("a field that gets an error of its own ends the whole refusal"):
    val form = refusedWith(budgetBlocked)
      .setSelectInput(amount, Select.Observation(Left(SelectError.InvalidSelection)))
    assertEquals(form.errorsOf(amount).map(_.code), List(ValidationCode.InvalidSelectValue))
    assertEquals(form.errorsOf(reason), Nil)

  test("a silent message stays outside the alert of its field's own error"):
    val rude = OperationError.Field("overrideReason", "RUDE", TestMessages.text("Rude."))
    val html = fieldHtml(refusedWith(budgetBlocked, rude), reason)
    assert(
      html.contains(
        """<div role="alert" aria-live="assertive"><p>Rude.</p></div>""" +
          """<p class="sr-only">Over the budget.</p>"""
      ),
      html
    )

  test("the message moves to the first field that the page shows, drawing after drawing"):
    def spokenAt(form: Form, field: FormPath[SaveExpense, ?]) =
      fieldHtml(form, field).contains("""role="alert"""")
    val refused = refusedWith(budgetBlocked)
    val onSecondStep = drawnWith(refused, reason)
    assertEquals((spokenAt(onSecondStep, amount), spokenAt(onSecondStep, reason)), (false, true))
    val onFirstStep = drawnWith(onSecondStep, amount)
    assertEquals((spokenAt(onFirstStep, amount), spokenAt(onFirstStep, reason)), (true, false))
    assertEquals(onFirstStep.formErrors, Nil)

  test("a message that a later drawing hides moves too, when the first one showed every field"):
    val drawn = drawnWith(refusedWith(budgetBlocked), amount, reason)
    assert(fieldHtml(drawn, reason).contains("sr-only"))
    assert(fieldHtml(drawnWith(drawn, reason), reason).contains("""role="alert""""))

  test("with no marked field on the page, the message joins the general errors"):
    val form = drawnWith(refusedWith(budgetBlocked))
    assertEquals(texts(form.formErrors), List("Over the budget."))
    assertEquals(form.errors, Map.empty)

  test("a message whose fields a later drawing hides waits at the foot until one shows again"):
    val shown = drawnWith(refusedWith(budgetBlocked), amount, reason)
    val loading = drawnWith(shown)
    assertEquals(texts(loading.formErrors), List("Over the budget."))
    val back = drawnWith(loading, amount, reason)
    assertEquals(back.formErrors, Nil)
    assert(fieldHtml(back, amount).contains("""role="alert""""))
    assert(fieldHtml(back, reason).contains("sr-only"))

  test("a refusal on the last step for a field of the first is there when the person goes back"):
    val onLastStep = drawnWith(refusedWith(budgetBlocked), FormPath.select(_.note))
    assertEquals(texts(onLastStep.formErrors), List("Over the budget."))
    val typed = onLastStep.setDraft("note", "Dinner")
    assertEquals(texts(typed.formErrors), List("Over the budget."))
    val onFirstStep = drawnWith(typed, amount)
    assertEquals(onFirstStep.formErrors, Nil)
    assert(fieldHtml(onFirstStep, amount).contains("""role="alert""""))
    assertEquals(onFirstStep.setDraft("amount", "10").errors, Map.empty)

  test("a hidden field needs a notice only when the command left its refusal alone"):
    val technical = OperationError.Field("personId", "REF_NOT_FOUND", TestMessages.text("No"))
    val form = refusedWith(budgetBlocked, technical)
    assertEquals(form.fieldRefusal.map(_.customizedFields), Some(Set("amount", "overrideReason")))
    val drawn = drawnWith(form)
    assertEquals(drawn.errors.keySet, Set("personId"))
    assertEquals(texts(drawn.formErrors), List("Over the budget."))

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

  test("a button shows the message, from the preview and from the server alike"):
    val action: ActionHandle[Any, Unit, SaveExpense] = SaveExpense.action
    val db = TypedDb.detached[Any](Map.empty)
    val (local, effect) = action.run(SaveExpense(-1, None, ""), None, db, ())
    assertEquals(effect, PageEffect.None)
    assertEquals(local.lastError.map(_.toString), Some("Over 500."))
    val (sent, _) = action.run(SaveExpense(1, None, ""), None, db, ())
    val refused = sent.reject(sent.lastReqId.get, List(limit))
    assertEquals(refused.lastError.map(_.toString), Some("Over 500."))

  test("an answer that no rule gave shows its own message"):
    val unreadable = MarcelTyrianApp.decodeRejection("""{"error":"INTERNAL_ERROR"}""", 500)
    val (sent, _) = Loud.form.setDraft("amount", "900").setDraft("note", "Lunch").submit
    val refused = sent.reject(sent.lastReqId.get, unreadable.errors)
    assertEquals(texts(refused.formErrors), List("HTTP 500"))
    assertEquals(refused.errors, Map.empty)

  test("a command that throws leaves the form refused, not waiting"):
    val (sent, _) = Throwing.form.setDraft("amount", "900").setDraft("note", "Lunch").submit
    val refused = sent.reject(sent.lastReqId.get, List(budgetBlocked))
    assertEquals(texts(refused.formErrors), List("Over the budget."))
    assert(!refused.submitting)
