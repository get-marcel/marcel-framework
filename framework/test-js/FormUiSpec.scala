package marcel.test

import cats.data.NonEmptyList
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.*
import marcel.values.*
import marcel.page.*
import marcel.i18n.{Catalog, CatalogEntry, I18n, Locale, Messages}
import marcel.ui.{FormUi, Input, InputType, SelectOption, SelectSize}
import marcel.effects.Clock
import munit.FunSuite
import tyrian.*
import marcel.i18n.TestMessages

/** `FormUi.*Path` — the handle-driven form controls. Their whole reason to exist is the
  * accessibility + pending wiring an app would otherwise hand-roll (and get wrong): `id`/`name`
  * derived from the field, `aria-invalid` + `aria-describedby` pointing at the announced error
  * container when the handle carries an error for that field, and a lock while the command is in
  * flight.
  *
  * Asserts on rendered HTML (Tyrian's pure `render`), same approach as `UiKitSpec`.
  */
class FormUiSpec extends FunSuite:

  final case class SignUp(email: Email, bio: String, plan: String) derives MarcelCodec

  final case class ProductPrice(
      price: MoneyCents["BRL"],
      salePrice: Option[MoneyCents["BRL"]]
  ) derives MarcelCodec

  final case class Contact(
      customerPhone: PhoneNumber,
      alternatePhone: Option[PhoneNumber]
  ) derives MarcelCodec

  object SignUpCommand extends CommandSpec[Any, Unit, SignUp, Unit]:
    def access: AccessRule[Any, Unit, SignUp, Unit] = AccessRule.public[Any, SignUp]
    def validate(args: SignUp, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: SignUp, db: TypedDb[Any]): List[EventDraft] = Nil

  object ProductPriceCommand extends CommandSpec[Any, Unit, ProductPrice, Unit]:
    def access: AccessRule[Any, Unit, ProductPrice, Unit] = AccessRule.public[Any, ProductPrice]
    def validate(args: ProductPrice, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: ProductPrice, db: TypedDb[Any]): List[EventDraft] = Nil

  object ContactCommand extends CommandSpec[Any, Unit, Contact, Unit]:
    def access: AccessRule[Any, Unit, Contact, Unit] = AccessRule.public[Any, Contact]
    def validate(args: Contact, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Contact, db: TypedDb[Any]): List[EventDraft] = Nil

  private val emailPath: FormPath[SignUp, Email] = FormPath("email")
  private val bioPath: FormPath[SignUp, String] = FormPath("bio")
  private val planPath: FormPath[SignUp, String] = FormPath("plan")
  private val pricePath: FormPath[ProductPrice, MoneyCents["BRL"]] = FormPath("price")
  private val salePricePath: FormPath[ProductPrice, Option[MoneyCents["BRL"]]] =
    FormPath("salePrice")
  private val customerPhonePath: FormPath[Contact, PhoneNumber] = FormPath("customerPhone")
  private val alternatePhonePath: FormPath[Contact, Option[PhoneNumber]] = FormPath(
    "alternatePhone"
  )

  private def cleanForm: CommandFormHandle[Any, Unit, SignUp] =
    SignUpCommand.form
      .setDraft(emailPath, "ada@example.com")
      .setDraft(bioPath, "mathematician")
      .setDraft(planPath, "pro")

  /** A handle carrying a server rejection on `email` — the state that must produce the error
    * linkage.
    */
  private def rejectedForm: CommandFormHandle[Any, Unit, SignUp] =
    cleanForm.withErrors(List(ValidationError.Field("email", ValidationCode.fromServer("TAKEN"))))

  private val takenCode: ValidationCode[EmptyTuple] = ValidationCode.fromServer("EMAIL_TAKEN")

  private def submittingForm: CommandFormHandle[Any, Unit, SignUp] =
    val (submitted, out) = cleanForm.submit
    out match
      case PageEffect.Command(_, _, Some(_)) => submitted
      case other => fail(s"expected PageEffect.Command, got $other")

  private def priceForm: CommandFormHandle[Any, Unit, ProductPrice] =
    ProductPriceCommand.form
      .setValue(pricePath, MoneyCents.unsafe["BRL"](123456L))
      .setDraft(salePricePath, "")

  private def contactForm: CommandFormHandle[Any, Unit, Contact] =
    ContactCommand.form
      .setDraft(customerPhonePath, "+55 11 98765-4321")
      .setDraft(alternatePhonePath, "")

  private def rejectedContactForm: CommandFormHandle[Any, Unit, Contact] =
    contactForm.withErrors(
      List(
        ValidationError.Field(
          "customerPhone",
          ValidationCode.fromServer("INVALID_PHONE")
        )
      )
    )

  private def submittingContactForm: CommandFormHandle[Any, Unit, Contact] =
    val (submitted, out) = contactForm.submit
    out match
      case PageEffect.Command(_, _, Some(_)) => submitted
      case other => fail(s"expected PageEffect.Command, got $other")

  private val planChoices: NonEmptyList[SelectOption[String]] =
    NonEmptyList.of(SelectOption("free", "Free"), SelectOption("pro", "Pro"))

  private val echo: Input.Observation => String =
    observation => Input.Value.empty.updated(observation).value

  test("inputPath derives id and name from the field and renders the handle's current value"):
    val out = render(
      FormUi.inputPath[String, SignUp, Email](cleanForm, emailPath, onInput = echo)
    )
    assert(out.contains("""id="email""""), out)
    assert(out.contains("""name="email""""), out)
    assert(out.contains("ada@example.com"), out)

  test("inputPath leaves a clean field free of error attributes"):
    val out = render(
      FormUi.inputPath[String, SignUp, Email](cleanForm, emailPath, onInput = echo)
    )
    // `aria-invalid:` appears in the base Tailwind class list; the HTML attribute must not.
    assert(!out.contains("""aria-invalid="true""""), out)
    assert(!out.contains("aria-describedby"), out)

  test("inputPath links an errored field to its announced error container"):
    val out = render(
      FormUi.inputPath[String, SignUp, Email](rejectedForm, emailPath, onInput = echo)
    )
    assert(out.contains("""aria-invalid="true""""), out)
    assert(out.contains("""aria-describedby="email-error""""), out)

  test("inputPath's error linkage follows an explicit elemId, so the ids still match"):
    val out = render(
      FormUi.inputPath[String, SignUp, Email](
        rejectedForm,
        emailPath,
        elemId = "signup-email",
        onInput = echo
      )
    )
    assert(out.contains("""id="signup-email""""), out)
    assert(out.contains("""aria-describedby="signup-email-error""""), out)
    assert(out.contains("""name="email""""), "the wire name stays the field name")

  test("inputPath honours an explicit name without changing the element id"):
    val out = render(
      FormUi.inputPath[String, SignUp, Email](
        cleanForm,
        emailPath,
        name = "user_email",
        onInput = echo
      )
    )
    assert(out.contains("""name="user_email""""), out)
    assert(out.contains("""id="email""""), out)

  test("inputPath is read-only while the command is in flight, so it keeps the focus"):
    val out = render(
      FormUi.inputPath[String, SignUp, Email](submittingForm, emailPath, onInput = echo)
    )
    assert(out.contains("""readonly="""""), out)
    assert(out.contains("""aria-disabled="true""""), out)
    assert(!out.contains("""disabled="""""), out)

  test("inputPath can opt out of the in-flight lock"):
    val out = render(
      FormUi.inputPath[String, SignUp, Email](
        submittingForm,
        emailPath,
        shouldDisableWhenSubmitting = false,
        onInput = echo
      )
    )
    assert(!out.contains("""readonly="""""), out)
    assert(!out.contains("""aria-disabled="""), out)

  test("inputPath carries the requested input type"):
    val out = render(
      FormUi.inputPath[String, SignUp, Email](
        cleanForm,
        emailPath,
        inputType = InputType.Password,
        onInput = echo
      )
    )
    assert(out.contains("""type="password""""), out)

  test("phonePath renders tel semantics, explicit identity, and field error linkage"):
    val out = render(
      FormUi.phonePath[String, Contact](
        rejectedContactForm,
        customerPhonePath,
        elemId = "contact-phone",
        name = "phone_number",
        isRequired = true,
        onInput = echo
      )
    )
    assert(out.contains("""type="tel""""), out)
    assert(out.contains("""id="contact-phone""""), out)
    assert(out.contains("""name="phone_number""""), out)
    assert(out.contains("""required=""""), out)
    assert(out.contains("""aria-invalid="true""""), out)
    assert(out.contains("""aria-describedby="contact-phone-error""""), out)

  test("phonePath is read-only during submission and can opt out"):
    val locked = render(
      FormUi.phonePath[String, Contact](
        submittingContactForm,
        customerPhonePath,
        onInput = echo
      )
    )
    val enabled = render(
      FormUi.phonePath[String, Contact](
        submittingContactForm,
        customerPhonePath,
        shouldDisableWhenSubmitting = false,
        onInput = echo
      )
    )
    assert(locked.contains("""readonly=""""), locked)
    assert(!enabled.contains("""readonly=""""), enabled)

  test("phone selector directly supports required and optional PhoneNumber fields"):
    val required = render(
      FormUi.phone[String, Contact](contactForm, _.customerPhone, onInput = echo)
    )
    val optional = render(
      FormUi.phone[String, Contact](
        contactForm,
        _.alternatePhone,
        elemId = "alternate-phone",
        name = "alternate_phone",
        isDisabled = true,
        onInput = echo
      )
    )
    assert(required.contains("""type="tel""""), required)
    assert(required.contains("""id="customerPhone""""), required)
    assert(required.contains("""name="customerPhone""""), required)
    assert(optional.contains("""type="tel""""), optional)
    assert(optional.contains("""id="alternate-phone""""), optional)
    assert(optional.contains("""name="alternate_phone""""), optional)
    assert(optional.contains("""disabled=""""), optional)

  test("moneyPath renders the localized draft without changing its units"):
    val installed = I18n.current
    try
      I18n.install(Messages.of(Locale.PtBr, Catalog.empty(Locale.PtBr)))
      val out = render(
        FormUi.moneyPath[String, ProductPrice, "BRL"](
          priceForm,
          pricePath,
          elemId = "product-price",
          isRequired = true,
          onInput = echo
        )
      )
      assert(out.contains("""value="1.234,56"""), out)
      assert(out.contains("""id="product-price"""), out)
      assert(out.contains("""name="price"""), out)
      assert(out.contains("""required=""""), out)
      assert(out.contains("""data-slot="money-input"""), out)
    finally I18n.install(installed)

  test("money selector accepts required and optional MoneyCents fields ergonomically"):
    val required = render(
      FormUi.money[String, ProductPrice, "BRL"](
        priceForm,
        _.price,
        onInput = echo
      )
    )
    val optional = render(
      FormUi.money[String, ProductPrice, "BRL"](
        priceForm.setValue(salePricePath, Some(MoneyCents.unsafe["BRL"](250L))),
        _.salePrice,
        onInput = echo
      )
    )
    assert(required.contains("""name="price"""), required)
    assert(optional.contains("""name="salePrice"""), optional)
    assert(optional.contains("""value="2.50"""), optional)

  test("moneyPath preserves invalid text and distinguishes it from blank"):
    val blank = render(
      FormUi.moneyPath[String, ProductPrice, "BRL"](
        priceForm.setDraft(pricePath, ""),
        pricePath,
        onInput = echo
      )
    )
    val invalid = render(
      FormUi.moneyPath[String, ProductPrice, "BRL"](
        priceForm.setDraft(pricePath, "12.34"),
        pricePath,
        onInput = echo
      )
    )
    assert(blank.contains("""value=""""), blank)
    assert(invalid.contains("""value="12.34"""), invalid)

  test("moneyPath carries field errors and honours explicit and submission disable policy"):
    val errored = priceForm.withErrors(
      List(ValidationError.Field("price", ValidationCode.fromServer("INVALID_PRICE")))
    )
    val errorHtml = render(
      FormUi.moneyPath[String, ProductPrice, "BRL"](
        errored,
        pricePath,
        onInput = echo
      )
    )
    assert(errorHtml.contains("""aria-invalid="true"""), errorHtml)
    assert(errorHtml.contains("""aria-describedby="price-error"""), errorHtml)

    val (submitted, out) = priceForm.submit
    out match
      case PageEffect.Command(_, _, Some(_)) => ()
      case other => fail(s"expected PageEffect.Command, got $other")
    val submittedHtml = render(
      FormUi.moneyPath[String, ProductPrice, "BRL"](
        submitted,
        pricePath,
        onInput = echo
      )
    )
    assert(submittedHtml.contains("""readonly=""""), submittedHtml)

    val explicitlyDisabledHtml = render(
      FormUi.moneyPath[String, ProductPrice, "BRL"](
        priceForm,
        pricePath,
        isDisabled = true,
        onInput = echo
      )
    )
    assert(explicitlyDisabledHtml.contains("""disabled=""""), explicitlyDisabledHtml)

    val submissionOptOutHtml = render(
      FormUi.moneyPath[String, ProductPrice, "BRL"](
        submitted,
        pricePath,
        shouldDisableWhenSubmitting = false,
        onInput = echo
      )
    )
    assert(!submissionOptOutHtml.contains("""readonly=""""), submissionOptOutHtml)

  test("textareaPath derives id and name from the field and renders the value"):
    val out = render(
      FormUi.textareaPath[String, SignUp, String](cleanForm, bioPath, onInput = echo)
    )
    assert(out.contains("""id="bio""""), out)
    assert(out.contains("""name="bio""""), out)
    assert(out.contains("mathematician"), out)

  test("textareaPath links an errored field to its announced error container"):
    val errored =
      cleanForm.withErrors(
        List(ValidationError.Field("bio", ValidationCode.fromServer("TOO_LONG")))
      )
    val out = render(
      FormUi.textareaPath[String, SignUp, String](errored, bioPath, onInput = echo)
    )
    assert(out.contains("""aria-invalid="true""""), out)
    assert(out.contains("""aria-describedby="bio-error""""), out)

  test("textareaPath renders the requested row count"):
    val out = render(
      FormUi.textareaPath[String, SignUp, String](
        cleanForm,
        bioPath,
        rows = Some(7),
        onInput = echo
      )
    )
    assert(out.contains("""rows="7""""), out)

  test("textareaPath is read-only while the command is in flight"):
    val out = render(
      FormUi
        .textareaPath[String, SignUp, String](submittingForm, bioPath, onInput = echo)
    )
    assert(out.contains("""readonly="""""), out)
    assert(!out.contains("""disabled="""""), out)

  test("textarea with a selector renders exactly what the equivalent textareaPath renders"):
    val viaSelector = render(
      FormUi.textarea[String, SignUp, String](
        cleanForm,
        _.bio,
        rows = Some(3),
        onInput = echo
      )
    )
    val viaPath = render(
      FormUi.textareaPath[String, SignUp, String](
        cleanForm,
        bioPath,
        rows = Some(3),
        onInput = echo
      )
    )
    assertEquals(viaSelector, viaPath)

  test("selectPath derives id and name from the field and selects the handle's value"):
    val out = render(
      FormUi.selectPath[String, SignUp, String, String](
        cleanForm,
        planPath,
        choices = planChoices,
        onInput = _ => "ignored"
      )
    )
    assert(out.contains("""id="plan""""), out)
    assert(out.contains("""name="plan""""), out)
    assert(out.contains("value=\"pro\" selected=\"\""), out)

  test("selectPath shows an empty draft instead of a first-option ghost value"):
    val out = render(
      FormUi.selectPath[String, SignUp, String, String](
        SignUpCommand.form,
        planPath,
        choices = planChoices,
        onInput = _ => "ignored"
      )
    )
    assert(out.contains("value=\"\" selected=\"\" disabled=\"\""), out)
    assert(!out.contains("value=\"free\" selected=\"\""), out)

  test("selectPath links an errored field to its announced error container"):
    val errored =
      cleanForm.withErrors(
        List(ValidationError.Field("plan", ValidationCode.fromServer("UNAVAILABLE")))
      )
    val out = render(
      FormUi.selectPath[String, SignUp, String, String](
        errored,
        planPath,
        choices = planChoices,
        onInput = _ => "ignored"
      )
    )
    assert(out.contains("""aria-invalid="true""""), out)
    assert(out.contains("""aria-describedby="plan-error""""), out)

  test("selectPath disables itself while the command is in flight"):
    val out = render(
      FormUi.selectPath[String, SignUp, String, String](
        submittingForm,
        planPath,
        choices = planChoices,
        onInput = _ => "ignored"
      )
    )
    assert(out.contains("""disabled="""""), out)

  test("selectPath carries the requested size"):
    val out = render(
      FormUi.selectPath[String, SignUp, String, String](
        cleanForm,
        planPath,
        choices = planChoices,
        size = SelectSize.Sm,
        onInput = _ => "ignored"
      )
    )
    assert(out.contains("data-size"), out)

  test("fieldErrorsPath renders an announced container even with no errors"):
    // The container is always present so the id `aria-describedby` points at exists before the
    // first error — and so a screen reader's live region is already registered when one arrives.
    val out = render(FormUi.fieldErrorsPath[String, SignUp, Email](cleanForm, emailPath))
    assert(out.contains("""role="alert""""), out)
    assert(out.contains("""aria-live="assertive""""), out)
    assert(out.contains("""id="email-error""""), out)
    assert(!out.contains("<p"), s"no error paragraphs when the field is clean: $out")

  test("fieldErrorsPath renders one paragraph per error on that field"):
    val out = render(FormUi.fieldErrorsPath[String, SignUp, Email](rejectedForm, emailPath))
    assert(out.contains("Action rejected."), out)
    assert(out.contains("<p"), out)

  test("a server rejection's own message reaches the field, rendered through the catalog"):
    // The regression this guards: the projection used to keep only the CODE, so an app's carefully
    // written "The 14:00 slot is already taken." became `SLOT_TAKEN` on screen.
    val (submitted, out) = cleanForm.submit
    val reqId = out match
      case PageEffect.Command(_, _, Some(id)) => id
      case other => fail(s"expected a command with a reqId, got: $other")
    val rejected = submitted.reject(
      reqId,
      List(
        OperationError.Field(
          "email",
          "EMAIL_TAKEN",
          TestMessages
            .text("{email} is already registered.", "email" -> "ada@example.com")
        )
      )
    )
    val html = render(FormUi.fieldErrorsPath[String, SignUp, Email](rejected, emailPath))
    assert(html.contains("ada@example.com is already registered."), html)
    assertEquals(
      rejected.errorsOf(emailPath).map(_.code.value),
      List("EMAIL_TAKEN")
    )

  test("a translated catalog renders the server's message in the reader's language"):
    val installed = I18n.current
    try
      I18n.install(
        Messages.of(
          Locale.PtBr,
          Catalog(
            Locale.PtBr,
            Map(
              "{email} is already registered." -> CatalogEntry.Text("{email} já está cadastrado.")
            ),
            Map.empty
          )
        )
      )
      val form = cleanForm.withErrors(
        List(
          ValidationError.Field(
            "email",
            takenCode,
            TestMessages
              .text("{email} is already registered.", "email" -> "ada@example.com")
          )
        )
      )
      val html = render(FormUi.fieldErrorsPath[String, SignUp, Email](form, emailPath))
      assert(html.contains("ada@example.com já está cadastrado."), html)
    finally I18n.install(installed)

  test("fieldErrorsPath shows only its own field's errors"):
    val out = render(FormUi.fieldErrorsPath[String, SignUp, String](rejectedForm, bioPath))
    assert(
      !out.contains("Action rejected."),
      s"the bio container must not show the email error: $out"
    )
    assert(out.contains("""id="bio-error""""), out)

  test("fieldErrorsPath's container id follows an explicit elemId"):
    val out = render(
      FormUi
        .fieldErrorsPath[String, SignUp, Email](rejectedForm, emailPath, elemId = "signup-email")
    )
    assert(out.contains("""id="signup-email-error""""), out)

  test("fieldErrorsPath appends the caller's classes to the destructive text styling"):
    val out = render(
      FormUi.fieldErrorsPath[String, SignUp, Email](rejectedForm, emailPath, cls = "mt-4")
    )
    assert(out.contains("text-destructive"), out)
    assert(out.contains("mt-4"), out)

  test("an unresolved submission locks original fields while its retry button is enabled"):
    val form = SignUpCommand.form
      .setDraft("email", "ada@example.com")
      .setDraft("bio", "Original bio")
      .setDraft("plan", "free")
    val (submitted, _) = form.submit
    val id = submitted.lastReqId.get
    val verifying = submitted.recovering(id, CommandRecoveryPhase.Verifying)
    val retryable = submitted.recovering(id, CommandRecoveryPhase.Retryable)
    def input(form: CommandFormHandle[?, Unit, SignUp]): String =
      FormUi
        .inputPath[String, SignUp, Email](
          form,
          emailPath,
          onInput = _ => "edit",
          shouldDisableWhenSubmitting = false
        )
        .render
    assert(!input(submitted).contains("readonly="), input(submitted))
    assert(input(verifying).contains("readonly="), input(verifying))
    assert(input(retryable).contains("readonly="), input(retryable))
    assert(input(retryable).contains("ada@example.com"), input(retryable))
    val button = FormUi.submitButton[String, SignUp](retryable, "Save", "Saving").render
    assert(!button.contains("disabled="), button)
    assert(button.contains("Save"), button)
