package browserfixture

import cats.effect.IO
import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.page.*
import marcel.effects.Clock
import marcel.ui.{
  Checkbox,
  FormUi,
  Input,
  InputType,
  RadioGroup,
  RadioGroupItem,
  Select,
  SelectOption
}
import tyrian.*
import tyrian.Html.*

import scala.annotation.unused
import scala.scalajs.js.annotation.JSExportTopLevel

@JSExportTopLevel("NativeFeedbackFixture")
object NativeFeedbackFixture
    extends TyrianIOApp[NativeFeedbackFixture.Msg, NativeFeedbackFixture.Model]:
  final case class Contact(email: String) derives MarcelCodec
  final case class Account(code: String, other: String) derives MarcelCodec

  object SaveContact extends CommandSpec[Any, Unit, Contact, Unit]:
    def access: AccessRule[Any, Unit, Contact, Unit] = AccessRule.public[Any, Contact]
    def validate(args: Contact, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Contact, db: TypedDb[Any]): List[EventDraft] = Nil

  object SaveAccount extends CommandSpec[Any, Unit, Account, Unit]:
    def access: AccessRule[Any, Unit, Account, Unit] = AccessRule.public[Any, Account]
    def validate(args: Account, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Account, db: TypedDb[Any]): List[EventDraft] = Nil

  final case class Model(
      name: Input.Value = Input.Value.empty,
      nameSaves: Int = 0,
      code: Input.Value = Input.Value.initial("abc"),
      isDigitsOnly: Boolean = true,
      codeSaves: Int = 0,
      isConsentRequired: Boolean = true,
      contact: CommandFormHandle[Any, Unit, Contact] =
        SaveContact.form.setValue(_.email, "  abc  "),
      submittedEmail: String = "",
      account: CommandFormHandle[Any, Unit, Account] = SaveAccount.form.setValue(_.code, "abc"),
      isAccountCodeDigitsOnly: Boolean = true,
      submittedAccountCode: String = "",
      guest: Input.Value = Input.Value.empty,
      isGuestFieldsetDisabled: Boolean = false,
      plan: Option[String] = None,
      planSaves: Int = 0,
      currency: Select.State[String] = Right(None),
      currencySaves: Int = 0
  )

  enum Msg:
    case NameEdited(observation: Input.Observation)
    case NameReset
    case NameSaved
    case CodeEdited(observation: Input.Observation)
    case PatternRemoved
    case CodeSaved
    case ConsentRequirementToggled
    case EmailObserved(observation: Input.Observation)
    case EmailSaved
    case AccountCodeObserved(observation: Input.Observation)
    case AccountOtherObserved(observation: Input.Observation)
    case AccountPatternRemoved
    case AccountSaved
    case GuestEdited(observation: Input.Observation)
    case GuestFieldsetDisabled
    case PlanChosen(plan: String)
    case PlanSaved
    case CurrencyChanged(state: Select.State[String])
    case CurrencySaved
    case Ignored

  def router: Location => Msg = _ => Msg.Ignored

  def init(@unused flags: Map[String, String]): (Model, Cmd[IO, Msg]) = (Model(), Cmd.None)

  def update(model: Model): Msg => (Model, Cmd[IO, Msg]) =
    case Msg.NameEdited(observation) =>
      (model.copy(name = model.name.updated(observation)), Cmd.None)
    case Msg.NameReset => (model.copy(name = model.name.reset()), Cmd.None)
    case Msg.NameSaved => (model.copy(nameSaves = model.nameSaves + 1), Cmd.None)
    case Msg.CodeEdited(observation) =>
      (model.copy(code = model.code.updated(observation)), Cmd.None)
    case Msg.PatternRemoved => (model.copy(isDigitsOnly = false), Cmd.None)
    case Msg.CodeSaved => (model.copy(codeSaves = model.codeSaves + 1), Cmd.None)
    case Msg.ConsentRequirementToggled =>
      (model.copy(isConsentRequired = !model.isConsentRequired), Cmd.None)
    case Msg.EmailObserved(observation) =>
      (model.copy(contact = model.contact.setInput(_.email, observation)), Cmd.None)
    case Msg.EmailSaved =>
      val (submitted, effect) = model.contact.submit
      val email = effect match
        case PageEffect.Command(_, args: Contact, _) => args.email
        case other => s"no command: $other"
      (model.copy(contact = submitted, submittedEmail = email), Cmd.None)
    case Msg.AccountCodeObserved(observation) =>
      (model.copy(account = model.account.setInput(_.code, observation)), Cmd.None)
    case Msg.AccountOtherObserved(observation) =>
      (model.copy(account = model.account.setInput(_.other, observation)), Cmd.None)
    case Msg.AccountPatternRemoved => (model.copy(isAccountCodeDigitsOnly = false), Cmd.None)
    case Msg.AccountSaved =>
      val (submitted, effect) = model.account.submit
      val code = effect match
        case PageEffect.Command(_, args: Account, _) => args.code
        case other => s"no command: $other"
      (model.copy(account = submitted, submittedAccountCode = code), Cmd.None)
    case Msg.GuestEdited(observation) =>
      (model.copy(guest = model.guest.updated(observation)), Cmd.None)
    case Msg.GuestFieldsetDisabled => (model.copy(isGuestFieldsetDisabled = true), Cmd.None)
    case Msg.PlanChosen(plan) => (model.copy(plan = Some(plan)), Cmd.None)
    case Msg.PlanSaved => (model.copy(planSaves = model.planSaves + 1), Cmd.None)
    case Msg.CurrencyChanged(state) => (model.copy(currency = state), Cmd.None)
    case Msg.CurrencySaved => (model.copy(currencySaves = model.currencySaves + 1), Cmd.None)
    case Msg.Ignored => (model, Cmd.None)

  private def planItem(model: Model, plan: String): Html[Msg] =
    div(
      RadioGroupItem(
        "plan",
        plan,
        elemId = s"plan-$plan",
        checked = model.plan.contains(plan),
        onClick = Some(Msg.PlanChosen(plan)),
        attrs = List(attribute("required", ""))
      ),
      label(attribute("for", s"plan-$plan"))(text(plan))
    )

  def view(model: Model): Html[Msg] =
    div(
      id := "fixture",
      attribute("data-name-saves", model.nameSaves.toString),
      attribute("data-code-saves", model.codeSaves.toString),
      attribute("data-consent-required", model.isConsentRequired.toString),
      attribute("data-submitted-email", model.submittedEmail),
      attribute("data-submitted-account-code", model.submittedAccountCode),
      attribute("data-guest-fieldset-disabled", model.isGuestFieldsetDisabled.toString),
      attribute("data-plan", model.plan.getOrElse("")),
      attribute("data-plan-saves", model.planSaves.toString),
      attribute("data-currency", model.currency.toOption.flatten.getOrElse("")),
      attribute("data-currency-saves", model.currencySaves.toString)
    )(
      Html.form(id := "name-form", onSubmit(Msg.NameSaved))(
        Input(model.name, "name", required = true, onInput = Some(Msg.NameEdited(_))),
        button(id := "reset-name", `type` := "button", onClick(Msg.NameReset))(text("Reset")),
        button(id := "save-name", `type` := "submit")(text("Save"))
      ),
      Html.form(id := "code-form", onSubmit(Msg.CodeSaved))(
        Input(
          model.code,
          "code",
          required = true,
          onInput = Some(Msg.CodeEdited(_)),
          attrs =
            if model.isDigitsOnly then List[Attr[Msg]](attribute("pattern", "[0-9]+")) else Nil
        ),
        button(id := "remove-pattern", `type` := "button", onClick(Msg.PatternRemoved))(
          text("Allow letters")
        ),
        button(id := "save-code", `type` := "submit")(text("Save"))
      ),
      Html.form(id := "consent-form", onSubmit(Msg.Ignored))(
        label()(
          Checkbox[Msg](elemId = "consent", required = model.isConsentRequired),
          text("I agree")
        ),
        button(
          id := "toggle-consent-required",
          `type` := "button",
          onClick(Msg.ConsentRequirementToggled)
        )(text("Toggle required")),
        button(id := "save-consent", `type` := "submit")(text("Save"))
      ),
      Html.form(id := "email-form", onSubmit(Msg.EmailSaved))(
        FormUi.input(
          model.contact,
          _.email,
          inputType = InputType.Email,
          onInput = Msg.EmailObserved(_)
        ),
        FormUi.fieldErrors(model.contact, _.email),
        button(id := "save-email", `type` := "submit")(text("Save"))
      ),
      Html.form(id := "account-form", onSubmit(Msg.AccountSaved))(
        FormUi.input(
          model.account,
          _.code,
          elemId = "account-code",
          onInput = Msg.AccountCodeObserved(_),
          attrs =
            if model.isAccountCodeDigitsOnly then List[Attr[Msg]](attribute("pattern", "[0-9]+"))
            else Nil
        ),
        FormUi.fieldErrors(model.account, _.code, elemId = "account-code"),
        FormUi.input(
          model.account,
          _.other,
          elemId = "account-other",
          isRequired = true,
          onInput = Msg.AccountOtherObserved(_)
        ),
        FormUi.fieldErrors(model.account, _.other, elemId = "account-other"),
        button(
          id := "remove-account-pattern",
          `type` := "button",
          onClick(Msg.AccountPatternRemoved)
        )(text("Allow letters")),
        button(id := "save-account", `type` := "submit")(text("Save"))
      ),
      button(
        id := "disable-guest-fieldset",
        `type` := "button",
        onClick(Msg.GuestFieldsetDisabled)
      )(text("Disable guest")),
      Tag(
        "fieldset",
        List[Attr[Msg]](id := "guest-fieldset") ++
          (if model.isGuestFieldsetDisabled then List(attribute("disabled", "")) else Nil),
        List(
          Html.form(id := "guest-form", onSubmit(Msg.Ignored))(
            Input(model.guest, "guest", required = true, onInput = Some(Msg.GuestEdited(_))),
            button(id := "save-guest", `type` := "submit")(text("Save"))
          )
        ),
        None
      ),
      Html.form(id := "plan-form", onSubmit(Msg.PlanSaved))(
        RadioGroup()(planItem(model, "basic"), planItem(model, "pro")),
        button(id := "save-plan", `type` := "submit")(text("Save"))
      ),
      Html.form(id := "currency-form", onSubmit(Msg.CurrencySaved))(
        Select(
          options = List(SelectOption("BRL", "Real"), SelectOption("USD", "Dollar")),
          state = model.currency,
          elemId = "currency",
          onChange = Msg.CurrencyChanged(_),
          required = true
        ),
        button(id := "save-currency", `type` := "submit")(text("Save"))
      )
    )

  def subscriptions(@unused model: Model): Sub[IO, Msg] = Sub.None
