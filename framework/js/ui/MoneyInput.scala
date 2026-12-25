package marcel.ui

import marcel.values.MoneyText
import marcel.i18n.I18n
import marcel.ui.Internal.{nonEmptyAttr, withNativeFeedback}
import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** A controlled localized money draft. Apply observations with the current `Input.Value.updated`
  * and replace it with `reset`. Invalid and incomplete text stays visible with inline failures.
  * `elemId` must be unique to associate the input and its error. `onInput` receives text edits
  * only; a required input shows the browser's rejection as `Input` does. Command forms use
  * `FormUi.money` for field errors.
  *
  * ```scala
  * import marcel.values.{MoneyCents, MoneyText}
  * import marcel.i18n.I18n
  * import marcel.ui.{Input, MoneyInput}
  *
  * enum PriceMsg:
  *   case Edited(observation: Input.Observation)
  *
  * val existingPrice = MoneyCents.unsafe["BRL"](1990L)
  * val draft = Input.Value.initial(MoneyText.format(existingPrice, I18n.inputLocale))
  * val input = MoneyInput[PriceMsg](draft, PriceMsg.Edited.apply, elemId = "price")
  * val parsed = MoneyText.parse["BRL"](draft.value, I18n.inputLocale)
  * ```
  */
object MoneyInput:
  def apply[M](
      value: Input.Value,
      onInput: Input.Observation => M,
      elemId: String,
      placeholder: String = "",
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      name: String = "",
      ariaLabel: String = "",
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val errors = MoneyText
      .parse["currency"](value.value, I18n.inputLocale)
      .fold(error => List(error.atField(name)), _ => Nil)
    val control = render(
      value = value.value,
      onInput = raw => onInput(Input.Observation(raw)),
      placeholder = placeholder,
      isRequired = isRequired,
      isDisabled = isDisabled,
      name = name,
      elemId = elemId,
      ariaLabel = ariaLabel,
      cls = cls,
      attrs = FormUi.fieldErrorAttrs(elemId, errors, attrs)
    )
    div(
      Input.keyed(
        withNativeFeedback(
          control,
          isRequired,
          attrs,
          canShow = errors.isEmpty,
          editRevision = value.editRevision
        ),
        elemId,
        value.revision
      ),
      FormUi.errorsList(errors, s"$elemId-error", "")
    )

  private[ui] def render[M](
      value: String,
      onInput: String => M,
      placeholder: String,
      isRequired: Boolean,
      isDisabled: Boolean,
      name: String,
      elemId: String,
      ariaLabel: String,
      cls: String,
      attrs: List[Attr[M]]
  ): Html[M] =
    Input.render(
      slot = "money-input",
      inputTypeWire = InputType.Text.wire,
      placeholder = placeholder,
      name = name,
      elemId = elemId,
      disabled = isDisabled,
      required = isRequired,
      boundValue = Some(value),
      cls = cls,
      onInput = Some(onInput),
      attrs = List(attribute("inputmode", "decimal")) ++
        nonEmptyAttr(ariaLabel)(attribute("aria-label", _)) ++ attrs
    )
