package marcel.ui

import marcel.native.NativeRejection
import tyrian.*
import tyrian.Html.*
import org.scalajs.dom
import scala.scalajs.js

/** Component-local Tyrian and DOM helpers hidden from app imports. */
private[ui] object Internal:
  @js.native
  private trait NativeValidity extends dom.ValidityState:
    def badInput: Boolean = js.native

  type ValidatedControl = dom.HTMLInputElement | dom.HTMLTextAreaElement | dom.HTMLSelectElement

  @js.native
  private trait ConstraintValidity extends js.Object:
    def valid: Boolean = js.native
    def valueMissing: Boolean = js.native
    def tooShort: Boolean = js.native
    def tooLong: Boolean = js.native
    def patternMismatch: Boolean = js.native
    def typeMismatch: Boolean = js.native

  @js.native
  private trait ConstraintValidation extends js.Object:
    var value: String = js.native
    def willValidate: Boolean = js.native
    def form: dom.HTMLFormElement = js.native
    def validity: ConstraintValidity = js.native
    def minLength: Int = js.native
    def maxLength: Int = js.native

  extension (control: ValidatedControl)
    private def constraints: ConstraintValidation = control.asInstanceOf[ConstraintValidation]

    def value: String = constraints.value

    // Validation must never assign the draft to the live editor.
    def isDisplaying(draft: String): Boolean =
      value == draft || {
        val probe = control.cloneNode(false).asInstanceOf[ConstraintValidation]
        probe.value = draft
        probe.value == value
      }

    def willValidate: Boolean = constraints.willValidate

    def form: Option[dom.HTMLFormElement] = Option(constraints.form)

    def isRejected: Boolean = !constraints.validity.valid

    def rejection: NativeRejection =
      val validity = constraints.validity
      if validity.valueMissing then NativeRejection.Missing
      else if validity.tooShort then NativeRejection.TooShort(constraints.minLength)
      else if validity.tooLong then NativeRejection.TooLong(constraints.maxLength)
      else if validity.patternMismatch || validity.typeMismatch then NativeRejection.Format
      else NativeRejection.Unmodeled

  def validatedControl(element: dom.Element): Option[ValidatedControl] =
    element match
      case input: dom.HTMLInputElement => Some(input)
      case textarea: dom.HTMLTextAreaElement => Some(textarea)
      case select: dom.HTMLSelectElement => Some(select)
      case _ => None

  // A later caller invalid listener replaces this one.
  def nativeInvalidListener[M](onRejected: (NativeRejection, ValidatedControl) => M): Attr[M] =
    onEvent[dom.Event, M](
      "invalid",
      event =>
        val control = event.target.asInstanceOf[ValidatedControl]
        onRejected(control.rejection, control)
    ).noPreventDefault.noStopPropagation.noStopImmediatePropagation

  private def hasBoolean[M](attrs: List[Attr[M]], attr: String): Boolean =
    attrs.exists {
      case Attribute(name, _) => name.equalsIgnoreCase(attr)
      case NamedAttribute(name) => name.equalsIgnoreCase(attr)
      case PropertyBoolean(name, value) => value && name == attr
      case _ => false
    }

  def isNativeRequired[M](isRequired: Boolean, attrs: List[Attr[M]]): Boolean =
    isRequired || hasBoolean(attrs, "required")

  def hasNativeFeedback[M](isRequired: Boolean, attrs: List[Attr[M]]): Boolean =
    isNativeRequired(isRequired, attrs) && !attrs.exists {
      case event: Event[?, ?] => event.name == "invalid"
      case _ => false
    }

  // `wrappers` must be in DOM order.
  def speakerOf[W](
      wrappers: List[W],
      isShowing: W => Boolean,
      isEligible: W => Boolean
  ): Option[W] =
    wrappers.find(isShowing).orElse(wrappers.find(isEligible)).orElse(wrappers.headOption)

  def withFieldError[M](errorId: String, hasError: Boolean, attrs: List[Attr[M]]): List[Attr[M]] =
    if !hasError then attrs
    else
      def isNamed(attr: Attr[M], name: String): Boolean = attr match
        case Attribute(attrName, _) => attrName.equalsIgnoreCase(name)
        case _ => false
      val callerDescription = attrs.reverse.collectFirst {
        case Attribute(name, value) if name.equalsIgnoreCase("aria-describedby") => value
      }
      val description = linkedDescription(callerDescription, errorId, shouldLink = true)
      attrs.filterNot(attr => isNamed(attr, "aria-invalid") || isNamed(attr, "aria-describedby")) ++
        List(attribute("aria-invalid", "true")) ++
        description.map(attribute("aria-describedby", _)).toList

  def withNativeFeedback[M](
      control: Html[M],
      isRequired: Boolean,
      attrs: List[Attr[M]],
      group: Option[String] = None,
      canShow: Boolean = true,
      editRevision: BigInt = 0,
      isPeer: Boolean = false
  ): Html[M] =
    val props = NativeFeedbackProps(
      group = group,
      canShow = canShow && hasNativeFeedback(isRequired, attrs),
      editRevision = editRevision
    )
    NativeFeedback.around(control, props, isPeer)

  def linkedDescription(
      description: Option[String],
      alertId: String,
      shouldLink: Boolean
  ): Option[String] =
    val tokens = description.toList.flatMap(
      _.split(Array(' ', '\t', '\n', '\r', '\f')).filter(_.nonEmpty)
    )
    if shouldLink == tokens.contains(alertId) then description
    else
      val updated = if shouldLink then tokens :+ alertId else tokens.filterNot(_ == alertId)
      Option.when(updated.nonEmpty)(updated.mkString(" "))

  @js.native
  private trait ComposingKeyboardEvent extends dom.KeyboardEvent:
    def isComposing: Boolean = js.native

  def isCommitKey(event: dom.KeyboardEvent): Boolean =
    event.key == "Enter" && !event.asInstanceOf[ComposingKeyboardEvent].isComposing

  def isEditKey(event: dom.KeyboardEvent): Boolean =
    (event.key == "Backspace" || event.key == "Delete" ||
      event.key == "ArrowUp" || event.key == "ArrowDown" ||
      (event.key.length == 1 && !event.ctrlKey && !event.metaKey && !event.altKey)) &&
      !event.asInstanceOf[ComposingKeyboardEvent].isComposing

  def hasBadInput(input: dom.HTMLInputElement): Boolean =
    input.validity.asInstanceOf[NativeValidity].badInput

  /** Emit `attribute(name, value)` (default `""`, the HTML-boolean-attribute form) when `cond`
    * holds; otherwise an empty list. Use for HTML boolean attrs the browser never mutates on its
    * own (`disabled`, `required`) AND data-attrs with fixed values (`data-active="true"`,
    * `aria-disabled="true"`). Do NOT use for `checked` on checkbox/radio inputs — see [[boolProp]].
    *
    * ```scala
    * boolAttr(disabled, "disabled") // disabled=""
    * boolAttr(isActive, "data-active", "true") // data-active="true"
    * ```
    */
  inline def boolAttr[M](
      cond: Boolean,
      name: String,
      value: String = ""
  ): List[Attr[M]] =
    if cond then List(attribute(name, value)) else Nil

  /** Emit `property(name, cond)` — a DOM *property* assignment (snabbdom `props` module,
    * `elem[name] = cond`), not an HTML attribute (`setAttribute`). Use for boolean DOM state the
    * browser mutates independently of markup after user interaction — `checked` on `<input
    * type="checkbox">` / `<input type="radio">` is the case that bites: once a user (or a prior
    * render) toggles it, the live `checked` IDL property detaches from the `checked` attribute, so
    * re-rendering the attribute (present/absent) stops moving the visible checkbox. Always emit the
    * property (both `true` and `false`), never conditionally — snabbdom's props module doesn't
    * unset a prop that's merely absent from the new vnode. Mirrors Tyrian's own `Html.radio`
    * helper, which sets `checked` via `Property`, not `Attribute`.
    */
  inline def boolProp[M](cond: Boolean, name: String): List[Attr[M]] =
    List(property(name, cond))

  /** Emit the attribute built from `value` (typically `Html.name := value` or `id := value`) when
    * `value` is non-empty. The `make` is by-name; we don't construct the attribute when the value
    * is empty.
    *
    * ```scala
    * nonEmptyAttr(name)(Html.name := _)
    * nonEmptyAttr(elemId)(id := _)
    * ```
    */
  inline def nonEmptyAttr[M](
      value: String
  )(make: String => Attr[M]): List[Attr[M]] =
    if value.nonEmpty then List(make(value)) else Nil
