package marcel.ui

import marcel.ui.Internal.{boolAttr, nonEmptyAttr, withNativeFeedback}
import marcel.native.NativeRejection
import marcel.sync.InputRevision
import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** HTML `<input type="">` value. Limited to text-style inputs — for checkbox/radio use the
  * dedicated `Checkbox` / `RadioGroupItem` components.
  *
  * Native numbers, ranges, dates, months, weeks, date-times and times use dedicated controls, which
  * preserve browser validity evidence that is unavailable through a string callback. ColorInput
  * preserves absence and explicit color selection. File selection uses FileInput, which provides
  * readable content instead of a filename string.
  */
enum InputType:
  case Text, Email, Password, Search, Tel, Url, Hidden
  def wire: String = this match
    case Text => "text"
    case Email => "email"
    case Password => "password"
    case Search => "search"
    case Tel => "tel"
    case Url => "url"
    case Hidden => "hidden"

/** Controlled String editor. Initialize `Value` once, apply each observation with
  * `currentValue.updated(observation)`, and replace or clear it with `currentValue.reset(next)`.
  * Numeric ranges use `Slider` with `SliderSelection`. For command forms, register the required
  * `Double` field with `CommandFormHandle.registerSlider`, then bind it with `FormUi.slider`.
  *
  * ```scala
  * import marcel.ui.Input
  * import tyrian.Html
  * case class SearchModel(query: Input.Value = Input.Value.empty)
  * enum SearchMsg:
  *   case QueryChanged(observation: Input.Observation)
  * def search(model: SearchModel): Html[SearchMsg] =
  *   Input(model.query, "query", onInput = Some(SearchMsg.QueryChanged.apply))
  * def edited(model: SearchModel, observation: Input.Observation): SearchModel =
  *   model.copy(query = model.query.updated(observation))
  * def cleared(model: SearchModel): SearchModel =
  *   model.copy(query = model.query.reset())
  * ```
  */
object Input:
  // text-base (16px) below md keeps iOS Safari from zooming on focus.
  private[ui] val base =
    "h-9 w-full min-w-0 rounded-md border border-input bg-transparent px-3 py-1 text-base " +
      "shadow-xs transition-[color,box-shadow] outline-none " +
      "selection:bg-primary selection:text-primary-foreground " +
      "file:inline-flex file:h-7 file:border-0 file:bg-transparent file:text-label " +
      "file:text-foreground placeholder:text-muted-foreground " +
      "disabled:pointer-events-none disabled:cursor-not-allowed disabled:opacity-50 " +
      "aria-disabled:cursor-not-allowed aria-disabled:opacity-50 " +
      "md:text-body dark:bg-input/30 " +
      "focus-visible:border-ring focus-visible:ring-[3px] focus-visible:ring-ring/50 " +
      "aria-invalid:border-destructive aria-invalid:ring-destructive/20 " +
      "dark:aria-invalid:ring-destructive/40"

  /** Text edit to apply with `Value.updated`, or a bound control's edit or native validation
    * request to apply with `CommandFormHandle.setInput`.
    */
  final class Observation private[ui] (private[marcel] val intent: Observation.Intent)

  object Observation:
    /** Declares a text edit without requesting replacement of the native editor. */
    def apply(value: String): Observation = new Observation(Intent.Edit(value))

    private[ui] def rejected(
        rejection: NativeRejection,
        revision: InputRevision,
        raw: String,
        renderedDraft: String,
        isRenderedDraftDisplayed: Boolean
    ): Observation =
      new Observation(
        Intent.Validate(rejection, revision, raw, renderedDraft, isRenderedDraftDisplayed)
      )

    private[ui] def accepted(revision: InputRevision, draft: String): Observation =
      new Observation(Intent.Accepted(revision, draft))

    private[ui] val blurred: Observation = new Observation(Intent.Blurred)

    private[marcel] enum Intent:
      case Edit(raw: String)
      case Blurred
      case Validate(
          rejection: NativeRejection,
          revision: InputRevision,
          raw: String,
          renderedDraft: String,
          isRenderedDraftDisplayed: Boolean
      )
      case Accepted(revision: InputRevision, draft: String)

  final class Value private (
      currentValue: String,
      private[marcel] val revision: InputRevision,
      private[ui] val editRevision: BigInt
  ):
    def value: String = currentValue

    /** Applies text edits. A bound control's validation observation leaves the value unchanged. */
    def updated(observation: Observation): Value = observation.intent match
      case Observation.Intent.Edit(raw) =>
        if raw == value then this else new Value(raw, revision, editRevision + 1)
      case Observation.Intent.Validate(_, _, _, _, _) | Observation.Intent.Accepted(_, _) |
          Observation.Intent.Blurred =>
        this

    /** Remounts the editor even when `value` equals the rendered text, and clears its feedback. */
    def reset(value: String = ""): Value = new Value(value, revision.next, editRevision = 0)

  object Value:
    val empty: Value = initial("")
    def initial(value: String): Value = new Value(value, InputRevision(), editRevision = 0)

  /** `elemId` is the native input's DOM id; keep it stable and unique across the page.
    *
    * Attributes belong on the native input through these parameters. Chained root attributes target
    * its wrapper; a caller key leaves the internal reset identity intact. `onInput` receives text
    * edits only. The input sits in a `display: contents` wrapper. When it is `required`, the
    * wrapper shows the browser's rejection as a translated alert linked to the input until the text
    * changes or `reset`. An `invalid` listener in `attrs` replaces that alert.
    */
  def apply[M](
      state: Value,
      elemId: String,
      inputType: InputType = InputType.Text,
      placeholder: String = "",
      name: String = "",
      disabled: Boolean = false,
      required: Boolean = false,
      cls: String = "",
      onInput: Option[Observation => M] = None,
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val control = render[M](
      slot = "input",
      inputTypeWire = inputType.wire,
      placeholder = placeholder,
      name = name,
      elemId = elemId,
      disabled = disabled,
      required = required,
      boundValue = Some(state.value),
      cls = cls,
      onInput = onInput.map(f => raw => f(Observation(raw))),
      attrs = attrs
    )
    keyed(
      withNativeFeedback(control, required, attrs, editRevision = state.editRevision),
      elemId,
      state.revision
    )

  private[ui] def keyed[M](
      control: Html[M],
      elemId: String,
      revision: InputRevision,
      acceptance: Option[Html[M]] = None
  ): Html[M] =
    span(_class := "contents")(
      (control.setKey(s"$elemId-input-$revision") ::
        acceptance.map(_.setKey(s"$elemId-acceptance-$revision")).toList)*
    ).setKey(s"$elemId-input")

  private[ui] def render[M](
      slot: String,
      inputTypeWire: String,
      placeholder: String,
      name: String,
      elemId: String,
      disabled: Boolean,
      required: Boolean,
      boundValue: Option[String],
      cls: String,
      onInput: Option[String => M],
      attrs: List[Attr[M]]
  ): Html[M] =
    val classes = s"$base $cls"
    val built: List[Attr[M]] =
      List(
        _class := ClassNames(classes),
        `type` := inputTypeWire,
        attribute("data-slot", slot)
      ) ++
        nonEmptyAttr(placeholder)(Html.placeholder := _) ++
        nonEmptyAttr(name)(Html.name := _) ++
        nonEmptyAttr(elemId)(id := _) ++
        // An absent binding preserves provisional native editing text.
        boundValue.toList.map(Html.value := _) ++
        boolAttr(disabled, "disabled") ++
        boolAttr(required, "required") ++
        onInput.toList.map(f => Html.onInput(f)) ++
        attrs
    input(built*)
