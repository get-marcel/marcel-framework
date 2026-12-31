package marcel.ui

import marcel.ui.Internal.{boolAttr, nonEmptyAttr, withNativeFeedback}
import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** Controlled multiline text editor. Initialize `Input.Value` in the page model, apply edits with
  * `current.updated(observation)`, and replace or clear with `current.reset(next)`.
  *
  * `elemId` identifies the native textarea. Parameters and `attrs` target that editor; caller keys
  * target its stable wrapper. `field-sizing-content` lets the editor grow with its content.
  * Command-form fields use `FormUi.textarea`. `onInput` and native validation feedback follow
  * `Input`.
  *
  * ```scala
  * Textarea(m.note, "note", rows = Some(4), onInput = Some(Msg.NoteChanged(_)))
  * ```
  */
object Textarea:
  // text-base (16px) below md keeps iOS Safari from zooming on focus.
  private val base =
    "flex field-sizing-content min-h-16 w-full rounded-md border border-input bg-transparent " +
      "px-3 py-2 text-base shadow-xs transition-[color,box-shadow] outline-none " +
      "placeholder:text-muted-foreground " +
      "focus-visible:border-ring focus-visible:ring-[3px] focus-visible:ring-ring/50 " +
      "disabled:cursor-not-allowed disabled:opacity-50 " +
      "aria-disabled:cursor-not-allowed aria-disabled:opacity-50 " +
      "aria-invalid:border-destructive aria-invalid:ring-destructive/20 " +
      "md:text-body dark:bg-input/30 dark:aria-invalid:ring-destructive/40"

  def apply[M](
      state: Input.Value,
      elemId: String,
      placeholder: String = "",
      name: String = "",
      rows: Option[Int] = None,
      isDisabled: Boolean = false,
      isRequired: Boolean = false,
      cls: String = "",
      onInput: Option[Input.Observation => M] = None,
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val control = render[M](
      placeholder = placeholder,
      name = name,
      elemId = elemId,
      rows = rows,
      isDisabled = isDisabled,
      isRequired = isRequired,
      value = state.value,
      cls = cls,
      onInput = onInput.map(f => raw => f(Input.Observation(raw))),
      attrs = attrs
    )
    Input.keyed(
      withNativeFeedback(control, isRequired, attrs, editRevision = state.editRevision),
      elemId,
      state.revision
    )

  private[ui] def render[M](
      placeholder: String,
      name: String,
      elemId: String,
      rows: Option[Int],
      isDisabled: Boolean,
      isRequired: Boolean,
      value: String,
      cls: String,
      onInput: Option[String => M],
      attrs: List[Attr[M]]
  ): Html[M] =
    val classes = s"$base $cls"
    val built: List[Attr[M]] =
      List(_class := ClassNames(classes), attribute("data-slot", "textarea")) ++
        nonEmptyAttr(placeholder)(Html.placeholder := _) ++
        nonEmptyAttr(name)(Html.name := _) ++
        nonEmptyAttr(elemId)(id := _) ++
        List(Html.value := value) ++
        rows.toList.map(r => attribute("rows", r.toString)) ++
        boolAttr(isDisabled, "disabled") ++
        boolAttr(isRequired, "required") ++
        onInput.toList.map(f => Html.onInput(f)) ++
        attrs
    textarea(built*)("")
