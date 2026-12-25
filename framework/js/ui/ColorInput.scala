package marcel.ui

import cats.effect.IO
import marcel.interop.{ElementCommand, ElementPort}
import marcel.forms.{ValidationCode, ValidationError}
import marcel.sync.InputRevision
import marcel.values.{HexColor, HexColorError}
import marcel.i18n.{FrameworkCopy, t}
import org.scalajs.dom
import tyrian.*
import tyrian.Html.*

/** A color selection with an explicit candidate, confirmation and cancellation.
  *
  * Keep State in the model. Forward both results of updated: the new State and its focus command.
  * Initialize with initial or fromDraft; use the current state's reset or resetDraft for
  * replacement. result distinguishes absence from invalid drafts. Command forms use FormUi.color
  * instead.
  *
  * ```scala
  * import cats.effect.IO
  * import marcel.ui.ColorInput
  * import tyrian.Cmd
  * case class ColorModel(color: ColorInput.State = ColorInput.State.initial())
  * enum ColorMsg:
  *   case Changed(event: ColorInput.Event)
  * def edited(model: ColorModel, event: ColorInput.Event): (ColorModel, Cmd[IO, Nothing]) =
  *   val (next, focus) = model.color.updated(event)
  *   (model.copy(color = next), focus)
  * val model = ColorModel()
  * ColorInput[ColorMsg](model.color, ColorMsg.Changed.apply, elemId = "color")
  * ```
  */
object ColorInput:
  private[marcel] final class Owner:
    private[ColorInput] lazy val focusToken =
      new java.util.UUID(scala.util.Random.nextLong(), scala.util.Random.nextLong()).toString

  private enum Draft:
    case Empty
    case Selected(color: HexColor)
    case Invalid(text: String)

    def raw: String = this match
      case Empty => ""
      case Selected(color) => color.value
      case Invalid(value) => value

    def result: Either[HexColorError, Option[HexColor]] = this match
      case Empty => Right(None)
      case Selected(color) => Right(Some(color))
      case Invalid(_) => Left(HexColorError.InvalidFormat)

  private object Draft:
    def fromRaw(raw: String): Draft =
      val value = raw.strip
      if value.isEmpty then Draft.Empty
      else HexColor.parse(value).fold(_ => Draft.Invalid(raw), Draft.Selected.apply)

  private[marcel] enum Candidate:
    case Selected(color: HexColor)
    case Invalid(raw: String)

  private[marcel] final case class Editor(
      revision: InputRevision,
      session: BigInt = 0,
      candidate: Option[Candidate] = None
  )

  private enum Action:
    case Open, Confirm, Cancel, Clear, Ignored
    case Choose(candidate: Candidate)

  /** An action from one rendered owner and editing session; apply it to the current owner. */
  final class Event private[ColorInput] (
      private[ColorInput] val action: Action,
      private[ColorInput] val owner: Owner,
      private[ColorInput] val field: String,
      private[ColorInput] val revision: InputRevision,
      private[ColorInput] val session: BigInt,
      private[ColorInput] val elemId: String
  )

  final class State private[ColorInput] (
      private[ColorInput] val draft: Draft,
      private[ColorInput] val owner: Owner,
      private[ColorInput] val field: String,
      private[marcel] val editor: Editor,
      private[ColorInput] val shouldValidate: Boolean
  ):
    def raw: String = draft.raw

    /** An unconfirmed invalid candidate also prevents using the accepted value. */
    def result: Either[HexColorError, Option[HexColor]] = editor.candidate match
      case Some(Candidate.Invalid(_)) => Left(HexColorError.InvalidFormat)
      case _ => draft.result

    private[marcel] def committed: Either[HexColorError, Option[HexColor]] = draft.result

    def validate: State = new State(draft, owner, field, editor, true)

    /** Replace the current owner, including when the new color equals the existing color. */
    def reset(value: Option[HexColor] = None): State =
      new State(
        value.fold[Draft](Draft.Empty)(Draft.Selected.apply),
        owner,
        field,
        Editor(editor.revision.next),
        false
      )

    /** Replace with external text while preserving an invalid spelling for correction. */
    def resetDraft(raw: String): State =
      new State(Draft.fromRaw(raw), owner, field, Editor(editor.revision.next), false)

    private[marcel] def accepts(event: Event): Boolean =
      (event.owner eq owner) && event.field == field &&
        event.revision == editor.revision && event.session == editor.session

    /** Return the new owner and its focus command. Superseded actions return no command. */
    def updated(event: Event): (State, Cmd[IO, Nothing]) =
      if !accepts(event) then (this, Cmd.None)
      else
        def present(next: Draft, nextEditor: Editor): State =
          new State(next, owner, field, nextEditor, shouldValidate)
        def closed(next: Draft): (State, Cmd[IO, Nothing]) =
          (
            present(next, editor.copy(session = editor.session + 1, candidate = None)),
            ElementPort.run(
              ElementCommand.FocusWithin(
                event.elemId,
                ownerId(event.elemId, owner, editor.revision, editor.session + 1)
              )
            )
          )
        event.action match
          case Action.Ignored => (this, Cmd.None)
          case Action.Open if editor.candidate.isEmpty =>
            val candidate = draft.result.toOption.flatten.getOrElse(black)
            (
              present(
                draft,
                editor.copy(
                  session = editor.session + 1,
                  candidate = Some(Candidate.Selected(candidate))
                )
              ),
              ElementPort.run(
                ElementCommand.FocusWithin(
                  choiceId(event.elemId, owner, editor.revision, editor.session + 1, 0),
                  ownerId(event.elemId, owner, editor.revision, editor.session + 1)
                )
              )
            )
          case Action.Choose(candidate) if editor.candidate.nonEmpty =>
            (present(draft, editor.copy(candidate = Some(candidate))), Cmd.None)
          case Action.Confirm =>
            editor.candidate match
              case Some(Candidate.Selected(color)) => closed(Draft.Selected(color))
              case _ => (this, Cmd.None)
          case Action.Cancel if editor.candidate.nonEmpty => closed(draft)
          case Action.Clear => closed(Draft.Empty)
          case _ => (this, Cmd.None)

  object State:
    def initial(value: Option[HexColor] = None): State =
      new State(
        value.fold[Draft](Draft.Empty)(Draft.Selected.apply),
        new Owner,
        "",
        Editor(InputRevision()),
        false
      )

    /** Initialize from external text, stripping outer whitespace as forms do. Replacement uses the
      * current state's resetDraft.
      */
    def fromDraft(raw: String): State =
      new State(Draft.fromRaw(raw), new Owner, "", Editor(InputRevision()), false)

  private[marcel] def fromForm(
      raw: String,
      owner: Owner,
      field: String,
      revision: InputRevision,
      previous: Option[Editor]
  ): State =
    val editor = previous.filter(_.revision == revision).getOrElse(Editor(revision))
    new State(Draft.fromRaw(raw), owner, field, editor, false)

  private[marcel] def pendingError(
      editor: Editor,
      revision: InputRevision,
      field: String
  ): Option[ValidationError.Field] =
    Option.when(editor.revision == revision)(editor.candidate).flatten.collect {
      case Candidate.Invalid(_) => ValidationError.Field(field, ValidationCode.InvalidHexColor)
    }

  private val black = HexColor.unsafe("#000000")
  private def choiceId(
      elemId: String,
      owner: Owner,
      revision: InputRevision,
      session: BigInt,
      index: Int
  ): String =
    s"$elemId-choice-$index-${owner.focusToken}-$revision-$session"

  private def ownerId(
      elemId: String,
      owner: Owner,
      revision: InputRevision,
      session: BigInt
  ): String =
    s"$elemId-owner-${owner.focusToken}-$revision-$session"

  private val palette = List(
    black -> FrameworkCopy.colorBlack,
    HexColor.unsafe("#2563eb") -> FrameworkCopy.colorBlue,
    HexColor.unsafe("#16a34a") -> FrameworkCopy.colorGreen,
    HexColor.unsafe("#ea580c") -> FrameworkCopy.colorOrange
  )

  /** elemId identifies the trigger and linked feedback. Read-only controls retain their value. */
  def apply[M](
      value: State,
      onChange: Event => M,
      elemId: String,
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      isReadOnly: Boolean = false,
      ariaLabel: String = "",
      cls: String = ""
  ): Html[M] =
    val errors =
      if !value.shouldValidate && !value.editor.candidate.exists {
          case Candidate.Invalid(_) => true
          case _ => false
        }
      then Nil
      else
        value.result match
          case Left(_) => List(ValidationError.Field(elemId, ValidationCode.InvalidHexColor))
          case Right(None) if isRequired =>
            List(ValidationError.Field(elemId, ValidationCode.RequiredFieldMissing))
          case Right(_) => Nil
    div(
      render(value, onChange, elemId, isDisabled, isReadOnly, ariaLabel, cls, errors),
      FormUi.errorsList(errors, s"$elemId-error", "")
    )

  private[ui] def render[M](
      value: State,
      onChange: Event => M,
      elemId: String,
      isDisabled: Boolean,
      isReadOnly: Boolean,
      ariaLabel: String,
      cls: String,
      errors: List[ValidationError]
  ): Html[M] =
    def event(action: Action): M = onChange(
      new Event(
        action,
        value.owner,
        value.field,
        value.editor.revision,
        value.editor.session,
        elemId
      )
    )
    val canEdit = !isDisabled && !isReadOnly
    def actionButton(
        idValue: String,
        label: String,
        action: Action,
        variant: ButtonVariant = ButtonVariant.Outline,
        isActionDisabled: Boolean = false,
        attrs: List[Attr[M]] = Nil
    ): Html[M] =
      Button(
        elemId = idValue,
        variant = variant,
        disabled = !canEdit || isActionDisabled,
        onClick = Option.when(canEdit && !isActionDisabled)(event(action)),
        attrs = attrs
      )(text(label))
    def swatch(color: Option[HexColor]): Html[M] =
      span(
        _class := "inline-flex size-7 shrink-0 items-center justify-center rounded border border-input",
        attribute("aria-hidden", "true"),
        style := color.fold("")(selected => s"background-color:${selected.value}")
      )(
        if color.isEmpty then span(_class := "h-px w-5 -rotate-45 bg-muted-foreground")()
        else Html.empty
      )
    val status = value.draft match
      case Draft.Empty => t(FrameworkCopy.colorEmpty)
      case Draft.Selected(color) => color.value
      case Draft.Invalid(raw) => t(FrameworkCopy.colorUnrecognized, "value" -> raw)
    val current = value.committed.toOption.flatten
    val picker = if !canEdit then None else value.editor.candidate
    val control = div(
      id := ownerId(elemId, value.owner, value.editor.revision, value.editor.session),
      _class := ClassNames(s"flex min-w-0 flex-col gap-2 $cls"),
      attribute("data-slot", "color-input"),
      attribute("data-color-value", value.raw),
      attribute("data-readonly", isReadOnly.toString)
    )(
      div(_class := "flex min-w-0 items-center gap-2")(
        swatch(current),
        span(_class := "min-w-0 break-all text-body", id := s"$elemId-status")(text(status))
      ),
      div(_class := "flex flex-wrap items-center gap-2")(
        actionButton(
          elemId,
          t(if current.isEmpty then FrameworkCopy.colorChoose else FrameworkCopy.colorChange),
          Action.Open,
          attrs = Option.when(errors.nonEmpty)(attribute("aria-invalid", "true")).toList ++
            List(
              attribute("aria-expanded", picker.nonEmpty.toString),
              attribute(
                "aria-describedby",
                (List(s"$elemId-status") ++ Option.when(errors.nonEmpty)(s"$elemId-error"))
                  .mkString(" ")
              )
            ) ++
            Option.when(picker.nonEmpty)(attribute("aria-controls", s"$elemId-picker")) ++
            Option.when(ariaLabel.nonEmpty)(attribute("aria-label", ariaLabel))
        ),
        if value.draft != Draft.Empty then
          actionButton(s"$elemId-clear", t(FrameworkCopy.colorClear), Action.Clear)
        else Html.empty
      ),
      picker.fold[Html[M]](Html.empty) { candidate =>
        val chosen = candidate match
          case Candidate.Selected(color) => Some(color)
          case Candidate.Invalid(_) => None
        div(
          _class := "flex min-w-0 flex-col gap-3 rounded-md border border-input bg-muted/30 p-3",
          id := s"$elemId-picker",
          role := "group",
          attribute("aria-label", t(FrameworkCopy.colorChoose)),
          onEvent[dom.KeyboardEvent, M](
            "keydown",
            keyboard => event(if keyboard.key == "Escape" then Action.Cancel else Action.Ignored)
          ).noPreventDefault.noStopPropagation
        )(
          p(_class := "text-label")(text(t(FrameworkCopy.colorChooseConfirm))),
          div(_class := "flex flex-wrap gap-2")(
            palette.zipWithIndex.map { case ((color, label), index) =>
              Button(
                elemId =
                  choiceId(elemId, value.owner, value.editor.revision, value.editor.session, index),
                variant = ButtonVariant.Outline,
                disabled = !canEdit,
                onClick = Option.when(canEdit)(event(Action.Choose(Candidate.Selected(color)))),
                attrs = List(
                  attribute("data-color-choice", color.value),
                  attribute("aria-pressed", chosen.contains(color).toString)
                )
              )(swatch(Some(color)), text(t(label)))
            }*
          ),
          div(_class := "flex min-w-0 flex-wrap items-center gap-2")(
            Label(htmlFor = s"$elemId-native")(text(t(FrameworkCopy.colorCustom))),
            input(
              id := s"$elemId-native",
              `type` := "color",
              Html.value := chosen.getOrElse(black).value,
              _class := "h-9 w-14 cursor-pointer rounded border border-input bg-transparent p-1",
              attribute("aria-label", t(FrameworkCopy.colorCustom)),
              attribute("aria-invalid", errors.nonEmpty.toString),
              attribute(
                "aria-describedby",
                s"$elemId-status" + (if errors.nonEmpty then s" $elemId-error" else "")
              ),
              onInput(raw =>
                event(
                  Action.Choose(
                    HexColor.parse(raw).fold(_ => Candidate.Invalid(raw), Candidate.Selected.apply)
                  )
                )
              )
            ),
            swatch(chosen),
            span(_class := "min-w-0 break-all text-body", id := s"$elemId-candidate")(
              text(candidate match
                case Candidate.Selected(color) => color.value
                case Candidate.Invalid(raw) => t(FrameworkCopy.colorUnrecognized, "value" -> raw))
            )
          ),
          div(_class := "flex flex-wrap gap-2")(
            actionButton(
              s"$elemId-confirm",
              t(FrameworkCopy.colorConfirm),
              Action.Confirm,
              ButtonVariant.Default,
              isActionDisabled = chosen.isEmpty
            ),
            actionButton(s"$elemId-cancel", t(FrameworkCopy.colorCancel), Action.Cancel)
          )
        ).setKey(s"$elemId-picker-${value.editor.session}")
      }
    ).setKey(s"$elemId-color-${value.owner.focusToken}-${value.editor.revision}")
    span(_class := "contents")(control).setKey(s"$elemId-color")
