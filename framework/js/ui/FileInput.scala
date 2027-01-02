package marcel.ui

import cats.effect.IO
import marcel.codec.MarcelCodec
import marcel.forms.{FileContent, FileInputError}
import marcel.page.FieldFeedback
import marcel.sync.InputRevision
import marcel.interop.{ImperativeWidget, Widget}
import marcel.i18n.{FrameworkCopy, t}
import org.scalajs.dom
import scala.scalajs.js
import scala.scalajs.js.annotation.JSGlobal
import scala.scalajs.js.typedarray.{ArrayBuffer, Int8Array}
import tyrian.*
import tyrian.Html.*

/** A single-file editor. Apply events to the current State; selection and reading stay local.
  * Standalone actions validate State and consult result before using content. Command forms use
  * FormUi.file and their own validation/submission boundary. acceptHint does not validate content.
  */
object FileInput:
  enum Event derives MarcelCodec:
    case Changed(count: Int)
    case Read(owner: String, content: FileContent)
    case ReadFailed(owner: String, error: FileInputError)
    case Clear, Validate

  private[ui] enum Selection derives MarcelCodec:
    case Empty, Reading
    case Ready(content: FileContent)
    case Rejected(error: FileInputError)

  final class State private (
      private[ui] val selection: Selection,
      private[marcel] val revision: InputRevision,
      private val observationRevision: InputRevision,
      private[marcel] val shouldValidate: Boolean
  ):
    private[ui] def owner: String = s"$revision/$observationRevision"

    /** Reading and rejected content remain failures even when absence is optional. */
    def result(isRequired: Boolean): Either[FileInputError, Option[FileContent]] = selection match
      case Selection.Empty => if isRequired then Left(FileInputError.Missing) else Right(None)
      case Selection.Reading => Left(FileInputError.Reading)
      case Selection.Ready(content) => Right(Some(content))
      case Selection.Rejected(error) => Left(error)

    /** Observes the current native owner; earlier read completions cannot replace newer content. */
    def updated(event: Event): State = event match
      case Event.Validate => validate
      case Event.Clear => reset()
      case Event.Changed(count) =>
        val next = count match
          case 0 => Selection.Empty
          case 1 => Selection.Reading
          case _ => Selection.Rejected(FileInputError.TooMany)
        new State(next, revision, observationRevision.next, false)
      case Event.Read(readOwner, content) =>
        if readOwner != owner || selection != Selection.Reading then this
        else new State(Selection.Ready(content), revision, observationRevision, shouldValidate)
      case Event.ReadFailed(readOwner, error) =>
        if readOwner != owner || selection != Selection.Reading then this
        else new State(Selection.Rejected(error), revision, observationRevision, shouldValidate)

    /** Reveals feedback derived from result without changing the selection or read identity. */
    def validate: State =
      if shouldValidate then this else new State(selection, revision, observationRevision, true)

    private[marcel] def clearFeedback: State =
      if !shouldValidate then this else new State(selection, revision, observationRevision, false)

    /** Replaces the native editor even when supplied content equals its current value. */
    def reset(content: Option[FileContent] = None): State =
      State.fromContent(content, revision.next)

  object State:
    def empty: State = fromContent(None, InputRevision())

    /** Initialization only. Replace a current editor with its own reset instead. */
    def initial(content: Option[FileContent]): State = fromContent(content, InputRevision())

    private[marcel] def fromDraft(raw: String, revision: InputRevision): State =
      if raw.isBlank then fromContent(None, revision)
      else
        io.circe.parser.decode[Option[FileContent]](raw) match
          case Right(content) => fromContent(content, revision)
          case Left(_) =>
            new State(
              Selection.Rejected(FileInputError.InvalidContent),
              revision,
              InputRevision(),
              false
            )

    private def fromContent(content: Option[FileContent], revision: InputRevision): State =
      new State(
        content.fold[Selection](Selection.Empty)(Selection.Ready.apply),
        revision,
        InputRevision(),
        false
      )

  /** elemId names the native input and its linked alert; keep it unique and stable. */
  def apply[M](
      state: State,
      elemId: String,
      onChange: Event => M,
      isRequired: Boolean = false,
      isDisabled: Boolean = false,
      acceptHint: String = "",
      name: String = ""
  ): Html[M] =
    val errors =
      if !state.shouldValidate then Nil
      else
        state
          .result(isRequired)
          .left
          .toOption
          .map(_.atField(if name.nonEmpty then name else elemId))
          .toList
    render(
      state,
      elemId,
      onChange,
      isRequired,
      isDisabled,
      acceptHint,
      name,
      FieldFeedback(errors, silent = Nil)
    )

  private[ui] def render[M](
      state: State,
      elemId: String,
      onChange: Event => M,
      isRequired: Boolean,
      isDisabled: Boolean,
      acceptHint: String,
      name: String,
      feedback: FieldFeedback
  ): Html[M] =
    div(
      NativeFile(
        FileEditorProps(
          state.selection,
          state.owner,
          elemId,
          name,
          isRequired,
          isDisabled,
          acceptHint,
          feedback.spoken.map(error => t(error.message): String),
          feedback.silent.map(error => t(error.message): String)
        ),
        cls = "contents"
      )(onChange).setKey(s"$elemId-input-${state.revision}"),
      Button(
        buttonType = ButtonType.Button,
        disabled = isDisabled,
        elemId = s"$elemId-clear",
        attrs =
          List(onClick(onChange(Event.Clear)), attribute("aria-label", t(FrameworkCopy.fileClear)))
      )(text(t(FrameworkCopy.fileClear)))
    )

private[ui] final case class FileEditorProps(
    selection: FileInput.Selection,
    owner: String,
    elemId: String,
    name: String,
    isRequired: Boolean,
    isDisabled: Boolean,
    acceptHint: String,
    errors: List[String],
    silentErrors: List[String]
) derives MarcelCodec

private[ui] final class NativeFileWidget extends ImperativeWidget[FileEditorProps, FileInput.Event]:
  private val control = dom.document.createElement("input").asInstanceOf[dom.HTMLInputElement]
  private val alert = dom.document.createElement("div").asInstanceOf[dom.HTMLDivElement]
  private val silentDescription =
    dom.document.createElement("div").asInstanceOf[dom.HTMLDivElement]
  // Slotted light DOM keeps native form and label ownership in the page.
  shadow.appendChild(dom.document.createElement("slot")): Unit
  control.`type` = "file"
  control.className = Input.base
  control.setAttribute("data-slot", "file-input")
  alert.className = "mt-1 text-body text-destructive"
  alert.setAttribute("role", "alert")
  alert.setAttribute("aria-live", "assertive")
  silentDescription.className = "sr-only"
  control.onchange = _ => emit(FileInput.Event.Changed(Option(control.files).fold(0)(_.length)))
  control.onblur = _ => emit(FileInput.Event.Validate)
  control.addEventListener("invalid", (_: dom.Event) => emit(FileInput.Event.Validate))

  def mount(props: FileEditorProps): Unit =
    val _ = appendChild(control)
    val _ = appendChild(alert)
    val _ = appendChild(silentDescription)
    applyProps(props)

  def propsChanged(props: FileEditorProps): Unit = applyProps(props)
  def unmount(): Unit = ()

  private def applyProps(props: FileEditorProps): Unit =
    control.id = props.elemId
    control.name = props.name
    control.required = props.isRequired
    control.disabled = props.isDisabled
    control.accept = props.acceptHint
    alert.id = s"${props.elemId}-error"
    alert.textContent = props.errors.mkString("\n")
    silentDescription.id = s"${props.elemId}-silent-error"
    silentDescription.textContent = props.silentErrors.mkString("\n")
    val descriptions = Option.when(props.errors.nonEmpty)(alert.id).toList ++
      Option.when(props.silentErrors.nonEmpty)(silentDescription.id)
    if descriptions.nonEmpty then
      control.setAttribute("aria-invalid", "true")
      control.setAttribute("aria-describedby", descriptions.mkString(" "))
    else
      control.removeAttribute("aria-invalid")
      control.removeAttribute("aria-describedby")
    if control.getAttribute("data-file-owner") != props.owner then
      cancelRunning()
      control.setAttribute("data-file-owner", props.owner)
      props.selection match
        case FileInput.Selection.Empty | FileInput.Selection.Rejected(_) => control.value = ""
        case FileInput.Selection.Ready(content) =>
          val bytes = new Int8Array(content.bytes.length)
          content.bytes.indices.foreach(index => bytes(index) = content.bytes(index))
          val options = js.Dynamic
            .literal(`type` = content.mediaType.getOrElse(""))
            .asInstanceOf[dom.FilePropertyBag]
          val file = new dom.File(js.Array(bytes.buffer), content.fileName, options)
          val transfer = new NativeFileTransfer()
          val _ = transfer.items.add(file)
          control.files = transfer.files
        case FileInput.Selection.Reading =>
          Option(control.files).filter(_.length == 1) match
            case None => emit(FileInput.Event.ReadFailed(props.owner, FileInputError.Unreadable))
            case Some(files) =>
              val file = files(0)
              runUntilUnmount(
                read(file).flatMap(result =>
                  IO(
                    emit(
                      result.fold(
                        error => FileInput.Event.ReadFailed(props.owner, error),
                        content => FileInput.Event.Read(props.owner, content)
                      )
                    )
                  )
                )
              )

  private def read(file: dom.File): IO[Either[FileInputError, FileContent]] =
    IO.async[Either[FileInputError, FileContent]] { complete =>
      IO {
        val reader = new dom.FileReader()
        reader.onload = _ =>
          val buffer = new Int8Array(reader.result.asInstanceOf[ArrayBuffer])
          val bytes = (0 until buffer.length).map(index => buffer(index)).toVector
          val mediaType = Option.when(file.`type`.nonEmpty)(file.`type`)
          complete(Right(Right(FileContent(file.name, mediaType, bytes))))
        reader.onerror = _ => complete(Right(Left(FileInputError.Unreadable)))
        reader.onabort = _ => complete(Right(Left(FileInputError.Unreadable)))
        reader.readAsArrayBuffer(file)
        Some(IO(reader.abort()))
      }
    }

private[ui] object NativeFile extends Widget[NativeFileWidget]

@js.native
@JSGlobal("DataTransfer")
private[ui] class NativeFileTransfer() extends js.Object, dom.DataTransfer
