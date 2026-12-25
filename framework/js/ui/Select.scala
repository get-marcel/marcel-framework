package marcel.ui

import marcel.forms.ValidationCode
import marcel.sync.InputRevision
import marcel.i18n.{EnumCopy, FrameworkCopy, I18n, t}
import marcel.ui.Internal.{boolAttr, nonEmptyAttr, withFieldError, withNativeFeedback}
import org.scalajs.dom
import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** Native FormData uses these values; equal wires may identify distinct typed options. */
trait SelectCoder[T]:
  def toWire(value: T): String

object SelectCoder:
  given identity: SelectCoder[String] with
    def toWire(value: String): String = value

  def apply[T](encode: T => String): SelectCoder[T] = new SelectCoder[T]:
    def toWire(value: T): String = encode(value)

case class SelectOption[T](value: T, label: String, disabled: Boolean = false)

enum SelectError:
  case InvalidSelection

enum SelectSize:
  case Default, Sm
  def wire: String = this match
    case SelectSize.Default => "default"
    case SelectSize.Sm => "sm"

/** Rejected selections require an explicit choice before the state becomes valid again.
  *
  * A rejected event returns `Left(SelectError.InvalidSelection)` and displays a translated linked
  * error. When the browser rejects a required control without a choice, the state stays
  * `Right(None)` and the control shows the translated required error until a choice or until the
  * control stops being required. Semantic option values remain available to native FormData.
  *
  * ```scala
  * enum Currency:
  *   case BRL, USD
  *
  * given SelectCoder[Currency] = SelectCoder(_.toString)
  *
  * // Model field: currency: Select.State[Currency] = Right(Some(Currency.BRL))
  * Select(
  *   options = List(SelectOption(Currency.BRL, "Real"), SelectOption(Currency.USD, "Dollar")),
  *   state = m.currency,
  *   elemId = "currency",
  *   onChange = Msg.CurrencyChanged(_)
  * )
  * ```
  */
object Select:
  type State[T] = Either[SelectError, Option[T]]

  /** Apply a bound Select observation with `CommandFormHandle.setSelectInput`. The browser's
    * missing-choice rejection checks the current field and leaves its choice intact. The error
    * clears once the same control stops rejecting the blank choice.
    */
  final class Observation[T] private[ui] (private[marcel] val intent: Observation.Intent[T])

  object Observation:
    /** Wrap a typed choice: a value, an explicit clear, or a rejected invalid selection. */
    def apply[T](state: State[T]): Observation[T] = new Observation(Intent.Choice(state))

    private[ui] def missing[T](revision: InputRevision): Observation[T] =
      new Observation(Intent.ValidateMissing(revision))

    private[ui] def accepted[T](revision: InputRevision): Observation[T] =
      new Observation(Intent.Accepted(revision))

    private[marcel] enum Intent[T]:
      case Choice(state: State[T])
      case ValidateMissing(revision: InputRevision)
      case Accepted(revision: InputRevision)

  private enum RenderedOption[T]:
    case Choice(option: SelectOption[T], wire: String, isSelected: Boolean)
    case Empty(label: String, isEnabled: Boolean, isSelected: Boolean)
    case Unavailable(wire: String, label: String)
    case Rejected(label: String)

  private val base =
    "flex w-full items-center justify-between gap-2 rounded-md border border-input " +
      "bg-transparent px-3 py-2 text-body whitespace-nowrap shadow-xs " +
      "transition-[color,box-shadow] outline-none " +
      "focus-visible:border-ring focus-visible:ring-[3px] focus-visible:ring-ring/50 " +
      "disabled:cursor-not-allowed disabled:opacity-50 " +
      "aria-invalid:border-destructive aria-invalid:ring-destructive/20 " +
      "data-[size=default]:h-9 data-[size=sm]:h-8 " +
      "dark:bg-input/30 dark:hover:bg-input/50 dark:aria-invalid:ring-destructive/40 " +
      "[&_svg]:pointer-events-none [&_svg]:shrink-0 " +
      "[&_svg:not([class*='size-'])]:size-4 " +
      "[&_svg:not([class*='text-'])]:text-muted-foreground"

  def apply[M, T](
      options: List[SelectOption[T]],
      state: State[T],
      elemId: String,
      onChange: State[T] => M,
      size: SelectSize = SelectSize.Default,
      name: String = "",
      disabled: Boolean = false,
      required: Boolean = false,
      emptyLabel: Option[String] = None,
      unavailableLabel: Option[String] = None,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(using coder: SelectCoder[T]): Html[M] =
    val selectHtml = control(
      options = options,
      state = state,
      elemId = elemId,
      onChange = onChange,
      size = size,
      name = name,
      disabled = disabled,
      required = required,
      emptyLabel = emptyLabel,
      placeholderLabel = None,
      unavailableLabel = unavailableLabel,
      cls = cls,
      attrs = withFieldError(s"$elemId-error", state.isLeft, attrs)
    )
    val message = state match
      case Left(SelectError.InvalidSelection) => t(ValidationCode.InvalidSelectValue.message)
      case Right(_) => ""
    val hasValueSelected = state.toOption.flatten.map(coder.toWire).exists(_.nonEmpty)
    div(_class := "w-full")(
      withNativeFeedback(
        selectHtml,
        required,
        attrs,
        canShow = state.isRight && !hasValueSelected
      ),
      div(
        id := s"$elemId-error",
        _class := "mt-1 text-body text-destructive",
        attribute("role", "alert"),
        attribute("aria-live", "assertive")
      )(text(message))
    )

  private[ui] def control[M, T](
      options: List[SelectOption[T]],
      state: State[T],
      elemId: String,
      onChange: State[T] => M,
      size: SelectSize,
      name: String,
      disabled: Boolean,
      required: Boolean,
      emptyLabel: Option[String],
      placeholderLabel: Option[String],
      unavailableLabel: Option[String],
      cls: String,
      attrs: List[Attr[M]]
  )(using coder: SelectCoder[T]): Html[M] =
    require(elemId.nonEmpty, "Select elemId must be non-empty")
    val isAbsent = state == Right(None)
    val current = state.toOption.flatten
    val selectedChoice = current.flatMap { value =>
      options.indexWhere(option => option.value == value && !option.disabled) match
        case -1 => None
        case index => Some(index)
    }
    val unavailable: List[RenderedOption[T]] =
      current
        .filter(_ => selectedChoice.isEmpty)
        .toList
        .map(value =>
          RenderedOption.Unavailable(
            coder.toWire(value),
            options
              .find(_.value == value)
              .map(_.label)
              .orElse(unavailableLabel)
              .getOrElse(t(FrameworkCopy.currentOptionUnavailable))
          )
        )
    val blankLabel =
      emptyLabel.orElse(placeholderLabel).getOrElse(t(FrameworkCopy.selectPlaceholder))
    val rejected: List[RenderedOption[T]] =
      if state == Left(SelectError.InvalidSelection) then List(RenderedOption.Rejected(blankLabel))
      else Nil
    val empty: List[RenderedOption[T]] =
      if emptyLabel.nonEmpty || placeholderLabel.nonEmpty || isAbsent then
        List(RenderedOption.Empty(blankLabel, emptyLabel.nonEmpty, isAbsent))
      else Nil
    val choices: List[RenderedOption[T]] =
      options.zipWithIndex.map { case (option, index) =>
        RenderedOption.Choice(option, coder.toWire(option.value), selectedChoice.contains(index))
      }
    val rendered = rejected ++ unavailable ++ empty ++ choices
    val classes = s"$base $cls"
    val built: List[Attr[M]] =
      List(
        _class := ClassNames(classes),
        attribute("data-slot", "select"),
        attribute("data-size", size.wire)
      ) ++
        nonEmptyAttr(name)(Html.name := _) ++
        List(id := elemId) ++
        boolAttr(disabled, "disabled") ++
        boolAttr(required, "required") ++
        List(
          onEvent(
            "change",
            (event: dom.Event) =>
              val element = event.target.asInstanceOf[dom.HTMLSelectElement]
              val next: State[T] =
                if disabled then Left(SelectError.InvalidSelection)
                else
                  rendered.lift(element.selectedIndex) match
                    case Some(RenderedOption.Choice(option, wire, _)) if !option.disabled =>
                      if element.value == wire then Right(Some(option.value))
                      else
                        val selected = element.options.item(element.selectedIndex)
                        if selected != null then selected.value = wire
                        Left(SelectError.InvalidSelection)
                    case Some(RenderedOption.Empty(_, true, _)) =>
                      if element.value.isEmpty then Right(None)
                      else
                        val selected = element.options.item(element.selectedIndex)
                        if selected != null then selected.value = ""
                        Left(SelectError.InvalidSelection)
                    case _ =>
                      if element.selectedIndex >= rendered.length then
                        val selected = element.options.item(element.selectedIndex)
                        if selected != null then selected.remove()
                      Left(SelectError.InvalidSelection)
              onChange(next)
          )
        ) ++
        attrs
    select(built*)(rendered.zipWithIndex.map { case (optionValue, index) =>
      val key = optionValue match
        case RenderedOption.Choice(_, _, _) =>
          s"choice-${index - rejected.size - unavailable.size - empty.size}"
        case RenderedOption.Empty(_, _, _) => "empty"
        case RenderedOption.Unavailable(_, _) => "unavailable"
        case RenderedOption.Rejected(_) => "rejected"
      renderOption[M, T](optionValue).setKey(key)
    }*)

  private def renderOption[M, T](optionValue: RenderedOption[T]): Html[M] =
    optionValue match
      case RenderedOption.Choice(choice, wire, isSelected) =>
        option(
          (List(Html.value := wire) ++
            boolAttr(isSelected, "selected") ++
            boolAttr(choice.disabled, "disabled"))*
        )(text(choice.label))
      case RenderedOption.Empty(label, isEnabled, isSelected) =>
        option(
          (List(Html.value := "") ++ boolAttr(isSelected, "selected") ++
            boolAttr(!isEnabled, "disabled"))*
        )(text(label))
      case RenderedOption.Unavailable(wire, label) =>
        option(Html.value := wire, attribute("selected", ""), attribute("hidden", ""))(
          text(label)
        )
      case RenderedOption.Rejected(label) =>
        option(
          Html.value := "",
          attribute("selected", ""),
          attribute("disabled", ""),
          attribute("hidden", "")
        )(text(label))

  /** An excluded current value keeps its translated label until explicitly replaced.
    *
    * ```scala
    * import app.Copy.given
    *
    * Select.forEnum[Msg, Currency](
    *   state = m.currency,
    *   elemId = "currency",
    *   onChange = Msg.CurrencyChanged(_)
    * )
    * ```
    *
    * Labels come from the app's [[EnumCopy]] declaration and active catalog.
    */
  def forEnum[M, E](
      state: State[E],
      elemId: String,
      onChange: State[E] => M,
      size: SelectSize = SelectSize.Default,
      name: String = "",
      disabled: Boolean = false,
      required: Boolean = false,
      emptyLabel: Option[String] = None,
      cls: String = "",
      attrs: List[Attr[M]] = Nil,
      excluding: Set[E] = Set.empty[E]
  )(using labels: EnumCopy[E]): Html[M] =
    val coder: SelectCoder[E] = SelectCoder(labels.caseName)
    val shown = labels.cases.filterNot(excluding.contains)
    apply(
      options = shown.map(enumValue => SelectOption(enumValue, I18n.current.label(enumValue))),
      state = state,
      elemId = elemId,
      onChange = onChange,
      size = size,
      name = name,
      disabled = disabled,
      required = required,
      emptyLabel = emptyLabel,
      unavailableLabel = state.toOption.flatten.map(I18n.current.label(_)),
      cls = cls,
      attrs = attrs
    )(using coder)
