package marcel.ui

import java.time.{LocalDate, YearMonth}
import marcel.core.AppTime
import marcel.i18n.{t, fmt, FrameworkCopy}
import marcel.ui.Internal.{boolAttr, nonEmptyAttr}
import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** Date picker — Popover anchored to a button-styled trigger, containing a `Calendar`.
  *
  * Same architecture as `Combobox` / `Popover`: state external (page Model holds `open`,
  * `monthShown`, `selected`). The trigger button shows the formatted selected date (or
  * `placeholder` if `None`). Clicking opens the popover with the calendar.
  *
  * ```scala
  * import java.time.{LocalDate, YearMonth}
  * import marcel.core.AppTime
  *
  * case class Model(
  *     dpOpen: Boolean = false,
  *     dpMonth: YearMonth = YearMonth.from(AppTime.today()),
  *     birthday: Option[LocalDate] = None
  * )
  *
  * enum Msg:
  *   case ToggleDp, CloseDp
  *   case DpPrevMonth, DpNextMonth
  *   case DpSelect(d: LocalDate)
  *
  * DatePicker(
  *   open = m.dpOpen,
  *   monthShown = m.dpMonth,
  *   selected = m.birthday,
  *   onToggle = Msg.ToggleDp,
  *   onClose = Msg.CloseDp,
  *   onPrevMonth = Msg.DpPrevMonth,
  *   onNextMonth = Msg.DpNextMonth,
  *   onSelectDay = Msg.DpSelect(_)
  * )
  * ```
  *
  * `formatter` and `placeholder` default to the app's current locale (`fmt.date` and the translated
  * "Pick a date"); pass them only to deviate:
  *
  * ```scala
  * import marcel.i18n.t
  *
  * // shared/Copy.scala: val weekOf = copy("Week of {date}")
  * DatePicker(..., formatter = d => t(Copy.weekOf, "date" -> d))
  * ```
  *
  * The page is responsible for closing the popover after selection (emit `Msg.CloseDp` from the
  * `DpSelect` handler if you want auto-close).
  *
  * In a command form, apply the pick with `form.chooseValue(_.field, picked)`, not `setValue`.
  */
object DatePicker:
  private val triggerBase =
    "flex h-9 w-full items-center justify-between gap-2 rounded-md border border-input " +
      "bg-transparent px-3 py-2 text-body whitespace-nowrap shadow-xs " +
      "transition-[color,box-shadow] outline-none cursor-pointer " +
      "focus-visible:border-ring focus-visible:ring-[3px] focus-visible:ring-ring/50 " +
      "disabled:cursor-not-allowed disabled:opacity-50 " +
      "aria-invalid:border-destructive aria-invalid:ring-destructive/20 " +
      "dark:bg-input/30 dark:hover:bg-input/50 dark:aria-invalid:ring-destructive/40"

  def apply[M](
      open: Boolean,
      monthShown: YearMonth,
      selected: Option[LocalDate],
      onToggle: M,
      onClose: M,
      onPrevMonth: M,
      onNextMonth: M,
      onSelectDay: LocalDate => M,
      today: LocalDate = AppTime.today(),
      disabledFn: LocalDate => Boolean = _ => false,
      locale: CalendarLocale = CalendarLocale.current,
      placeholder: String = t(FrameworkCopy.pickADate),
      formatter: LocalDate => String = fmt.date(_),
      disabled: Boolean = false,
      name: String = "",
      elemId: String = "",
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val triggerLabel = selected.map(formatter).getOrElse(placeholder)
    val triggerCls =
      if selected.isEmpty then s"$triggerBase text-muted-foreground"
      else triggerBase
    val outerCls = s"relative inline-block w-full $cls"

    val popover: List[Elem[M]] =
      if !open then Nil
      else
        List(
          // Invisible backdrop for outside-click dismiss.
          div(_class := "fixed inset-0 z-40", Html.onClick(onClose))(),
          // Calendar panel anchored to the trigger.
          div(
            _class :=
              "absolute left-0 top-full z-50 mt-1 rounded-md border bg-popover " +
                "text-popover-foreground shadow-md animate-fade-zoom-in"
          )(
            Calendar(
              monthShown = monthShown,
              selected = selected,
              today = today,
              onPrevMonth = onPrevMonth,
              onNextMonth = onNextMonth,
              onSelectDay = onSelectDay,
              disabledFn = disabledFn,
              locale = locale
            )
          )
        )

    val triggerAttrs: List[Attr[M]] =
      List(
        _class := ClassNames(triggerCls),
        `type` := "button",
        attribute("data-slot", "date-picker-trigger"),
        attribute("aria-haspopup", "dialog"),
        attribute("aria-expanded", if open then "true" else "false")
      ) ++
        nonEmptyAttr(name)(Html.name := _) ++
        nonEmptyAttr(elemId)(id := _) ++
        boolAttr(disabled, "disabled") ++
        List(Html.onClick(onToggle))

    div(
      (List[Attr[M]](
        _class := ClassNames(outerCls),
        attribute("data-slot", "date-picker")
      ) ++ attrs)*
    )(
      (button(triggerAttrs*)(
        span()(text(triggerLabel)),
        span(_class := "ml-2 opacity-50")(text("📅"))
      ) +: popover)*
    )
