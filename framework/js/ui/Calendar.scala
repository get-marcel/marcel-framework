package marcel.ui

import marcel.i18n.{t, fmt, FrameworkCopy}
import java.time.{LocalDate, YearMonth}
import marcel.core.AppTime
import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** Month-name + weekday-name labels for `Calendar`. shadcn's Calendar uses `react-day-picker` with
  * full locale support; ours reads them off the installed [[marcel.i18n.LocaleFormat]] via
  * [[CalendarLocale.current]], and the two presets stay for pages that want a fixed language.
  */
case class CalendarLocale(monthNames: List[String], weekdayNames: List[String])

object CalendarLocale:
  /** The names of the locale the app is currently rendering in — what `Calendar` and `DatePicker`
    * use unless a page overrides them. Read at call time, so it follows a locale switch.
    */
  def current: CalendarLocale =
    CalendarLocale(fmt.monthNames, fmt.weekdayNamesMondayFirst)

  /** English month + Monday-first weekday names. */
  val English: CalendarLocale = CalendarLocale(
    monthNames = List(
      "January",
      "February",
      "March",
      "April",
      "May",
      "June",
      "July",
      "August",
      "September",
      "October",
      "November",
      "December"
    ),
    weekdayNames = List("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
  )

  /** Portuguese (Brazil) month + Monday-first weekday names. */
  val Portuguese: CalendarLocale = CalendarLocale(
    monthNames = List(
      "Janeiro",
      "Fevereiro",
      "Março",
      "Abril",
      "Maio",
      "Junho",
      "Julho",
      "Agosto",
      "Setembro",
      "Outubro",
      "Novembro",
      "Dezembro"
    ),
    weekdayNames = List("Seg", "Ter", "Qua", "Qui", "Sex", "Sáb", "Dom")
  )

/** Month-grid calendar. Architecture difference from shadcn (which uses `react-day-picker`): this
  * is a minimal single-month grid with click-to-select and prev/next month navigation. No range
  * selection, no week numbers, no min/max constraints beyond the `disabledFn` hook.
  *
  * State is external — the page Model holds:
  *   - `monthShown: YearMonth` (which month grid to render)
  *   - `selected: Option[LocalDate]` (filled cell, if any)
  *
  * and emits Msgs for prev/next month nav and day selection.
  *
  * ```scala
  * import java.time.{LocalDate, YearMonth}
  * import marcel.core.AppTime
  *
  * case class Model(
  *     monthShown: YearMonth = YearMonth.from(AppTime.today()),
  *     selected: Option[LocalDate] = None
  * )
  *
  * enum Msg:
  *   case PrevMonth, NextMonth
  *   case SelectDay(d: LocalDate)
  *
  * // update:
  * case Msg.PrevMonth => (m.copy(monthShown = m.monthShown.minusMonths(1)), PageEffect.None)
  * case Msg.NextMonth => (m.copy(monthShown = m.monthShown.plusMonths(1)), PageEffect.None)
  * case Msg.SelectDay(d) => (m.copy(selected = Some(d)), PageEffect.None)
  *
  * // view:
  * Calendar(
  *   monthShown = m.monthShown,
  *   selected = m.selected,
  *   onPrevMonth = Msg.PrevMonth,
  *   onNextMonth = Msg.NextMonth,
  *   onSelectDay = Msg.SelectDay(_)
  * )
  * ```
  *
  * Grid is 6 weeks × 7 days starting on the Monday of the week containing the 1st of `monthShown`
  * (ISO Monday-first). Days outside `monthShown` render greyed.
  *
  * In a command form, apply the pick with `form.chooseValue(_.field, picked)`, not `setValue`.
  */
object Calendar:
  def apply[M](
      monthShown: YearMonth,
      onPrevMonth: M,
      onNextMonth: M,
      onSelectDay: LocalDate => M,
      selected: Option[LocalDate] = None,
      today: LocalDate = AppTime.today(),
      disabledFn: LocalDate => Boolean = _ => false,
      locale: CalendarLocale = CalendarLocale.current,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    // Grid: 42 days starting on Monday of the week containing the 1st of monthShown.
    val first = monthShown.atDay(1)
    val daysBack = (first.getDayOfWeek.getValue - 1).toLong
    val gridStart = first.minusDays(daysBack)
    val gridDays: List[LocalDate] =
      (0 until 42).map(i => gridStart.plusDays(i.toLong)).toList

    val monthName = locale.monthNames(monthShown.getMonthValue - 1)
    val yearStr = monthShown.getYear.toString

    val navBtnCls =
      "inline-flex h-7 w-7 items-center justify-center rounded-md " +
        "text-muted-foreground transition-colors " +
        "hover:bg-accent hover:text-accent-foreground"

    val rootClasses = s"p-3 select-none $cls"

    div(
      (List[Attr[M]](
        _class := ClassNames(rootClasses),
        attribute("data-slot", "calendar")
      ) ++ attrs)*
    )(
      // Header: prev / month-year / next
      div(_class := "flex items-center justify-between mb-3")(
        button(
          _class := ClassNames(navBtnCls),
          `type` := "button",
          attribute("aria-label", t(FrameworkCopy.previousMonth)),
          attribute("data-slot", "calendar-prev"),
          Html.onClick(onPrevMonth)
        )(text("‹")),
        div(
          _class := "text-label",
          attribute("data-slot", "calendar-caption")
        )(text(s"$monthName $yearStr")),
        button(
          _class := ClassNames(navBtnCls),
          `type` := "button",
          attribute("aria-label", t(FrameworkCopy.nextMonth)),
          attribute("data-slot", "calendar-next"),
          Html.onClick(onNextMonth)
        )(text("›"))
      ),
      // Weekday header
      div(
        _class := "grid grid-cols-7 text-caption text-muted-foreground mb-1",
        attribute("data-slot", "calendar-weekdays")
      )(
        locale.weekdayNames.map { name =>
          div(_class := "h-8 flex items-center justify-center")(text(name))
        }*
      ),
      // 6 weeks × 7 days
      div(
        _class := "grid grid-cols-7 gap-1",
        attribute("data-slot", "calendar-grid"),
        attribute("role", "grid")
      )(
        gridDays.map { d =>
          val inMonth = d.getMonth == monthShown.getMonth && d.getYear == monthShown.getYear
          val isToday = d == today
          val isSelected = selected.contains(d)
          val isDisabled = disabledFn(d)
          val cellBase =
            "h-8 w-8 flex items-center justify-center text-body rounded-md transition-colors " +
              "focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-ring"
          val cellState =
            if isDisabled then "text-muted-foreground/40 cursor-not-allowed"
            else if isSelected then
              "bg-primary text-primary-foreground hover:bg-primary/90 cursor-pointer"
            else if isToday then
              "border border-primary text-foreground hover:bg-accent " +
                "hover:text-accent-foreground cursor-pointer"
            else if !inMonth then
              "text-muted-foreground/50 hover:bg-accent " +
                "hover:text-accent-foreground cursor-pointer"
            else "text-foreground hover:bg-accent hover:text-accent-foreground cursor-pointer"
          val baseAttrs: List[Attr[M]] = List(
            _class := s"$cellBase $cellState",
            attribute("data-slot", "calendar-day"),
            attribute("data-selected", if isSelected then "true" else "false"),
            attribute("data-today", if isToday then "true" else "false"),
            attribute("data-outside-month", if inMonth then "false" else "true"),
            attribute("data-disabled", if isDisabled then "true" else "false"),
            attribute("role", "gridcell"),
            attribute("aria-selected", if isSelected then "true" else "false"),
            attribute("aria-disabled", if isDisabled then "true" else "false")
          )
          val clickAttr: List[Attr[M]] =
            if isDisabled then Nil else List(Html.onClick(onSelectDay(d)))
          div((baseAttrs ++ clickAttr)*)(text(d.getDayOfMonth.toString))
        }*
      )
    )
