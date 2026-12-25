package marcel.i18n

import java.time.{DayOfWeek, Instant, LocalDate, Month, YearMonth}
import java.util.Locale as JvmLocale
import marcel.core.AppTime
import marcel.values.DurationUnit
import scala.concurrent.duration.FiniteDuration

/** Locale-aware rendering of the value shapes an app shows.
  *
  * Month and weekday names use tables so the JVM and Scala.js render the same text.
  *
  * Instants are always read in `AppTime.zone` (fixed -03:00) — the app's single timezone. Timezone
  * and language are separate problems; this type owns only the language half.
  */
trait LocaleFormat:
  def date(value: LocalDate): String
  def date(value: Instant): String
  def time(value: Instant): String
  def dateTime(value: Instant): String
  def weekday(value: DayOfWeek): Translated
  def weekdayShort(value: DayOfWeek): Translated
  def month(value: Month): Translated
  def monthShort(value: Month): Translated

  /** A calendar month with its year: `novembro de 2026`, `November 2026`. */
  def monthYear(value: YearMonth): Translated

  /** The same with the short month name: `nov de 2026`, `Nov 2026`. */
  def shortMonthYear(value: YearMonth): Translated

  /** Full month names, January first, capitalised for display (calendar captions). */
  def monthNames: List[Translated]

  /** Short weekday names, MONDAY first, capitalised for display (calendar headers). */
  def weekdayNamesMondayFirst: List[Translated]

  def money(cents: Long, currency: String): String
  def number(value: BigDecimal): String
  def count(value: Long): String

  /** Days, hours, minutes and seconds, each only when nonzero: `1 h 30 min`, `7 dias`. A duration
    * under a second reads in milliseconds, and zero as `0 min`.
    */
  def duration(value: FiniteDuration): String

object LocaleFormat:
  def of(locale: Locale): LocaleFormat = locale match
    case Locale.PtBr => PtBrFormat
    case Locale.En => EnFormat

  /** Group the integer part with `groupSeparator` and join the fractional part (as many digits as
    * the value carries) with `decimalSeparator`.
    */
  private[i18n] def groupDigits(
      plain: String,
      groupSeparator: String,
      decimalSeparator: String
  ): String =
    val isNegative = plain.startsWith("-")
    val unsigned = if isNegative then plain.drop(1) else plain
    val (integerPart, fractionPart) = unsigned.span(_ != '.')
    val grouped = integerPart.reverse
      .grouped(3)
      .mkString(groupSeparator.reverse)
      .reverse
    val fraction =
      if fractionPart.isEmpty then "" else decimalSeparator + fractionPart.drop(1)
    (if isNegative then "-" else "") + grouped + fraction

  private[i18n] def decimalString(value: BigDecimal): String =
    value.bigDecimal.stripTrailingZeros.toPlainString

  private[i18n] def centsAsDecimalString(cents: Long): String =
    BigDecimal(cents, 2).bigDecimal.setScale(2).toPlainString

  private[i18n] def durationText(
      value: FiniteDuration,
      daysText: Long => String,
      count: Long => String
  ): String =
    val millis = value.toMillis.abs
    val days = millis / DurationUnit.Days.millis
    val hours = millis / DurationUnit.Hours.millis % 24
    val minutes = millis / DurationUnit.Minutes.millis % 60
    val seconds = millis / 1_000L % 60
    val parts = List(
      Option.when(days > 0)(daysText(days)),
      Option.when(hours > 0)(s"$hours h"),
      Option.when(minutes > 0)(s"$minutes min"),
      Option.when(seconds > 0)(s"$seconds s")
    ).flatten
    val magnitude =
      if parts.nonEmpty then parts.mkString(" ")
      else if millis > 0 then s"${count(millis)} ms"
      else "0 min"
    if value.toMillis < 0 then s"-$magnitude" else magnitude

  private def pad2(value: Int): String = if value < 10 then s"0$value" else value.toString

  private def pad4(value: Int): String = String.format(JvmLocale.ROOT, "%04d", Int.box(value))

  private object PtBrFormat extends LocaleFormat:
    private val months = List(
      "janeiro",
      "fevereiro",
      "março",
      "abril",
      "maio",
      "junho",
      "julho",
      "agosto",
      "setembro",
      "outubro",
      "novembro",
      "dezembro"
    )
    private val monthsShort =
      List("jan", "fev", "mar", "abr", "mai", "jun", "jul", "ago", "set", "out", "nov", "dez")
    // MONDAY-first, matching DayOfWeek.getValue (1 = Monday).
    private val weekdays = List(
      "segunda-feira",
      "terça-feira",
      "quarta-feira",
      "quinta-feira",
      "sexta-feira",
      "sábado",
      "domingo"
    )
    private val weekdaysShort = List("seg", "ter", "qua", "qui", "sex", "sáb", "dom")

    def date(value: LocalDate): String =
      s"${pad2(value.getDayOfMonth)}/${pad2(value.getMonthValue)}/${pad4(value.getYear)}"
    def date(value: Instant): String = date(AppTime.toLocal(value).toLocalDate)
    def time(value: Instant): String =
      val local = AppTime.toLocal(value)
      s"${pad2(local.getHour)}:${pad2(local.getMinute)}"
    def dateTime(value: Instant): String = s"${date(value)} às ${time(value)}"
    def weekday(value: DayOfWeek): Translated = Translated(weekdays(value.getValue - 1))
    def weekdayShort(value: DayOfWeek): Translated = Translated(weekdaysShort(value.getValue - 1))
    def month(value: Month): Translated = Translated(months(value.getValue - 1))
    def monthShort(value: Month): Translated = Translated(monthsShort(value.getValue - 1))
    def monthYear(value: YearMonth): Translated =
      Translated(s"${months(value.getMonthValue - 1)} de ${pad4(value.getYear)}")
    def shortMonthYear(value: YearMonth): Translated =
      Translated(s"${monthsShort(value.getMonthValue - 1)} de ${pad4(value.getYear)}")
    def monthNames: List[Translated] = months.map(name => Translated(capitalise(name)))
    def weekdayNamesMondayFirst: List[Translated] =
      weekdaysShort.map(name => Translated(capitalise(name)))
    def money(cents: Long, currency: String): String =
      val amount = groupDigits(centsAsDecimalString(cents), ".", ",")
      if currency == "BRL" then s"R$$ $amount" else s"$currency $amount"
    def number(value: BigDecimal): String = groupDigits(decimalString(value), ".", ",")
    def count(value: Long): String = groupDigits(value.toString, ".", ",")
    def duration(value: FiniteDuration): String =
      durationText(value, days => s"${count(days)} ${if days == 1 then "dia" else "dias"}", count)

    private def capitalise(word: String): String =
      if word.isEmpty then word else word.head.toUpper.toString + word.tail

  private object EnFormat extends LocaleFormat:
    private val months = List(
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
    )
    private val monthsShort =
      List("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
    private val weekdays = List(
      "Monday",
      "Tuesday",
      "Wednesday",
      "Thursday",
      "Friday",
      "Saturday",
      "Sunday"
    )
    private val weekdaysShort = List("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
    // Symbols that read naturally glued to the amount in English; anything else falls back to the
    // ISO code plus a space, which is never wrong.
    private val currencySymbols = Map("USD" -> "$", "BRL" -> "R$", "EUR" -> "€", "GBP" -> "£")

    def date(value: LocalDate): String =
      s"${monthsShort(value.getMonthValue - 1)} ${value.getDayOfMonth}, ${pad4(value.getYear)}"
    def date(value: Instant): String = date(AppTime.toLocal(value).toLocalDate)
    def time(value: Instant): String =
      val local = AppTime.toLocal(value)
      val hour = local.getHour % 12 match
        case 0 => 12
        case other => other
      val suffix = if local.getHour < 12 then "AM" else "PM"
      s"$hour:${pad2(local.getMinute)} $suffix"
    def dateTime(value: Instant): String = s"${date(value)} at ${time(value)}"
    def weekday(value: DayOfWeek): Translated = Translated(weekdays(value.getValue - 1))
    def weekdayShort(value: DayOfWeek): Translated = Translated(weekdaysShort(value.getValue - 1))
    def month(value: Month): Translated = Translated(months(value.getValue - 1))
    def monthShort(value: Month): Translated = Translated(monthsShort(value.getValue - 1))
    def monthYear(value: YearMonth): Translated =
      Translated(s"${months(value.getMonthValue - 1)} ${pad4(value.getYear)}")
    def shortMonthYear(value: YearMonth): Translated =
      Translated(s"${monthsShort(value.getMonthValue - 1)} ${pad4(value.getYear)}")
    def monthNames: List[Translated] = months.map(Translated(_))
    def weekdayNamesMondayFirst: List[Translated] = weekdaysShort.map(Translated(_))
    def money(cents: Long, currency: String): String =
      val amount = groupDigits(centsAsDecimalString(cents), ",", ".")
      currencySymbols.get(currency) match
        case Some(symbol) => s"$symbol$amount"
        case None => s"$currency $amount"
    def number(value: BigDecimal): String = groupDigits(decimalString(value), ",", ".")
    def count(value: Long): String = groupDigits(value.toString, ",", ".")
    def duration(value: FiniteDuration): String =
      durationText(value, days => s"${count(days)} ${if days == 1 then "day" else "days"}", count)
