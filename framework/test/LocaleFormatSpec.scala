package marcel.test

import marcel.core.AppTime
import marcel.i18n.{Locale, LocaleFormat}
import munit.FunSuite

import java.time.{DayOfWeek, Instant, LocalDate, LocalDateTime, Month, YearMonth}
import java.util.Locale as JvmLocale
import scala.concurrent.duration.{DurationInt, DurationLong}

class LocaleFormatSpec extends FunSuite:

  private val ptBr = LocaleFormat.of(Locale.PtBr)
  private val en = LocaleFormat.of(Locale.En)

  private val afternoon: Instant =
    LocalDateTime.of(2026, 8, 20, 14, 0).toInstant(AppTime.zone)

  private val theDay = LocalDate.of(2026, 8, 20)

  test("pt-BR renders dates as dd/MM/yyyy"):
    assertEquals(ptBr.date(theDay), "20/08/2026")
    assertEquals(ptBr.date(afternoon), "20/08/2026")

  test("en renders dates as short month, day, year"):
    assertEquals(en.date(theDay), "Aug 20, 2026")
    assertEquals(en.date(afternoon), "Aug 20, 2026")

  test("pt-BR renders 24h times, en renders 12h with a meridiem"):
    assertEquals(ptBr.time(afternoon), "14:00")
    assertEquals(en.time(afternoon), "2:00 PM")

  test("dateTime joins with the locale's connector"):
    assertEquals(ptBr.dateTime(afternoon), "20/08/2026 às 14:00")
    assertEquals(en.dateTime(afternoon), "Aug 20, 2026 at 2:00 PM")

  test("midnight and noon render on the right side of the meridiem"):
    val midnight = LocalDateTime.of(2026, 8, 20, 0, 5).toInstant(AppTime.zone)
    val noon = LocalDateTime.of(2026, 8, 20, 12, 5).toInstant(AppTime.zone)
    assertEquals(en.time(midnight), "12:05 AM")
    assertEquals(en.time(noon), "12:05 PM")
    assertEquals(ptBr.time(midnight), "00:05")

  test("an instant just past app-zone midnight belongs to the NEXT calendar day"):
    // 2026-08-21T00:30-03:00 is 2026-08-21T03:30Z — UTC and app zone agree here.
    val justAfterMidnight = LocalDateTime.of(2026, 8, 21, 0, 30).toInstant(AppTime.zone)
    assertEquals(ptBr.date(justAfterMidnight), "21/08/2026")
    assertEquals(en.date(justAfterMidnight), "Aug 21, 2026")

  test("an instant just before app-zone midnight stays on the PREVIOUS calendar day"):
    // 2026-08-20T23:30-03:00 is 2026-08-21T02:30Z — reading it in UTC would say the 21st.
    val justBeforeMidnight = LocalDateTime.of(2026, 8, 20, 23, 30).toInstant(AppTime.zone)
    assertEquals(ptBr.dateTime(justBeforeMidnight), "20/08/2026 às 23:30")
    assertEquals(en.date(justBeforeMidnight), "Aug 20, 2026")

  test("weekday names"):
    assertEquals(ptBr.weekday(DayOfWeek.WEDNESDAY), "quarta-feira")
    assertEquals(ptBr.weekdayShort(DayOfWeek.WEDNESDAY), "qua")
    assertEquals(ptBr.weekdayShort(DayOfWeek.SATURDAY), "sáb")
    assertEquals(en.weekday(DayOfWeek.WEDNESDAY), "Wednesday")
    assertEquals(en.weekdayShort(DayOfWeek.WEDNESDAY), "Wed")

  test("month names"):
    assertEquals(ptBr.month(Month.AUGUST), "agosto")
    assertEquals(ptBr.monthShort(Month.AUGUST), "ago")
    assertEquals(en.month(Month.AUGUST), "August")
    assertEquals(en.monthShort(Month.AUGUST), "Aug")

  test("a month with its year joins in each language's order, the year ungrouped"):
    assertEquals(ptBr.monthYear(YearMonth.of(2026, 11)), "novembro de 2026")
    assertEquals(en.monthYear(YearMonth.of(2026, 11)), "November 2026")
    assertEquals(ptBr.shortMonthYear(YearMonth.of(2026, 3)), "mar de 2026")
    assertEquals(en.shortMonthYear(YearMonth.of(2026, 3)), "Mar 2026")
    assertEquals(en.monthYear(YearMonth.of(987, 1)), "January 0987")

  test("a month renders with the message locale regardless of the JVM format locale"):
    val previous = JvmLocale.getDefault(JvmLocale.Category.FORMAT)
    JvmLocale.setDefault(JvmLocale.Category.FORMAT, JvmLocale.forLanguageTag("ar-EG"))
    try
      val month = YearMonth.of(2026, 11)
      assertEquals(ptBr.monthYear(month), "novembro de 2026")
      assertEquals(en.monthYear(month), "November 2026")
      assertEquals(ptBr.shortMonthYear(month), "nov de 2026")
      assertEquals(en.shortMonthYear(month), "Nov 2026")
      assertEquals(en.monthYear(YearMonth.of(-12, 1)), "January -012")
    finally JvmLocale.setDefault(JvmLocale.Category.FORMAT, previous)

  test("display name lists are twelve months and seven Monday-first weekdays"):
    assertEquals(ptBr.monthNames.size, 12)
    assertEquals(ptBr.monthNames.head, "Janeiro")
    assertEquals(
      ptBr.weekdayNamesMondayFirst,
      List("Seg", "Ter", "Qua", "Qui", "Sex", "Sáb", "Dom")
    )
    assertEquals(en.monthNames.head, "January")
    assertEquals(en.weekdayNamesMondayFirst, List("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"))

  test("money uses the locale's separators and currency placement"):
    assertEquals(ptBr.money(123450, "BRL"), "R$ 1.234,50")
    assertEquals(ptBr.money(123450, "USD"), "USD 1.234,50")
    assertEquals(en.money(123450, "USD"), "$1,234.50")
    assertEquals(en.money(123450, "BRL"), "R$1,234.50")
    assertEquals(en.money(123450, "JPY"), "JPY 1,234.50")

  test("money keeps two decimals and carries the sign"):
    assertEquals(ptBr.money(5, "BRL"), "R$ 0,05")
    assertEquals(ptBr.money(-123450, "BRL"), "R$ -1.234,50")

  test("numbers group thousands and keep the significant decimals"):
    assertEquals(ptBr.number(BigDecimal("1234.5")), "1.234,5")
    assertEquals(en.number(BigDecimal("1234.5")), "1,234.5")
    assertEquals(ptBr.number(BigDecimal("1234")), "1.234")
    assertEquals(ptBr.number(BigDecimal("1234567.25")), "1.234.567,25")
    assertEquals(en.number(BigDecimal("-0.5")), "-0.5")

  test("counts are grouped integers"):
    assertEquals(ptBr.count(1234), "1.234")
    assertEquals(en.count(1234), "1,234")
    assertEquals(ptBr.count(0), "0")

  test("LocaleFormat.of returns a distinct table per locale"):
    assertNotEquals(
      LocaleFormat.of(Locale.PtBr).date(theDay),
      LocaleFormat.of(Locale.En).date(theDay)
    )

  test("every weekday has a full and a short name in both tables"):
    assertEquals(
      DayOfWeek.values.toList.map(ptBr.weekday),
      List(
        "segunda-feira",
        "terça-feira",
        "quarta-feira",
        "quinta-feira",
        "sexta-feira",
        "sábado",
        "domingo"
      )
    )
    assertEquals(
      DayOfWeek.values.toList.map(ptBr.weekdayShort),
      List("seg", "ter", "qua", "qui", "sex", "sáb", "dom")
    )
    assertEquals(
      DayOfWeek.values.toList.map(en.weekday),
      List("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")
    )
    assertEquals(
      DayOfWeek.values.toList.map(en.weekdayShort),
      List("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
    )

  test("every month has a full and a short name in both tables"):
    assertEquals(
      Month.values.toList.map(ptBr.month),
      List(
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
    )
    assertEquals(
      Month.values.toList.map(ptBr.monthShort),
      List("jan", "fev", "mar", "abr", "mai", "jun", "jul", "ago", "set", "out", "nov", "dez")
    )
    assertEquals(
      Month.values.toList.map(en.month),
      List(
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
    )
    assertEquals(
      Month.values.toList.map(en.monthShort),
      List("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
    )

  test("monthNames is the twelve display month names, January first"):
    // Calendar captions: capitalised in pt-BR, already capitalised in English.
    assertEquals(
      ptBr.monthNames,
      List(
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
      )
    )
    assertEquals(en.monthNames, Month.values.toList.map(en.month))

  test("weekdayNamesMondayFirst starts on Monday in both tables"):
    assertEquals(ptBr.weekdayNamesMondayFirst.head, "Seg")
    assertEquals(ptBr.weekdayNamesMondayFirst.size, 7)
    assertEquals(en.weekdayNamesMondayFirst.head, "Mon")
    assertEquals(en.weekdayNamesMondayFirst.size, 7)

  test("zero money still shows both decimals"):
    assertEquals(ptBr.money(0, "BRL"), "R$ 0,00")
    assertEquals(en.money(0, "USD"), "$0.00")

  test("en money carries the sign after the symbol"):
    assertEquals(en.money(-123450, "USD"), "$-1,234.50")
    assertEquals(en.money(-5, "USD"), "$-0.05")

  test("en money glues the symbol it knows and spaces the ISO code it does not"):
    assertEquals(en.money(150000, "EUR"), "€1,500.00")
    assertEquals(en.money(150000, "GBP"), "£1,500.00")
    assertEquals(en.money(150000, "CHF"), "CHF 1,500.00")

  test("pt-BR money spaces every currency that is not the real"):
    assertEquals(ptBr.money(150000, "EUR"), "EUR 1.500,00")
    assertEquals(ptBr.money(150000, "JPY"), "JPY 1.500,00")

  test("numbers render zero, negatives and millions"):
    assertEquals(ptBr.number(BigDecimal(0)), "0")
    assertEquals(en.number(BigDecimal(0)), "0")
    assertEquals(ptBr.number(BigDecimal("-1234.5")), "-1.234,5")
    assertEquals(en.number(BigDecimal("1000000")), "1,000,000")

  test("numbers drop trailing zeros the value does not need"):
    assertEquals(ptBr.number(BigDecimal("1.50")), "1,5")
    assertEquals(en.number(BigDecimal("2.00")), "2")

  test("counts render zero and negatives"):
    assertEquals(en.count(0), "0")
    assertEquals(ptBr.count(-1234), "-1.234")
    assertEquals(en.count(-1234), "-1,234")

  test("durations read in days, hours, minutes and seconds, skipping zero parts"):
    assertEquals(ptBr.duration(90.minutes), "1 h 30 min")
    assertEquals(en.duration(90.minutes), "1 h 30 min")
    assertEquals(ptBr.duration(7.days), "7 dias")
    assertEquals(en.duration(7.days), "7 days")
    assertEquals(ptBr.duration(1.day + 2.hours + 45.seconds), "1 dia 2 h 45 s")
    assertEquals(en.duration(1.day + 5.minutes), "1 day 5 min")
    assertEquals(ptBr.duration(1500.days), "1.500 dias")

  test("a duration under a second reads in milliseconds, zero in minutes, a negative signed"):
    assertEquals(en.duration(250.millis), "250 ms")
    assertEquals(ptBr.duration(1200.millis), "1 s")
    assertEquals(en.duration(0.millis), "0 min")
    assertEquals(ptBr.duration((-90L).minutes), "-1 h 30 min")
