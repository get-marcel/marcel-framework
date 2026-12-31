package marcel.test

import java.time.{Instant, LocalDate, LocalTime, YearMonth}

import io.circe.Json
import marcel.codec.*
import marcel.core.{EnumName, RefTo, encodeAsMap}
import marcel.forms.{EditConflictMessage, FormSchema}
import marcel.i18n.{Catalog, Locale, Messages}
import marcel.values.*
import munit.FunSuite

class EditConflictMessageSpec extends FunSuite:
  import EditConflictMessageSpec.*

  private val portuguese: Messages =
    val catalog = FrameworkCatalog.ptBrCatalog
    val enums = Map(EnumName("BookingState") -> Map("InReview" -> "Em análise"))
    Messages.of(Locale.PtBr, Catalog(catalog.locale, catalog.messages, enums))

  private def said(field: String, now: Booking, messages: Messages): String =
    val current = encodeAsMap(now).getOrElse(field, Json.Null)
    messages(EditConflictMessage.of(FormSchema[Booking].fieldsByName(field), current, messages))

  private def assertValue(
      field: String,
      now: Booking = booking
  )(english: String, translated: String)(using
      munit.Location
  ): Unit =
    assertEquals(said(field, now, Messages.source), s"Current value: $english")
    assertEquals(said(field, now, portuguese), s"Valor atual: $translated")

  test("a yes or no, an enum and a duration say their value in the reader's language"):
    assertValue("isPaid")("Yes", "Sim")
    assertValue("isPaid", booking.copy(isPaid = false))("No", "Não")
    assertValue("state")("In review", "Em análise")
    assertValue("length")("1 day 2 h", "1 dia 2 h")

  test("a number, an amount, a date and an instant follow the reader's format"):
    assertValue("guests")("1,200", "1.200")
    assertValue("price")("R$1,250.00", "R$ 1.250,00")
    assertValue("dueOn")("Jun 1, 2026", "01/06/2026")
    assertValue("paidAt")("Jun 1, 2026 at 9:00 AM", "01/06/2026 às 09:00")

  test("a month, a week and a time read as dates, not as they are stored"):
    assertValue("month")("November 2026", "novembro de 2026")
    assertValue("week")("Week 7, 2026", "Semana 7 de 2026")
    assertValue("time")("2:30 PM", "14:30")

  test("an interval says both ends as the form names them"):
    assertValue("stay")("Jun 1, 2026 – Jun 3, 2026", "01/06/2026 – 03/06/2026")
    assertValue("season")("January 2026 – April 2026", "janeiro de 2026 – abril de 2026")
    assertValue("hours")("8:00 AM – 6:00 PM", "08:00 – 18:00")
    assertValue("slot")(
      "Jun 1, 2026 at 9:00 AM – Jun 1, 2026 at 10:30 AM",
      "01/06/2026 às 09:00 – 01/06/2026 às 10:30"
    )

  test("a long text is cut short"):
    assertValue("title")("a" * 80 + "…", "a" * 80 + "…")

  test("a reference only says that it changed, and an emptied field that it was emptied"):
    assertEquals(
      said("previous", booking, portuguese),
      "Este valor mudou enquanto você editava."
    )
    assertEquals(
      said("previous", booking.copy(previous = None), portuguese),
      "Este campo foi esvaziado enquanto você editava."
    )

object EditConflictMessageSpec:
  enum BookingState derives EnumCodec:
    case Open, InReview

  final case class Booking(
      guests: Int,
      price: MoneyCents["BRL"],
      dueOn: LocalDate,
      paidAt: Instant,
      isPaid: Boolean,
      state: BookingState,
      length: PositiveDuration,
      month: YearMonth,
      week: YearWeek,
      time: LocalTime,
      stay: DateInterval.Inclusive,
      season: MonthInterval.Exclusive,
      hours: TimeOfDayInterval,
      slot: DateTimeInterval,
      title: String,
      previous: Option[RefTo[PatchFormHandleSpec.Task]]
  ) derives MarcelCodec

  private def built[A](value: Either[?, A]): A =
    value.getOrElse(throw IllegalStateException(s"expected a value, got $value"))

  val booking: Booking = Booking(
    guests = 1200,
    price = MoneyCents.unsafe["BRL"](125000),
    dueOn = LocalDate.of(2026, 6, 1),
    paidAt = Instant.parse("2026-06-01T12:00:00Z"),
    isPaid = true,
    state = BookingState.InReview,
    length = built(PositiveDuration.ofHours(26)),
    month = YearMonth.of(2026, 11),
    week = YearWeek.unsafe("2026-W07"),
    time = LocalTime.of(14, 30),
    stay = built(DateInterval.Inclusive.of(LocalDate.of(2026, 6, 1), LocalDate.of(2026, 6, 3))),
    season = built(MonthInterval.Exclusive.of(YearMonth.of(2026, 1), YearMonth.of(2026, 4))),
    hours = built(TimeOfDayInterval.exclusive(LocalTime.of(8, 0), LocalTime.of(18, 0))),
    slot = built(
      DateTimeInterval.exclusive(
        Instant.parse("2026-06-01T12:00:00Z"),
        Instant.parse("2026-06-01T13:30:00Z")
      )
    ),
    title = "a" * 200,
    previous = Some(RefTo("t-2"))
  )
