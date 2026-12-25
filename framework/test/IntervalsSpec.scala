package marcel.test

import io.circe.{CursorOp, Decoder, DecodingFailure, Encoder, Json}
import io.circe.parser.parse
import io.circe.syntax.*
import marcel.forms.*
import marcel.read.*
import marcel.values.*
import munit.FunSuite

import java.time.{Duration, Instant, LocalDate, LocalTime, YearMonth}
import IntervalTestSupport.built

class IntervalsSpec extends FunSuite:

  private def instant(text: String): Instant = Instant.parse(text)

  private def json(text: String): Json = parse(text).fold(throw _, identity)

  private def decodeField[A: Decoder](payload: String): Decoder.Result[A] =
    json(payload).hcursor.downField("period").as[A]

  private def assertRejectedAtField[A: Decoder](payload: String, code: String)(using
      munit.Location
  ): Unit =
    decodeField[A](payload) match
      case Left(failure: DecodingFailure) =>
        assertEquals(failure.message, code)
        assertEquals(
          failure.history.collectFirst { case CursorOp.DownField(field) => field },
          Some("period")
        )
      case Right(value) => fail(s"decoded $value")

  private def assertRoundTrips[A: Encoder: Decoder](value: A, wire: String)(using
      munit.Location
  ): Unit =
    assertEquals(value.asJson, json(wire))
    assertEquals(json(wire).as[A], Right(value))

  private val noon = instant("2026-11-04T12:00:00Z")
  private val onePm = instant("2026-11-04T13:00:00Z")
  private val twoPm = instant("2026-11-04T14:00:00Z")
  private val noonToTwo = built(DateTimeInterval.exclusive(noon, twoPm))

  private val earliestMillis = Instant.ofEpochMilli(Long.MinValue)
  private val latestMillis = Instant.ofEpochMilli(Long.MaxValue)

  test("DateTimeInterval.exclusive accepts start before end and rejects an empty or inverted one"):
    assertEquals(
      DateTimeInterval.exclusive(noon, onePm).map(i => (i.start, i.end)),
      Right((noon, onePm))
    )
    assertEquals(DateTimeInterval.exclusive(noon, noon), Left(IntervalError.EndNotAfterStart))
    assertEquals(DateTimeInterval.exclusive(onePm, noon), Left(IntervalError.EndNotAfterStart))

  test("DateTimeInterval.exclusive truncates to milliseconds before comparing"):
    val withNanos = noon.plusNanos(999_999)
    assertEquals(DateTimeInterval.exclusive(noon, withNanos), Left(IntervalError.EndNotAfterStart))
    assertEquals(DateTimeInterval.exclusive(withNanos, onePm).map(_.start), Right(noon))

  test("DateTimeInterval round-trips the widest epoch millis"):
    assertRoundTrips(
      built(DateTimeInterval.exclusive(earliestMillis, latestMillis)),
      s"""{"start":${Long.MinValue},"end":${Long.MaxValue}}"""
    )

  test("DateTimeInterval.starting ends one length after its millisecond start"):
    val ninety = PositiveDuration.ofMinutes(90).fold(error => fail(error.code), identity)
    assertEquals(
      DateTimeInterval.starting(noon.plusNanos(999_999), ninety),
      built(DateTimeInterval.exclusive(noon, instant("2026-11-04T13:30:00Z")))
    )

  test("DateTimeInterval: duration, half-open contains, overlaps and encloses"):
    assertEquals(noonToTwo.duration, Duration.ofHours(2))
    assert(noonToTwo.contains(noon))
    assert(noonToTwo.contains(onePm))
    assert(!noonToTwo.contains(twoPm))
    assert(!noonToTwo.contains(noon.minusMillis(1)))
    val oneToThree = built(DateTimeInterval.exclusive(onePm, twoPm.plusSeconds(3600)))
    val touching = built(DateTimeInterval.exclusive(twoPm, twoPm.plusSeconds(60)))
    assert(noonToTwo.overlaps(oneToThree))
    assert(oneToThree.overlaps(noonToTwo))
    assert(!noonToTwo.overlaps(touching))
    assert(noonToTwo.encloses(built(DateTimeInterval.exclusive(onePm, twoPm))))
    assert(noonToTwo.encloses(noonToTwo))
    assert(!noonToTwo.encloses(oneToThree))

  test("DateTimeInterval: wire is epoch millis and orders by start, then end"):
    assertRoundTrips(noonToTwo, s"""{"start":${noon.toEpochMilli},"end":${twoPm.toEpochMilli}}""")
    val noonToOne = built(DateTimeInterval.exclusive(noon, onePm))
    val oneMinuteAtOne = built(DateTimeInterval.exclusive(onePm, onePm.plusSeconds(60)))
    assertEquals(
      List(oneMinuteAtOne, noonToTwo, noonToOne).sorted,
      List(noonToOne, noonToTwo, oneMinuteAtOne)
    )

  test("DateTimeInterval decoder reports every failure as a code at the interval field"):
    val start = noon.toEpochMilli
    val end = onePm.toEpochMilli
    assertRejectedAtField[DateTimeInterval](
      s"""{"period":{"start":$end,"end":$start}}""",
      "INTERVAL_END_NOT_AFTER_START"
    )
    assertRejectedAtField[DateTimeInterval](
      s"""{"period":{"start":$start,"end":$start}}""",
      "INTERVAL_END_NOT_AFTER_START"
    )
    assertRejectedAtField[DateTimeInterval](s"""{"period":{"start":$start}}""", "INVALID_INTERVAL")
    assertRejectedAtField[DateTimeInterval](
      s"""{"period":{"start":"2026-11-04T12:00:00Z","end":$end}}""",
      "INVALID_INTERVAL"
    )
    assertRejectedAtField[DateTimeInterval]("""{"period":"soon"}""", "INVALID_INTERVAL")

  private def nov(day: Int): LocalDate = LocalDate.of(2026, 11, day)

  test("DateInterval.Inclusive.of includes the last day and Exclusive.of excludes its end"):
    val firstToThird = built(DateInterval.Inclusive.of(nov(1), nov(3)))
    assertEquals((firstToThird.start, firstToThird.end), (nov(1), nov(4)))
    assertEquals(
      DateInterval.Exclusive.of(nov(1), nov(4)).map(interval => (interval.start, interval.end)),
      Right((nov(1), nov(4)))
    )
    assertEquals(DateInterval.Inclusive.of(nov(1), nov(1)).map(_.count), Right(1L))

  test("DateInterval: Inclusive rejects a last day before the first, Exclusive an end not after"):
    assertEquals(
      DateInterval.Inclusive.of(nov(3), nov(2)),
      Left(IntervalError.DateIntervalLastBeforeFirst)
    )
    assertEquals(DateInterval.Exclusive.of(nov(3), nov(3)), Left(IntervalError.EndNotAfterStart))
    assertEquals(DateInterval.Exclusive.of(nov(3), nov(2)), Left(IntervalError.EndNotAfterStart))

  test("DateInterval: the same days named by either end are different values"):
    val inclusive: DateInterval = built(DateInterval.Inclusive.of(nov(1), nov(3)))
    val exclusive: DateInterval = built(DateInterval.Exclusive.of(nov(1), nov(4)))
    assertNotEquals(inclusive, exclusive)
    assertEquals(inclusive.dates.toList, exclusive.dates.toList)
    assert(inclusive.encloses(exclusive) && exclusive.encloses(inclusive))

  test("DateInterval: last, count, dates, contains, overlaps and encloses"):
    val interval = built(DateInterval.Inclusive.of(nov(1), nov(3)))
    assertEquals(interval.last, nov(3))
    assertEquals(interval.count, 3L)
    assertEquals(interval.dates.toList, List(nov(1), nov(2), nov(3)))
    assert(interval.contains(nov(3)))
    assert(!interval.contains(nov(4)))
    assert(!interval.contains(nov(1).minusDays(1)))
    assert(interval.overlaps(built(DateInterval.Inclusive.of(nov(3), nov(5)))))
    assert(!interval.overlaps(built(DateInterval.Inclusive.of(nov(4), nov(5)))))
    assert(interval.encloses(interval))
    assert(interval.encloses(built(DateInterval.Inclusive.of(nov(2), nov(3)))))
    assert(!interval.encloses(built(DateInterval.Inclusive.of(nov(2), nov(4)))))
    assert(!interval.encloses(built(DateInterval.Inclusive.of(nov(1).minusDays(1), nov(1)))))

  test("DateInterval.dates walks an interval of billions of days lazily"):
    val first = LocalDate.of(-200_000_000, 1, 1)
    val huge = built(DateInterval.Exclusive.of(first, LocalDate.of(200_000_000, 1, 1)))
    assertEquals(huge.dates.take(2).toList, List(first, first.plusDays(1)))

  test("DateInterval.toInterval spans app-zone midnights"):
    assertEquals(
      built(DateInterval.Inclusive.of(nov(1), nov(2))).toInterval,
      built(
        DateTimeInterval.exclusive(
          instant("2026-11-01T03:00:00Z"),
          instant("2026-11-03T03:00:00Z")
        )
      )
    )

  test("DateInterval: wire holds the exclusive end, decoding rejects disorder at the field"):
    assertRoundTrips(
      built(DateInterval.Inclusive.of(nov(1), nov(3))),
      """{"start":"2026-11-01","end":"2026-11-04"}"""
    )
    assertRoundTrips(
      built(DateInterval.Exclusive.of(nov(1), nov(4))),
      """{"start":"2026-11-01","end":"2026-11-04"}"""
    )
    assertRoundTrips(
      built(DateInterval.Inclusive.of(LocalDate.of(9999, 12, 31), LocalDate.of(9999, 12, 31))),
      """{"start":"9999-12-31","end":"+10000-01-01"}"""
    )
    assertRejectedAtField[DateInterval.Inclusive](
      """{"period":{"start":"2026-11-04","end":"2026-11-04"}}""",
      "INTERVAL_END_NOT_AFTER_START"
    )
    assertRejectedAtField[DateInterval.Inclusive](
      """{"period":{"start":"2026-11-04","end":"2026-11-01"}}""",
      "INTERVAL_END_NOT_AFTER_START"
    )
    assertRejectedAtField[DateInterval.Inclusive](
      """{"period":{"start":"2026-11-04","end":"04/11/2026"}}""",
      "INVALID_INTERVAL"
    )

  private def month(value: Int): YearMonth = YearMonth.of(2026, value)

  test("MonthInterval.Inclusive.of includes the last month and Exclusive.of excludes its end"):
    val firstQuarter = built(MonthInterval.Inclusive.of(month(1), month(3)))
    assertEquals((firstQuarter.start, firstQuarter.end), (month(1), month(4)))
    assertEquals(
      MonthInterval.Exclusive
        .of(month(1), month(4))
        .map(interval => (interval.start, interval.end)),
      Right((month(1), month(4)))
    )
    assertEquals(MonthInterval.Inclusive.of(month(3), month(3)).map(_.count), Right(1L))
    assertEquals(
      MonthInterval.Inclusive.of(month(3), month(2)),
      Left(IntervalError.MonthIntervalLastBeforeFirst)
    )
    assertEquals(
      MonthInterval.Exclusive.of(month(3), month(3)),
      Left(IntervalError.EndNotAfterStart)
    )
    assertEquals(
      MonthInterval.Exclusive.of(month(3), month(2)),
      Left(IntervalError.EndNotAfterStart)
    )

  test("MonthInterval: last, count, contains, overlaps and encloses"):
    val firstQuarter = built(MonthInterval.Inclusive.of(month(1), month(3)))
    assertEquals(firstQuarter.last, month(3))
    assertEquals(firstQuarter.count, 3L)
    assert(firstQuarter.contains(month(1)))
    assert(firstQuarter.contains(month(3)))
    assert(!firstQuarter.contains(month(4)))
    assert(!firstQuarter.contains(YearMonth.of(2025, 12)))
    assert(firstQuarter.overlaps(built(MonthInterval.Inclusive.of(month(3), month(5)))))
    assert(built(MonthInterval.Inclusive.of(month(3), month(5))).overlaps(firstQuarter))
    assert(!firstQuarter.overlaps(built(MonthInterval.Inclusive.of(month(4), month(6)))))
    assert(firstQuarter.encloses(firstQuarter))
    assert(firstQuarter.encloses(built(MonthInterval.Inclusive.of(month(2), month(3)))))
    assert(!firstQuarter.encloses(built(MonthInterval.Inclusive.of(month(2), month(4)))))

  test("MonthInterval: wire is yyyy-MM with the exclusive end"):
    assertRoundTrips(
      built(MonthInterval.Inclusive.of(month(1), month(3))),
      """{"start":"2026-01","end":"2026-04"}"""
    )
    assertRoundTrips(
      built(MonthInterval.Inclusive.of(YearMonth.of(9999, 12), YearMonth.of(9999, 12))),
      """{"start":"9999-12","end":"+10000-01"}"""
    )
    assertRejectedAtField[MonthInterval.Exclusive](
      """{"period":{"start":"9999-12","end":"10000-01"}}""",
      "INVALID_INTERVAL"
    )
    assertRejectedAtField[MonthInterval.Exclusive](
      """{"period":{"start":"2026-04","end":"2026-01"}}""",
      "INTERVAL_END_NOT_AFTER_START"
    )
    assertRejectedAtField[MonthInterval.Exclusive](
      """{"period":{"start":"2026-13","end":"2027-01"}}""",
      "INVALID_INTERVAL"
    )

  private def at(hour: Int, minute: Int = 0): LocalTime = LocalTime.of(hour, minute)

  private val office = built(TimeOfDayInterval.exclusive(at(9), at(18)))
  private val overnight = built(TimeOfDayInterval.exclusive(at(22), at(2)))
  private val evening = built(TimeOfDayInterval.exclusive(at(18), at(0)))

  test("TimeOfDayInterval.exclusive rejects only an empty interval"):
    assertEquals(
      TimeOfDayInterval.exclusive(at(9), at(9)),
      Left(IntervalError.TimeOfDayIntervalEmpty)
    )
    assertEquals(
      TimeOfDayInterval.exclusive(at(9), at(9).plusNanos(1)),
      Left(IntervalError.TimeOfDayIntervalEmpty)
    )
    assertEquals(
      TimeOfDayInterval.exclusive(at(22), at(2)).map(interval => (interval.start, interval.end)),
      Right((at(22), at(2)))
    )

  test("TimeOfDayInterval: an end before the start ends on the next day"):
    assert(!office.crossesMidnight)
    assert(overnight.crossesMidnight)
    assert(evening.crossesMidnight)

  test("TimeOfDayInterval.contains wraps around midnight"):
    assert(office.contains(at(9)))
    assert(!office.contains(at(18)))
    assert(!office.contains(at(8, 59)))
    assert(overnight.contains(at(23)))
    assert(overnight.contains(at(0)))
    assert(overnight.contains(at(1, 59)))
    assert(!overnight.contains(at(2)))
    assert(!overnight.contains(at(12)))
    assert(evening.contains(at(23, 59)))
    assert(!evening.contains(at(0)))

  test("TimeOfDayInterval.overlaps counts overnight hours"):
    assert(overnight.overlaps(built(TimeOfDayInterval.exclusive(at(1), at(3)))))
    assert(built(TimeOfDayInterval.exclusive(at(1), at(3))).overlaps(overnight))
    assert(overnight.overlaps(evening))
    assert(!overnight.overlaps(built(TimeOfDayInterval.exclusive(at(2), at(22)))))
    assert(!office.overlaps(evening))
    assert(office.overlaps(built(TimeOfDayInterval.exclusive(at(17), at(10)))))

  private def hours(start: Int, end: Int): TimeOfDayInterval =
    built(TimeOfDayInterval.exclusive(at(start), at(end)))

  test("TimeOfDayInterval.encloses compares the hours of the day each interval covers"):
    assert(overnight.encloses(hours(23, 1)))
    assert(!overnight.encloses(hours(21, 23)))
    assert(!overnight.encloses(hours(1, 3)))
    assert(!office.encloses(hours(17, 1)))
    assert(office.encloses(hours(10, 17)))
    assert(!hours(10, 17).encloses(office))
    assert(evening.encloses(hours(20, 0)))
    assert(!evening.encloses(hours(23, 1)))
    assert(!office.encloses(overnight))
    List(office, overnight, evening).foreach(interval => assert(interval.encloses(interval)))

  test("TimeOfDayInterval.encloses when both intervals cross midnight"):
    val lateNight = hours(20, 4)
    assert(lateNight.encloses(overnight))
    assert(!overnight.encloses(lateNight))
    assert(lateNight.encloses(hours(20, 0)))
    assert(!lateNight.encloses(hours(19, 3)))
    assert(!lateNight.encloses(hours(21, 5)))

  test("TimeOfDayInterval.on places the hours on a date in the app zone"):
    assertEquals(
      office.on(nov(4)),
      built(
        DateTimeInterval.exclusive(
          instant("2026-11-04T12:00:00Z"),
          instant("2026-11-04T21:00:00Z")
        )
      )
    )
    assertEquals(
      overnight.on(nov(4)),
      built(
        DateTimeInterval.exclusive(
          instant("2026-11-05T01:00:00Z"),
          instant("2026-11-05T05:00:00Z")
        )
      )
    )
    assertEquals(
      evening.on(nov(4)),
      built(
        DateTimeInterval.exclusive(
          instant("2026-11-04T21:00:00Z"),
          instant("2026-11-05T03:00:00Z")
        )
      )
    )

  test("TimeOfDayInterval: wire is HH:mm and decoding rejects an empty interval at the field"):
    assertRoundTrips(overnight, """{"start":"22:00","end":"02:00"}""")
    assertEquals(
      json("""{"start":"09:30:15","end":"10:00:00"}""").as[TimeOfDayInterval],
      Right(built(TimeOfDayInterval.exclusive(LocalTime.of(9, 30, 15), at(10))))
    )
    assertRejectedAtField[TimeOfDayInterval](
      """{"period":{"start":"09:00","end":"09:00:00"}}""",
      "TIME_OF_DAY_INTERVAL_EMPTY"
    )
    assertRejectedAtField[TimeOfDayInterval](
      """{"period":{"start":"9:00","end":"10:00"}}""",
      "INVALID_INTERVAL"
    )
    assertRejectedAtField[TimeOfDayInterval]("""{"period":{"end":"10:00"}}""", "INVALID_INTERVAL")

  test("each interval failure code renders through its built-in validation code"):
    FrameworkCatalog.assertRenders(
      ValidationCode.InvalidInterval.message,
      "Enter a valid start and end",
      "Informe um início e um fim válidos"
    )
    FrameworkCatalog.assertRenders(
      IntervalError.EndNotAfterStart.code.message,
      "The end must be after the start",
      "O fim deve ser depois do início"
    )
    FrameworkCatalog.assertRenders(
      IntervalError.DateIntervalLastBeforeFirst.code.message,
      "The last day must be on or after the first day",
      "O último dia deve ser igual ou posterior ao primeiro"
    )
    FrameworkCatalog.assertRenders(
      IntervalError.MonthIntervalLastBeforeFirst.code.message,
      "The last month must be on or after the first month",
      "O último mês deve ser igual ou posterior ao primeiro"
    )
    FrameworkCatalog.assertRenders(
      IntervalError.TimeOfDayIntervalEmpty.code.message,
      "The end time must differ from the start time",
      "O horário de fim deve ser diferente do de início"
    )

  test("IntervalEnd round-trips its wire name and rejects any other"):
    assertRoundTrips(IntervalEnd.Inclusive, "\"inclusive\"")
    assertRoundTrips(IntervalEnd.Exclusive, "\"exclusive\"")
    assert(json("\"last\"").as[IntervalEnd].isLeft)

  test("no Mirror builds an interval around its checked constructors"):
    import scala.compiletime.testing.typeChecks
    assert(typeChecks("summon[scala.deriving.Mirror.ProductOf[MirrorProbe]]"))
    assert(!typeChecks("summon[scala.deriving.Mirror.ProductOf[DateTimeInterval]]"))
    assert(!typeChecks("summon[scala.deriving.Mirror.ProductOf[DateInterval.Inclusive]]"))
    assert(!typeChecks("summon[scala.deriving.Mirror.ProductOf[DateInterval.Exclusive]]"))
    assert(!typeChecks("summon[scala.deriving.Mirror.ProductOf[MonthInterval.Inclusive]]"))
    assert(!typeChecks("summon[scala.deriving.Mirror.ProductOf[MonthInterval.Exclusive]]"))
    assert(!typeChecks("summon[scala.deriving.Mirror.ProductOf[TimeOfDayInterval]]"))

final case class MirrorProbe(start: LocalDate, end: LocalDate)
