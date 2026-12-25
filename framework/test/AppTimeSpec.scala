package marcel.test

import marcel.core.AppTime
import munit.FunSuite

import java.time.format.DateTimeFormatter
import java.time.{Instant, LocalDateTime, ZoneOffset}

/** `AppTime` is the DISPLAY/INPUT boundary between UTC storage (epoch-millis `Instant`) and the
  * app's fixed -03:00 wall clock. The whole point is the off-by-one it prevents: an instant just
  * after 00:00 UTC is still the previous calendar day in the app zone. These tests pin the
  * conversion with instants chosen to straddle midnight.
  */
class AppTimeSpec extends FunSuite:

  // 2026-06-18T14:30 in the app zone is 17:30 UTC.
  private val appZoneAfternoon: Instant = Instant.parse("2026-06-18T17:30:00Z")

  // 2026-06-19T00:30 UTC is still 2026-06-18 at 21:30 in the app zone — the classic off-by-one.
  private val justAfterUtcMidnight: Instant = Instant.parse("2026-06-19T00:30:00Z")

  test("zone is the fixed -03:00 offset, not a named region (Scala.js ships no tzdb)"):
    assertEquals(AppTime.zone, ZoneOffset.of("-03:00"))

  // toLocal

  test("toLocal renders an instant as app-zone wall-clock time"):
    assertEquals(AppTime.toLocal(appZoneAfternoon), LocalDateTime.parse("2026-06-18T14:30:00"))

  test("toLocal keeps an instant past UTC midnight on the previous app-zone calendar day"):
    assertEquals(AppTime.toLocal(justAfterUtcMidnight), LocalDateTime.parse("2026-06-18T21:30:00"))

  test("toLocal shifts an instant at the epoch back into 1969"):
    assertEquals(AppTime.toLocal(Instant.EPOCH), LocalDateTime.parse("1969-12-31T21:00:00"))

  test("toLocal preserves sub-second precision"):
    val withNanos = Instant.parse("2026-06-18T17:30:00.123456789Z")
    assertEquals(AppTime.toLocal(withNanos), LocalDateTime.parse("2026-06-18T14:30:00.123456789"))

  // formatLocal

  private val brazilianDateTime: DateTimeFormatter =
    DateTimeFormatter.ofPattern("dd/MM/yyyy HH:mm")

  test("formatLocal formats the app-zone wall clock, not the UTC one"):
    assertEquals(AppTime.formatLocal(appZoneAfternoon, brazilianDateTime), "18/06/2026 14:30")

  test("formatLocal keeps an instant past UTC midnight on the previous calendar day"):
    assertEquals(AppTime.formatLocal(justAfterUtcMidnight, brazilianDateTime), "18/06/2026 21:30")

  test("formatLocal supports a date-only formatter"):
    val dayOnly = DateTimeFormatter.ofPattern("yyyy-MM-dd")
    assertEquals(AppTime.formatLocal(justAfterUtcMidnight, dayOnly), "2026-06-18")

  test("formatLocal agrees with formatting toLocal by hand"):
    assertEquals(
      AppTime.formatLocal(appZoneAfternoon, brazilianDateTime),
      brazilianDateTime.format(AppTime.toLocal(appZoneAfternoon))
    )
