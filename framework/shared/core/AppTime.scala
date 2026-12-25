package marcel.core

import java.time.format.DateTimeFormatter
import java.time.{Instant, LocalDate, LocalDateTime, ZoneOffset}

/** The app's single timezone, and the date/time helpers that use it. Date/time math at the DISPLAY
  * and INPUT boundary must use this zone, never UTC — otherwise "today" and parsed `<input
  * type=datetime-local>` values land on the wrong calendar day (the classic off-by-one after 21:00
  * BRT).
  *
  * Storage stays UTC: an entity's `Instant` field is epoch-millis (zoneless) and the codec keeps it
  * that way. These helpers only convert at the edges — what day is it, how to render an `Instant`
  * as a local date-time.
  *
  * `zone` is a FIXED offset on purpose (São Paulo, -03:00), NOT a named `ZoneId`: scala-java-time
  * ships no tzdb, so `ZoneId.of("America/Sao_Paulo")` — and even `Clock.systemDefaultZone()` when
  * the browser is in a named region — THROWS on Scala.js. A fixed offset resolves identically on
  * JVM and JS. Brazil has had no DST since 2019, so the offset is correct going forward.
  *
  * There is intentionally NO app-level config knob for the zone yet (apps consume the framework as
  * a JAR — this constant is not overridable from app code). The framework is BR-only for now; a
  * different region means forking this constant, until a configurable-zone follow-up lands.
  *
  * Rule for the agent and the reviewer: in view / input / scheduling code, use these helpers —
  * never `ZoneOffset.UTC`, `Clock.systemUTC()`, or a bare `LocalDate.now()`.
  */
object AppTime:

  /** The app's timezone: São Paulo, fixed -03:00 (see the object doc for why it is a fixed offset).
    */
  val zone: ZoneOffset = ZoneOffset.of("-03:00")

  def today(): LocalDate = LocalDate.now(zone)

  def toLocal(instant: Instant): LocalDateTime =
    LocalDateTime.ofInstant(instant, zone)

  def formatLocal(instant: Instant, fmt: DateTimeFormatter): String =
    fmt.format(toLocal(instant))
