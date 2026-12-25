package marcel.effects

import java.time.Instant

/** Framework-shipped effect port for the system clock. The trait is a pure contract over a JS-safe
  * return type, so it lives in `shared/` — both the JVM handler/migration paths and (potentially)
  * cross-compiled call sites can reference it. The Live impl (`SystemClock`) and the deterministic
  * test fake (`FrozenClock`) are JVM-only and live in `framework/jvm/effects/clock.scala`.
  *
  * Apps that need a deterministic "now" — computing deadlines, expirations, OTP windows,
  * signed-token issuance, anything where a non-deterministic `Instant.now()` inside a handler would
  * otherwise leak into the event log via the values it produces — add `clock: Clock = SystemClock`
  * to their `AppEffects` registry and call `ports.clock.now_!()` instead of
  * `java.time.Instant.now()`.
  *
  * `Migration.run` also receives a `Clock`: a migration MAY read the clock (it runs once at boot,
  * outside replay, and the value it produces is frozen into the emitted events). See the
  * `data-migration` and `clock-and-random` skills.
  */
trait Clock:
  def now_!()(using ReadEffect): Instant
