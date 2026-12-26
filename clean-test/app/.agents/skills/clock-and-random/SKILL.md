---
name: "clock-and-random"
description: "Use when a handler or a spec's `validate` needs the current time (`Instant.now`, deadlines, expirations, business-time comparisons) or random bytes / UUIDs / longs that should NOT leak directly from `System.currentTimeMillis` / `SecureRandom`. The framework ships `Clock` and `Random` effect ports plus deterministic fakes (`FrozenClock`, `SeededRandom`); this skill shows how to wire them into `CommandPorts` and substitute them in tests."
---

# Clock and Random — framework-shipped effect ports

Two ports that come from the framework, not the app: `marcel.effects.Clock`
and `marcel.effects.Random`. Use them when a handler would otherwise
call `Instant.now()` or `new SecureRandom().nextLong()` directly —
those calls are non-deterministic and leak into the values you persist,
making replay (and tests) reproduce different results each run.

Both follow the `external-effect` skill's shape exactly. The framework
ships Live (`SystemClock`, `SecureRandomPort`) and the canonical
test-time fakes (`FrozenClock(at)`, `SeededRandom(seed)`).

These ports' methods take `ReadEffect`, so they live on `CommandPorts` (the
registry command `Handler`s receive as `ports`). Async-only ports live on the
`Ports` superset instead — see the `external-effect` skill.

## When to use the ports

- **Clock**: any time a handler needs the current `Instant`. The
  framework already fills `createdAt` / `updatedAt` on entities, so you
  don't need `Clock` for those. You DO need it for: deadlines (e.g.
  "expires 30 days from now"), business-time comparisons
  ("is this booking in the past?"), age computations.
- **Random**: any time a handler mints a non-replayable value derived
  from random bits. Examples: raffle draws, shuffle seeds, idempotency
  keys you generate yourself, public slugs. Don't use this for entity
  refs — those are minted by the runtime (already deterministic per
  write).

The skeleton's `CommandPorts` already carries `clock`. Add `random` when a
use case needs it.

## Wiring into `CommandPorts`

<!-- compile-check-skip: the app's own CommandPorts; the shared fixture declares the registry -->
```scala
// jvm/CommandPorts.scala
import marcel.effects.{Clock, FileStorage, Random, SecureRandomPort, SystemClock}

case class CommandPorts(
    fileStorage: FileStorage = FileStorage.fromEnv(),
    clock: Clock = SystemClock,
    random: Random = SecureRandomPort
)
```

`SystemClock` and `SecureRandomPort` are singleton objects that wire in
with no construction, secrets or config. Both follow the
class-plus-companion pattern so test fakes extend them and override
the IO method.

Type the fields as `Clock` and `Random` exactly: the traits, not the impls
and not a narrower type, which fails the app's compile. A command invocation
fixes the instant its `Clock` returns, and its `Random` draws are stable across
re-evaluations: when a handler re-runs after a concurrent commit, its k-th draw
of each kind returns the value the first run drew.

A ports registry holds side-effecting **ports only**, and the compiler enforces
it: a field whose declared type has no public `_!` method fails the app's
compile. See the `external-effect` skill for what to do with a field that isn't
a port.

## Using them from a handler

<!-- compile-check -->
```scala
import java.time.Duration

object OpenGiveawayHandler extends Handler(OpenGiveawayCommand):
  def handle(args: OpenGiveawayCommand, actor: User, ports: CommandPorts)(using
      db: Db
  ): Either[OperationError, List[EventDraft]] =
    val now = ports.clock.now_!()
    val closesAt = now.plus(Duration.ofDays(1))
    val tiebreakerSeed = ports.random.nextLong_!()
    Right(List(
      Giveaway
        .create(NewGiveaway(title = args.title, closesAt = closesAt, tiebreakerSeed = tiebreakerSeed))
        .draft
    ))
```

The `_!` suffix on `now_!`, `nextBytes_!`, `nextUuid_!`, `nextLong_!`
is the convention from the `external-effect` skill: these are
non-deterministic and substitutable.

## Reading time in `validate`

`CommandSpec.validate` receives the command's `clock` as its third
parameter; read "now" there once with `clock.now_!()` and pass the `Instant`
to shared helpers (which rules belong here: `APP-CODER-AGENTS.md`, command
`validate`):

<!-- compile-check -->
```scala
// shared/Commands.scala
import marcel.effects.Clock

case class RecordOutcomeCommand(appointmentId: RefTo[Appointment]) derives MarcelCodec

object RecordOutcomeCommand extends Authed[RecordOutcomeCommand]:
  def access = AccessRule.authenticated[Schema, RecordOutcomeCommand]
  def validate(args: RecordOutcomeCommand, db: Db, clock: Clock) =
    val now = clock.now_!()
    db.appointments.find(args.appointmentId) match
      case Some(appointment) if !AppointmentRules.hasEnded(appointment, now) =>
        List(Errors.appointmentNotOver)
      case _ => Nil
  def optimisticHint(args: RecordOutcomeCommand, db: Db) = Nil
```

## Credentials are authentication concerns

Do not build guest ownership, cancellation, tracking, magic-link, or device identity out of a
random value stored on a domain entity. Existing private records require a real authenticated
identity and an owner, scoped, or custom access rule. Password login and framework-owned session
credentials stay inside the authentication subsystem.

Randomness is still appropriate for non-authentication domain values such as idempotency keys,
lottery draws, randomized ordering, and non-secret public slugs. If a command argument or effect
parameter is genuinely sensitive, give its type a `SensitiveValue` instance so durable audit
arguments use keyed placeholders. That protects audit data; it does not grant authorization and
does not hide an entity field from normal projections.

## Substituting in tests

Use the framework-shipped fakes. Both have a constructor that pins
the result. In a Layer 2 runtime test, pin them with
`appOptions.commandPorts.map(_.copy(clock = FrozenClock(anchor), random = SeededRandom(42L)))`
(the `tests` skill's "Effect substitution").

`FrozenClock(at).now_!()` always returns `at`. `SeededRandom(seed)`
produces the same sequence of bytes / longs / UUIDs across runs for a
given seed. UUIDs from `SeededRandom` are stamped as version-4 / RFC
4122 random so consumers that validate variant don't reject.

With these wired, a test asserts exact deadlines, draws and public slugs.
A scenario pins both ports itself: the simulator owns the clock
(`.startingAt`, `.advance`) and `.withPort[Random]` picks the seed:

<!-- compile-check -->
```scala
// test/GiveawayScenarioSpec.scala
package app

import java.time.{Duration, Instant}
import marcel.effects.{Random, SeededRandom}
import marcel.simulator.*
import munit.CatsEffectSuite

class GiveawayScenarioSpec extends CatsEffectSuite:
  private val anchor = Instant.parse("2026-01-01T12:00:00Z")

  test("opening a giveaway closes it a day after the clock and keeps the seeded tiebreaker"):
    Scenario
      .of(AppMain, AppPorts.fakes)
      .startingAt(anchor)
      .withPort[Random](new SeededRandom(42L))
      .register("host@example.com", as = "host")
      .command("host", OpenGiveawayCommand(title = "Raffle"), creates = "giveaway".as[Giveaway])
      .expect("the deadline and the seed are the pinned ones")(world =>
        val giveaway = world.entityFor("giveaway")
        assertEquals(giveaway.closesAt, anchor.plus(Duration.ofDays(1)))
        assertEquals(giveaway.tiebreakerSeed, new java.util.Random(42L).nextLong())
      )
      .run()
      .map(trace => assertEquals(trace.rejections, Nil))
```

## Reminders

- **Add `random` only when a use case draws random values.** `clock` ships
  in the skeleton's `CommandPorts`.
- **Don't reach for `Instant.now()` / `SecureRandom` directly.** Once
  `Clock` / `Random` are in `CommandPorts`, the rule is: call them via
  `ports.clock.*` / `ports.random.*` from handlers. Bypassing the port
  defeats determinism and breaks the test suite's ability to pin
  values.
- **Framework-managed timestamps stay framework-managed.** `createdAt`
  and `updatedAt` on entities come from the runtime, not from
  `Clock`. You don't substitute those — the framework injects them
  itself (and tests using `FrozenClock` won't change them).

## Reference

- `marcel.effects.Clock` — `def now_!()(using ReadEffect): Instant`.
- `marcel.effects.SystemClock` — singleton Live; delegates to
  `Instant.now()`.
- `marcel.effects.FrozenClock(at: Instant)` — fake; `now_!` always
  returns `at`. `FrozenClock.at(t)` is the factory alias.
- `marcel.effects.Random` — `nextLong_!()`, `nextBytes_!(n)`,
  `nextUuid_!()`.
- `marcel.effects.SecureRandomPort` — singleton Live; backed by
  `java.security.SecureRandom`.
- `marcel.effects.SeededRandom(seed: Long)` — fake; deterministic
  sequence for a given seed. `SeededRandom.seeded(seed)` is the factory
  alias.

See the `external-effect` skill for the broader port pattern (trait +
`derives Effect` + `_!` suffix + fake-by-extension + transitivity).
