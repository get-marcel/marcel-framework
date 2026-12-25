package marcel.test

import io.circe.Json
import marcel.core.*
import marcel.auth.SubmittedPassword
import marcel.effects.{
  ConvergentWriteEffect,
  EffectJournal,
  EffectOperationGuard,
  EffectRewire,
  JournalEvaluation,
  NonIdempotentWriteEffect,
  Random,
  SeededRandom
}
import munit.FunSuite

/** Covers `EffectRewire.derived`: trait-typed ports get wrapped (journal once per `_!` call,
  * delegate to the original), portless fields pass through, `Unit`/no-port registries are noop,
  * encoder fallback uses `toString`, and concrete-class fields are a compile error pointing at the
  * port-trait convention.
  */
class EffectRewireSpec extends FunSuite:

  trait Greeter:
    def greet_!(name: String, times: Int): String
    final def shout(s: String): String = s.toUpperCase

  class GreeterLive extends Greeter:
    def greet_!(name: String, times: Int): String = s"hi $name" * times

  /** Concrete class port (parameterless ctor) — wrappable by subclassing. */
  class Ticker:
    def tick_!(): Int = 7

  /** Result type with no circe Encoder — exercises the toString fallback. */
  final class Opaque(val tag: String):
    override def toString: String = s"Opaque($tag)"

  trait Opaques:
    def mk_!(tag: String): Opaque

  object OpaquesLive extends Opaques:
    def mk_!(tag: String): Opaque = new Opaque(tag)

  trait Blobs:
    def put_!(key: String, bytes: Array[Byte]): Int

  object BlobsLive extends Blobs:
    def put_!(key: String, bytes: Array[Byte]): Int = bytes.length

  final case class Credentials(user: String, password: SubmittedPassword)

  trait Accounts:
    def login_!(credentials: Credentials): Boolean

  object AccountsLive extends Accounts:
    def login_!(credentials: Credentials): Boolean = credentials.user.nonEmpty

  case class Registry(
      greeter: Greeter = new GreeterLive,
      ticker: Ticker = new Ticker,
      opaques: Opaques = OpaquesLive,
      blobs: Blobs = BlobsLive,
      accounts: Accounts = AccountsLive,
      label: String = "plain"
  )

  case class DrawRegistry(random: Random = SeededRandom(1L), ticker: Ticker = new Ticker)

  case class Portless(label: String = "nothing-to-trace")

  private def freshJournal(): EffectJournal =
    new EffectJournal(CommandName("Cmd"))

  private def rewiredIn(journal: EffectJournal, registry: Registry = Registry()): Registry =
    summon[EffectRewire[Registry]].rewire(registry, journal.startEvaluation())

  test("trait-typed port: `_!` goes through the journal exactly once and delegates"):
    val journal = freshJournal()
    val rewired = rewiredIn(journal)
    assertEquals(rewired.greeter.greet_!("ana", 2), "hi anahi ana")
    val entry = journal.entries match
      case List(e) => e
      case other => fail(s"expected exactly one entry, got $other")
    assertEquals(entry.call.port, "greeter")
    assertEquals(entry.call.method, "greet_!")
    assertEquals(
      entry.argsJson,
      Json.obj("name" -> Json.fromString("ana"), "times" -> Json.fromInt(2))
    )
    assertEquals(entry.outcome, Right(Json.fromString("hi anahi ana")))

  test("class-typed port with parameterless ctor: wrapped by subclassing"):
    val journal = freshJournal()
    val rewired = rewiredIn(journal)
    assertEquals(rewired.ticker.tick_!(), 7)
    assertEquals(
      journal.entries.map(e => (e.call.port, e.call.method)),
      List(("ticker", "tick_!"))
    )

  test("pure final helpers are inherited untouched — no journal entry"):
    val journal = freshJournal()
    val rewired = rewiredIn(journal)
    assertEquals(rewired.greeter.shout("ok"), "OK")
    assertEquals(journal.entries, Nil)

  trait Charger:
    def charge_!(cents: Long)(using NonIdempotentWriteEffect): String

  object ChargerLive extends Charger:
    def charge_!(cents: Long)(using NonIdempotentWriteEffect): String = s"ch_$cents"

  case class CapRegistry(charger: Charger = ChargerLive)

  test(
    "capability-carrying `_!`: wrapper reproduces the using clause, forwards the token, and keeps it out of the recorded args"
  ):
    import marcel.effects.TestOnlyEffectCapabilities.given
    val journal = freshJournal()
    val rewired = summon[EffectRewire[CapRegistry]].rewire(CapRegistry(), journal.startEvaluation())
    assertEquals(rewired.charger.charge_!(42L), "ch_42")
    val entry = journal.entries match
      case List(e) => e
      case other => fail(s"expected exactly one entry, got $other")
    assertEquals(entry.call.method, "charge_!")
    // The capability is a permission, not an argument — it must not appear in the trace.
    assertEquals(entry.argsJson, Json.obj("cents" -> Json.fromLong(42L)))

  trait Projection:
    def upsert_!(value: String, sourceVersion: Long)(using
        ConvergentWriteEffect
    ): Boolean

  object ProjectionLive extends Projection:
    def upsert_!(value: String, sourceVersion: Long)(using
        ConvergentWriteEffect
    ): Boolean = value.nonEmpty && sourceVersion > 0

  case class ProjectionRegistry(projection: Projection = ProjectionLive)

  test("a keyed convergent capability stays out of the recorded args"):
    val journal = freshJournal()
    val rewired = summon[EffectRewire[ProjectionRegistry]]
      .rewire(ProjectionRegistry(), journal.startEvaluation())
    val write = ConvergentWriteEffect(Some("job-1"))
    assert(rewired.projection.upsert_!("v", sourceVersion = 3L)(using write))
    assertEquals(
      journal.entries.map(_.argsJson),
      List(Json.obj("value" -> Json.fromString("v"), "sourceVersion" -> Json.fromLong(3L)))
    )

  test("portless fields pass through unchanged"):
    val reg = Registry()
    val rewired = rewiredIn(freshJournal(), reg)
    assertEquals(rewired.label, "plain")
    assert(rewired.opaques ne reg.opaques, "port field should be wrapped")

  test("substituted fakes are still wrapped (wrapper delegates to the field value)"):
    val journal = freshJournal()
    val fake = new GreeterLive:
      override def greet_!(name: String, times: Int): String = "faked"
    val rewired = rewiredIn(journal, Registry(greeter = fake))
    assertEquals(rewired.greeter.greet_!("x", 1), "faked")
    assertEquals(journal.entries.map(_.call.method), List("greet_!"))

  test("an Array[Byte] arg is traced through its circe encoder"):
    val journal = freshJournal()
    val _ = rewiredIn(journal).blobs.put_!("k", Array[Byte](1, 2, 3))
    assertEquals(
      journal.entries.map(_.argsJson),
      List(
        Json.obj("key" -> Json.fromString("k"), "bytes" -> Json.arr((1 to 3).map(Json.fromInt)*))
      )
    )

  test("a product arg is traced as its toString, so a nested secret stays redacted"):
    val journal = freshJournal()
    val _ = rewiredIn(journal).accounts.login_!(Credentials("ana", SubmittedPassword("hunter22")))
    assertEquals(
      journal.entries.map(_.argsJson),
      List(
        Json.obj("credentials" -> Json.fromString("Credentials(ana,SubmittedPassword(<redacted>))"))
      )
    )

  test("a Random draw is traced with its result redacted"):
    import marcel.effects.TestOnlyEffectCapabilities.given
    val journal = freshJournal()
    val rewired =
      summon[EffectRewire[DrawRegistry]].rewire(DrawRegistry(), journal.startEvaluation())
    assertEquals(rewired.random.nextLong_!(), SeededRandom(1L).nextLong_!())
    assertEquals(
      journal.entries.map(entry => (entry.call.port, entry.call.method, entry.outcome)),
      List(("random", "nextLong_!", Right(Json.fromString("<redacted:random>"))))
    )

  test("Unit registry: noop identity"):
    val rewired = summon[EffectRewire[Unit]].rewire((), freshJournal().startEvaluation())
    assertEquals(rewired, ())

  test("Unit operation guard: noop identity"):
    val guarded = summon[EffectOperationGuard[Unit]].guard(())
    assertEquals(guarded, ())

  test("operation guard accepts a port failure type written as an alias"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.effects.*

      type Failure = PortFailure[Nothing]

      trait Sender:
        def send_!(payload: String)(using NonIdempotentWriteEffect): Either[Failure, String]

      case class AliasRegistry(sender: Sender)

      summon[EffectOperationGuard[AliasRegistry]]
    """)
    assertEquals(errors.map(_.message), Nil)

  test("case class without ports: noop identity (same instance)"):
    val reg = Portless()
    val rewired = summon[EffectRewire[Portless]].rewire(reg, freshJournal().startEvaluation())
    assert(rewired eq reg)

  test("result type without an Encoder falls back to toString JSON"):
    val journal = freshJournal()
    val rewired = rewiredIn(journal)
    assertEquals(rewired.opaques.mk_!("t").tag, "t")
    assertEquals(journal.entries.head.outcome, Right(Json.fromString("Opaque(t)")))

  test("compile error: operation guard rejects a non-case registry instead of silently nooping"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.effects.*

      trait Port:
        def mutate_!(payload: String)(using NonIdempotentWriteEffect): String

      trait RawRegistry:
        def port: Port

      summon[EffectOperationGuard[RawRegistry]]
    """)
    assert(errors.nonEmpty, "expected the operation guard to reject a non-case registry")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("EffectOperationGuard derivation error"), s"missing tag, got: $msg")
    assert(msg.contains("case class Ports"), s"missing concrete fix, got: $msg")
    assert(msg.contains("silently disable"), s"missing fail-closed rationale, got: $msg")

  test("compile error: command rewire rejects a non-case registry instead of silently nooping"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.effects.*

      trait Port:
        def read_!(key: String)(using ReadEffect): String

      trait RawRegistry:
        def port: Port

      summon[EffectRewire[RawRegistry]]
    """)
    assert(errors.nonEmpty, "expected command rewire to reject a non-case registry")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("EffectRewire derivation error"), s"missing tag, got: $msg")
    assert(msg.contains("case class CommandPorts"), s"missing concrete fix, got: $msg")
    assert(msg.contains("trace its calls"), s"missing rebuild rationale, got: $msg")

  test("compile error: all registry derivations reject applied generic case classes"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.effects.*

      trait Port:
        def mutate_!(payload: String)(using NonIdempotentWriteEffect): String

      case class GenericRegistry[P](port: P)

      summon[EffectOperationGuard[GenericRegistry[Port]]]
    """)
    assert(errors.nonEmpty, "expected operation guard to reject a generic applied registry")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("non-generic case class"), s"missing exact supported shape, got: $msg")

  test("compile error: field declared as a concrete class with ctor params"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.effects.*

      class HttpPort(baseUrl: String):
        def get_!(path: String): String = baseUrl + path

      case class Reg(http: HttpPort = new HttpPort("https://x"))

      val r = summon[EffectRewire[Reg]]
    """)
    assert(errors.nonEmpty, "expected the macro to reject a ctor-param class field")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("EffectRewire derivation error"), s"missing tag, got: $msg")
    assert(msg.contains("http"), s"should name the field, got: $msg")
    assert(msg.contains("type the field as the port trait"), s"missing fix hint, got: $msg")

  test("fromFunction builds an EffectRewire that forwards both arguments and returns f's value"):
    val evaluation = freshJournal().startEvaluation()
    val replacement = Registry(label = "rewired")
    val seenRegistries = scala.collection.mutable.ListBuffer.empty[Registry]
    val seenEvaluations = scala.collection.mutable.ListBuffer.empty[JournalEvaluation]
    val rewire = EffectRewire.fromFunction[Registry] { (ports, suppliedEvaluation) =>
      seenRegistries += ports
      seenEvaluations += suppliedEvaluation
      replacement
    }
    val original = Registry(label = "original")
    assert(rewire.rewire(original, evaluation) eq replacement)
    assertEquals(seenRegistries.toList.map(_.label), List("original"))
    assertEquals(seenEvaluations.toList.map(_ eq evaluation), List(true))

  test("fromFunction re-runs its function on every rewire — no memoization across evaluations"):
    val calls = scala.collection.mutable.ListBuffer.empty[JournalEvaluation]
    val rewire = EffectRewire.fromFunction[Registry] { (ports, evaluation) =>
      calls += evaluation
      ports
    }
    val journal = freshJournal()
    val first = journal.startEvaluation()
    val second = journal.startEvaluation()
    val _ = rewire.rewire(Registry(), first)
    val _ = rewire.rewire(Registry(), second)
    assertEquals(calls.toList.map(_ eq first), List(true, false))
    assertEquals(calls.toList.map(_ eq second), List(false, true))

  test("fromFunction journals nothing by itself — recording is the wrapped port's job"):
    val journal = freshJournal()
    val rewire = EffectRewire.fromFunction[Registry]((ports, _) => ports)
    val rewired = rewire.rewire(Registry(), journal.startEvaluation())
    assertEquals(rewired.greeter.greet_!("ana", 1), "hi ana")
    assertEquals(journal.entries, Nil)

  test("compile error: field declared as a singleton object type"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.effects.*

      trait Pinger:
        def ping_!(): String
      object PingerLive extends Pinger:
        def ping_!(): String = "pong"

      case class Reg(pinger: PingerLive.type = PingerLive)

      val r = summon[EffectRewire[Reg]]
    """)
    assert(errors.nonEmpty, "expected the macro to reject a singleton-typed field")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("type the field as the port trait"), s"missing fix hint, got: $msg")
