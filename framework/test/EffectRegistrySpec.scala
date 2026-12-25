package marcel.test

import marcel.effects.*
import marcel.effects.{NonIdempotentWriteEffect, ReadEffect, PortFailure}
import munit.FunSuite

/** Covers `EffectRegistry` — the structural gate that validates every port registered in an app's
  * effects case class, with zero per-port ceremony. Positive fixtures summon the evidence the way
  * `MarcelApp` does (the inline `derived` given); negative cases embed sloppy ports — written
  * WITHOUT `derives Effect`, the exact escape hatch the registry closes — and assert the registry
  * rejects them at the summon site.
  */
class EffectRegistrySpec extends FunSuite:

  trait Geo:
    def lookup_!(ip: String)(using ReadEffect): Either[PortFailure[Nothing], String]

  trait Mailer:
    // Deferred non-`_!` members are the port's configuration surface — allowed on traits.
    def defaultSender: String
    def send_!(to: String, body: String)(using
        NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], Unit]

  case class ValidEffects(geo: Geo, mailer: Mailer)

  test("positive: a registry of well-formed ports summons"):
    val ev = summon[EffectRegistry[ValidEffects]]
    assert(ev != null)

  test("positive: Unit (the no-effects registry) summons"):
    val ev = summon[EffectRegistry[Unit]]
    assert(ev != null)

  test("rejects a non-case registry instead of silently dropping structural guarantees"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.effects.*
      import marcel.effects.NonIdempotentWriteEffect

      trait RawEffects:
        def charge_!(cents: Long)(using NonIdempotentWriteEffect): String

      summon[EffectRegistry[RawEffects]]
    """)
    assert(errors.nonEmpty, "expected rejection for a non-case effects registry")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("EffectRegistry derivation error"), s"missing rule tag, got: $msg")
    assert(msg.contains("case class"), s"missing registry-shape fix, got: $msg")
    assert(msg.contains("silently remove"), s"missing boundary rationale, got: $msg")

  case class BuiltinsRegistry(
      clock: marcel.effects.Clock,
      random: marcel.effects.Random,
      emailSender: marcel.effects.EmailSender,
      fileStorage: marcel.effects.FileStorage
  )

  test("positive: every framework builtin port satisfies the registry rules"):
    // This is the framework eating its own dogfood: if a builtin trait ever regresses (a `_!`
    // without capability, an async return), every app registering it stops compiling — this
    // test catches the regression first.
    val ev = summon[EffectRegistry[BuiltinsRegistry]]
    assert(ev != null)

  test("rejects a port whose IO method lacks the `_!` suffix and capability"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.effects.*

      trait Webhook:
        def send(url: String, body: String): Either[String, Unit]

      case class Ports(webhook: Webhook)
      summon[EffectRegistry[Ports]]
    """)
    assert(errors.nonEmpty, "expected rejection for a suffix-less port")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 4 violation in Ports.webhook"), s"missing rule tag, got: $msg")
    // The registry-field variant tells the pure-vs-unwrapped-client fork — the same corrective
    // story PortSubstitutionMacro.abortNotAPort tells at simulator derivation sites.
    assert(msg.contains("holds side-effecting PORTS only"), s"missing the port doctrine: $msg")
    assert(msg.contains("Wrap it in a port trait"), s"missing the unwrapped-client fix: $msg")
    assert(msg.contains("external-effect"), s"missing the skill pointer: $msg")

  test("rejects a port with an async return type"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.effects.*
      import marcel.effects.ReadEffect
      import scala.concurrent.Future

      trait Search:
        def query_!(q: String)(using ReadEffect): Future[List[String]]

      case class Ports(search: Search)
      summon[EffectRegistry[Ports]]
    """)
    assert(errors.nonEmpty, "expected rejection for Future return")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 3 violation"), s"missing rule tag, got: $msg")
    assert(msg.contains("Ports.search (port Search)"), s"should name registry+field, got: $msg")

  test("rejects a port whose `_!` method declares no capability"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.effects.*

      trait Pay:
        def charge_!(cents: Long): Either[String, String]

      case class Ports(pay: Pay)
      summon[EffectRegistry[Ports]]
    """)
    assert(errors.nonEmpty, "expected rejection for capability-less `_!`")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 8 violation"), s"missing rule tag, got: $msg")
    assert(msg.contains("does not declare its effect discipline"), s"got: $msg")

  test("rejects a port whose pure method declares a capability"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.effects.*
      import marcel.effects.ReadEffect

      trait Pay:
        def charge_!(cents: Long)(using ReadEffect): Either[String, String]
        def helper(cents: Long)(using ReadEffect): String

      case class Ports(pay: Pay)
      summon[EffectRegistry[Ports]]
    """)
    assert(errors.nonEmpty, "expected rejection for capability on a pure-named method")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 8 violation"), s"missing rule tag, got: $msg")
    assert(msg.contains("laundering IO"), s"should explain the why, got: $msg")

  test("rejects an unsafe port that hides the provider's answer behind a non-Either result"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.effects.*
      import marcel.effects.NonIdempotentWriteEffect

      trait Charge:
        def submit_!(cents: Long)(using NonIdempotentWriteEffect): String

      case class Ports(charge: Charge)
      summon[EffectRegistry[Ports]]
    """)
    assert(errors.nonEmpty, "expected unsafe return shape to fail")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 9 violation"), s"missing rule tag, got: $msg")
    assert(msg.contains("Either[PortFailure[Err], A]"), s"missing fix, got: $msg")

  test("rejects a `_!` method whose failures are free text"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.effects.*
      import marcel.effects.ReadEffect

      trait Charge:
        def submit_!(cents: Long)(using ReadEffect): Either[String, String]

      case class Ports(charge: Charge)
      summon[EffectRegistry[Ports]]
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 9 violation in Ports.charge"), s"missing rule tag, got: $msg")
    assert(msg.contains("its left must be `PortFailure[Err]`"), s"missing the shape, got: $msg")
    assert(msg.contains("case Other(code: String)"), s"missing the fix, got: $msg")

  test("rejects a `_!` method that narrows its result to a free-text Left"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.effects.*
      import marcel.effects.ReadEffect

      trait Charge:
        def submit_!(cents: Long)(using ReadEffect): Left[String, Nothing]

      case class Ports(charge: Charge)
      summon[EffectRegistry[Ports]]
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 9 violation in Ports.charge"), s"missing rule tag, got: $msg")
    assert(msg.contains("returns `Left[String, Nothing]`"), s"missing the result, got: $msg")

  test("rejects a known error type that is a library type"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.effects.*
      import marcel.effects.{NonIdempotentWriteEffect, PortFailure}

      trait Charge:
        def submit_!(cents: Long)(using NonIdempotentWriteEffect): Either[PortFailure[String], String]

      case class Ports(charge: Charge)
      summon[EffectRegistry[Ports]]
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 9 violation"), s"missing rule tag, got: $msg")
    assert(msg.contains("`String` is a library type"), s"missing the reason, got: $msg")

  test("rejects a known error type that is not closed"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.effects.*
      import marcel.effects.{ReadEffect, PortFailure}

      final case class ChargeError(code: String) derives MarcelCodec

      trait Charge:
        def submit_!(cents: Long)(using ReadEffect): Either[PortFailure[ChargeError], String]

      case class Ports(charge: Charge)
      summon[EffectRegistry[Ports]]
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("is not closed"), s"missing the reason, got: $msg")

  test("rejects a known error type without a codec"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.effects.*
      import marcel.effects.{ReadEffect, PortFailure}

      enum ChargeError:
        case Declined

      trait Charge:
        def submit_!(cents: Long)(using ReadEffect): Either[PortFailure[ChargeError], String]

      case class Ports(charge: Charge)
      summon[EffectRegistry[Ports]]
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("has no codec"), s"missing the reason, got: $msg")

  test("rejects an unsafe `_!` INHERITED from a base trait"):
    // The registry must validate the full effective surface: a leaf trait with one valid local
    // `_!` (rule 4 passes) must not smuggle a capability-less inherited method past the gate —
    // handlers reach inherited methods through `ports.<port>` all the same.
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.effects.*
      import marcel.effects.{ReadEffect, PortFailure}

      trait LegacyCharge:
        def charge_!(cents: Long): Either[String, String]

      trait Pay extends LegacyCharge:
        def refund_!(id: String)(using ReadEffect): Either[PortFailure[Nothing], Unit]

      case class Ports(pay: Pay)
      summon[EffectRegistry[Ports]]
    """)
    assert(errors.nonEmpty, "expected rejection for the inherited capability-less `charge_!`")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 8 violation"), s"missing rule tag, got: $msg")
    assert(msg.contains("charge_!"), s"should name the inherited offender, got: $msg")

  test("rejects a generic applied registry rather than validating it but leaving it unwrapped"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.effects.*
      import marcel.effects.ReadEffect

      trait Search:
        def find_!(query: String)(using ReadEffect): List[String]

      case class GFx[T](port: T)
      summon[EffectRegistry[GFx[Search]]]
    """)
    assert(errors.nonEmpty, "expected rejection for an applied generic registry")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("EffectRegistry derivation error"), s"missing rule tag, got: $msg")
    assert(msg.contains("non-generic case class"), s"missing wrapper-shape rationale, got: $msg")

  test("rejects a non-port field (a config value does not belong in the registry)"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.effects.*

      case class Ports(maxRetries: Int)
      summon[EffectRegistry[Ports]]
    """)
    assert(errors.nonEmpty, "expected rejection for a non-port field")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 4 violation"), s"missing rule tag, got: $msg")
    assert(msg.contains("Ports.maxRetries"), s"should name the field, got: $msg")
