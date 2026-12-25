package marcel.test

import marcel.core.*
import marcel.effects.{NonIdempotentWriteEffect, ReadEffect, PortFailure}
import marcel.effects.TestOnlyEffectCapabilities.given
import munit.FunSuite

class EffectMacroSpec extends FunSuite:

  type FileResult[A] = Either[PortFailure[TestRefusal], A]

  trait Files:
    def readUtf8_!(path: String)(using ReadEffect): FileResult[String]
    def writeUtf8_!(path: String, content: String)(using ReadEffect): FileResult[Unit]

  object FilesLive extends Files derives Effect:
    final def normalizePath(p: String): String = p.trim.stripPrefix("./")
    final def emptyContent(reason: String): FileResult[String] =
      Left(PortFailure.Known(TestRefusal.Refused(s"empty:$reason")))

    def readUtf8_!(path: String)(using ReadEffect): FileResult[String] =
      val normalized = normalizePath(path)
      if normalized.isEmpty then emptyContent("blank-path")
      else Right(s"contents-of-$normalized")

    def writeUtf8_!(path: String, content: String)(using ReadEffect): FileResult[Unit] =
      val normalized = normalizePath(path)
      if normalized.isEmpty then emptyContent("blank-path").map(_ => ()) else Right(())

  // private `_!` decomposition leaves are allowed (rule 4 only requires ONE public `_!`), but
  // rule 8 demands the capability on them too — it flows from the public caller's clause.
  trait Payments:
    def createIntent_!(amountCents: Long)(using NonIdempotentWriteEffect): FileResult[String]

  object PaymentsLive extends Payments derives Effect:
    final def buildPayload(amountCents: Long): String = s"""{"amount":$amountCents}"""
    final def parseIntentId(raw: String): FileResult[String] =
      if raw.startsWith("pi_") then Right(raw) else Left(PortFailure.OutcomeUnknown("PARSE_ERROR"))

    private def authenticate_!()(using ReadEffect): FileResult[String] =
      Right("token-abc")
    private def postIntent_!(token: String, body: String)(using
        NonIdempotentWriteEffect
    ): FileResult[String] =
      Right(s"pi_${token.length}_${body.length}")

    def createIntent_!(amountCents: Long)(using NonIdempotentWriteEffect): FileResult[String] =
      for
        token <- authenticate_!()
        raw <- postIntent_!(token, buildPayload(amountCents))
        id <- parseIntentId(raw)
      yield id

  test("positive: simple effect with public `_!` and `final` pure helpers compiles"):
    // FilesLive deriving Effect at the top of the spec is the assertion. This test exists
    // so a regression that breaks the macro shows up named here, not as a mysterious
    // file-level compile failure.
    val live: Files = FilesLive
    assertEquals(live.readUtf8_!("./foo"), Right("contents-of-foo"))

  test("positive: effect with private `_!` decomposition leaves compiles"):
    val live: Payments = PaymentsLive
    // Smoke check: composition of authenticate_! → buildPayload → postIntent_! → parseIntentId
    // returns a Right whose value starts with `pi_`, confirming all the layers wire together.
    val result = live.createIntent_!(150)
    assert(result.exists(_.startsWith("pi_")), s"expected pi_*, got $result")

  test("rule 1: rejects `final def foo_!` (a final IO method)"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*

      trait Foo:
        def complete_!(): Either[String, String]

      object FooLive extends Foo derives Effect:
        final def complete_!(): Either[String, String] = Right("ok")
    """)
    assert(errors.nonEmpty, "expected the macro to reject `final def complete_!`")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 1 violation"), s"missing rule tag, got: $msg")
    assert(msg.contains("complete_!"), s"should name the offending method, got: $msg")
    assert(msg.contains("override def complete_!"), s"should show fake-override hint, got: $msg")

  test("rule 2: rejects a non-final pure helper"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*

      trait Foo:
        def complete_!(): Either[String, String]

      object FooLive extends Foo derives Effect:
        def parseHistory(s: String): Int = s.length
        def complete_!(): Either[String, String] = Right("ok")
    """)
    assert(errors.nonEmpty, "expected rejection for non-final `parseHistory`")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 2 violation"), s"missing rule tag, got: $msg")
    assert(msg.contains("parseHistory"), s"should name the offender, got: $msg")
    assert(msg.contains("Add `final`"), s"should suggest adding final, got: $msg")
    assert(msg.contains("Rename to `parseHistory_!`"), s"should suggest the rename, got: $msg")

  test("rule 3: rejects a method returning `Future`"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import scala.concurrent.Future

      trait Foo:
        def fetch_!(url: String): Future[String]

      object FooLive extends Foo derives Effect:
        def fetch_!(url: String): Future[String] = Future.successful("x")
    """)
    assert(errors.nonEmpty, "expected rejection for `Future` return")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 3 violation"), s"missing rule tag, got: $msg")
    assert(msg.contains("Future"), s"should mention Future in the type, got: $msg")
    assert(msg.contains("Await.result"), s"should suggest Await.result fix, got: $msg")

  test("rule 3: rejects an async wrapper nested inside another type"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import scala.concurrent.Future

      trait Foo:
        def fetch_!(url: String): Either[String, Future[String]]

      object FooLive extends Foo derives Effect:
        def fetch_!(url: String): Either[String, Future[String]] = Right(Future.successful("x"))
    """)
    assert(errors.nonEmpty, "expected rejection when async is nested inside Either")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 3 violation"), s"missing rule tag, got: $msg")

  test("rule 4: rejects an effect with no `_!` method"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*

      object EmptyLive derives Effect:
        final def helper(x: Int): Int = x + 1
    """)
    assert(errors.nonEmpty, "expected rejection when no `_!` method exists")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 4 violation"), s"missing rule tag, got: $msg")
    assert(msg.contains("No `_!`"), s"should mention missing IO method, got: $msg")
    assert(msg.contains("Remove `derives Effect`"), s"should offer the (a) escape hatch, got: $msg")

  test("rule 4: rejects an effect whose only `_!` methods are private"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*

      object FooLive derives Effect:
        private def authenticate_!(): String = "tok"
        private def fetch_!(): String = "data"
    """)
    assert(errors.nonEmpty, "expected rejection when all `_!` are private")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 4 violation"), s"missing rule tag, got: $msg")
    assert(msg.contains("All `_!` methods are private"), s"should explain the issue, got: $msg")
    assert(
      msg.contains("authenticate_!") && msg.contains("fetch_!"),
      s"should list the names, got: $msg"
    )

  test("rule 5: rejects a `var` declaration in the effect"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*

      object FooLive derives Effect:
        private var counter: Int = 0
        def tick_!(): Int =
          counter = counter + 1
          counter
    """)
    assert(errors.nonEmpty, "expected rejection for `var counter`")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 5 violation"), s"missing rule tag, got: $msg")
    assert(msg.contains("counter"), s"should name the offending var, got: $msg")
    assert(msg.contains("event log"), s"should explain why (replay), got: $msg")

  test("rule 3: rejects a method returning `CompletableFuture`"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import java.util.concurrent.CompletableFuture

      object FooLive derives Effect:
        def fetch_!(url: String): CompletableFuture[String] =
          CompletableFuture.completedFuture("x")
    """)
    assert(errors.nonEmpty, "expected rejection for `CompletableFuture` return")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 3 violation"), s"missing rule tag, got: $msg")

  test("rule 3: rejects a method returning `fs2.Stream`"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*

      object FooLive derives Effect:
        def tail_!(path: String): fs2.Stream[cats.effect.IO, String] =
          fs2.Stream.empty
    """)
    assert(errors.nonEmpty, "expected rejection for `fs2.Stream` return")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 3 violation"), s"missing rule tag, got: $msg")

  // Every `_!` requires a capability given (public AND private), and pure methods cannot declare
  // one — so a pure→`_!` call dies with "no given instance". The direct test lives in
  // `EffectCapabilitiesSpec` ("pure helper inside a port cannot call `_!`"): this file imports
  // the `forTesting` capability givens at the top, which would satisfy the call and defeat the
  // negative test here.

  test("rule 7: rejects `__!` (double underscore before `!`)"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*

      object FooLive derives Effect:
        def fetch__!(url: String): String = s"got-$url"
    """)
    assert(errors.nonEmpty, "expected rejection for `fetch__!`")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 7 violation"), s"missing rule tag, got: $msg")
    assert(msg.contains("fetch__!"), s"should name the offender, got: $msg")

  test("rule 8: rejects a PRIVATE `_!` method without a capability"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import marcel.effects.ReadEffect

      object FooLive derives Effect:
        private def leaf_!(): String = "x"
        def fetch_!(url: String)(using ReadEffect): String = leaf_!()
    """)
    assert(errors.nonEmpty, "expected rejection for capability-less private `leaf_!`")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 8 violation"), s"missing rule tag, got: $msg")
    assert(msg.contains("leaf_!"), s"should name the offender, got: $msg")
    assert(msg.contains("public or private"), s"should state the no-exemption rule, got: $msg")

  test("rule 9: rejects a `_!` method whose failures are free text"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import marcel.effects.ReadEffect

      object FooLive derives Effect:
        def fetch_!(url: String)(using ReadEffect): Either[String, String] = Right(url)
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 9 violation in FooLive.fetch_!"), s"missing rule tag: $msg")
    assert(msg.contains("its left must be `PortFailure[Err]`"), s"missing the shape, got: $msg")

  test("rule 9: rejects a `_!` method that narrows its result to a free-text Left"):
    val declared = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import marcel.effects.ReadEffect

      object FooLive derives Effect:
        def fetch_!(url: String)(using ReadEffect): Left[String, Nothing] = Left(url)
    """)
    val inferred = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import marcel.effects.ReadEffect

      object FooLive derives Effect:
        def fetch_!(url: String)(using ReadEffect) = Left("refused")
    """)
    List(declared, inferred).map(_.map(_.message).mkString("\n")).foreach { msg =>
      assert(msg.contains("Effect rule 9 violation in FooLive.fetch_!"), s"missing rule tag: $msg")
      assert(msg.contains("returns `Left[String, Nothing]`"), s"missing the result, got: $msg")
      assert(
        msg.contains("declare its result as `Either[PortFailure[Err], A]`"),
        s"missing the shape, got: $msg"
      )
    }

  test("rule 9: rejects a known error type that is a string"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import marcel.effects.{ReadEffect, PortFailure}

      object FooLive derives Effect:
        def fetch_!(url: String)(using ReadEffect): Either[PortFailure[String], String] =
          Right(url)
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 9 violation"), s"missing rule tag, got: $msg")
    assert(msg.contains("`String` is a library type"), s"missing the reason, got: $msg")

  test("rule 9: a NonIdempotentWriteEffect method must return an Either"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import marcel.effects.NonIdempotentWriteEffect

      object FooLive derives Effect:
        def charge_!(cents: Long)(using NonIdempotentWriteEffect): String = "charged"
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 9 violation"), s"missing rule tag, got: $msg")
    assert(msg.contains("requires NonIdempotentWriteEffect"), s"missing the reason, got: $msg")

  test("rule 8: rejects a pure (non-`_!`) method declaring a capability"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import marcel.effects.ReadEffect

      object FooLive derives Effect:
        def fetch_!(url: String)(using ReadEffect): String = s"got-" + url
        final def launder(url: String)(using ReadEffect): String = fetch_!(url)
    """)
    assert(errors.nonEmpty, "expected rejection for capability on pure-named `launder`")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 8 violation"), s"missing rule tag, got: $msg")
    assert(msg.contains("launder"), s"should name the offender, got: $msg")
    assert(msg.contains("laundering IO"), s"should explain the why, got: $msg")
