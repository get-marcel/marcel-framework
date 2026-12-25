package marcel.test

import io.circe.Codec
import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.events.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.effects.{
  ConvergentWriteEffect,
  EffectCtx,
  IdempotentWriteEffect,
  NonIdempotentWriteEffect,
  PortFailure,
  ReadEffect
}
import marcel.effects.Clock
import munit.FunSuite
import marcel.test.ProviderPhase.withConstantCompletion

class EffectCapabilitiesSpec extends FunSuite:

  trait Pay:
    def balance_!(account: String)(using ReadEffect): Long
    def tag_!(account: String)(using IdempotentWriteEffect): Unit
    def charge_!(cents: Long)(using NonIdempotentWriteEffect): Either[PortFailure[Nothing], String]

  object PayLive extends Pay derives Effect:
    def balance_!(account: String)(using ReadEffect): Long = 100L
    def tag_!(account: String)(using IdempotentWriteEffect): Unit = ()
    def charge_!(cents: Long)(using
        NonIdempotentWriteEffect
    ): Either[PortFailure[Nothing], String] =
      Right(s"ch_$cents")

  trait VersionedProjection:
    def upsert_!(value: String, sourceVersion: Long)(using
        marcel.effects.ConvergentWriteEffect
    ): Boolean

  final class FakeVersionedProjection extends VersionedProjection:
    private var current: Option[(Long, String)] = None
    def upsert_!(value: String, sourceVersion: Long)(using
        marcel.effects.ConvergentWriteEffect
    ): Boolean =
      if current.forall(_._1 < sourceVersion) then
        current = Some(sourceVersion -> value)
        true
      else false
    def state: Option[(Long, String)] = current

  object KeyedLive derives Effect:
    def tag_!()(using write: IdempotentWriteEffect): Option[String] = write.idempotencyKey
    def charge_!()(using
        write: NonIdempotentWriteEffect
    ): Either[PortFailure[Nothing], Option[String]] =
      Right(write.idempotencyKey)
    def upsert_!(sourceVersion: Long)(using
        write: ConvergentWriteEffect
    ): (Long, Option[String]) =
      sourceVersion -> write.idempotencyKey

  test("a port body reads the idempotency key its write capability carries"):
    assertEquals(
      KeyedLive.tag_!()(using IdempotentWriteEffect(Some("job-1"))),
      Some("job-1")
    )
    assertEquals(
      KeyedLive.charge_!()(using NonIdempotentWriteEffect(Some("te-1"))),
      Right(Some("te-1"))
    )
    assertEquals(
      KeyedLive.upsert_!(sourceVersion = 1L)(using ConvergentWriteEffect(Some("job-2"))),
      1L -> Some("job-2")
    )

  test("a non-idempotent write grants an idempotent write carrying the same key"):
    given NonIdempotentWriteEffect = NonIdempotentWriteEffect(Some("te-1"))
    assertEquals(KeyedLive.tag_!(), Some("te-1"))
    assertEquals(PayLive.balance_!("acc-1"), 100L)

  test("an at-most-once write grants an idempotent write without a key"):
    given NonIdempotentWriteEffect = NonIdempotentWriteEffect(None)
    assertEquals(KeyedLive.tag_!(), None)

  test("a port body holding only ReadEffect cannot read an idempotency key"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import marcel.effects.ReadEffect

      object LookupLive derives Effect:
        def find_!(id: String)(using read: ReadEffect): Option[String] = read.idempotencyKey
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("value idempotencyKey is not a member of"), s"got: $msg")

  test("no public accessor reads an idempotency key without a write capability"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      val key: Option[String] = marcel.effects.EffectCall.idempotencyKey
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("value idempotencyKey is not a member of"), s"got: $msg")

  test("test-only write grants carry no idempotency key"):
    import marcel.effects.TestOnlyEffectCapabilities.given
    assertEquals(KeyedLive.tag_!(), None)
    assertEquals(KeyedLive.charge_!(), Right(None))
    assertEquals(KeyedLive.upsert_!(sourceVersion = 1L), 1L -> None)

  // Rule 8: exhaustive per-method classification

  test("rule 8: rejects a public `_!` method with no capability parameter"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*

      object NakedLive derives Effect:
        def fetch_!(url: String): String = url
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 8 violation"), s"got: $msg")
    assert(msg.contains("does not declare its effect discipline"), s"got: $msg")

  test("rule 8: rejects a `_!` method declaring both capabilities"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import marcel.effects.{NonIdempotentWriteEffect, ReadEffect}

      object GreedyLive derives Effect:
        def fetch_!(url: String)(using ReadEffect, NonIdempotentWriteEffect): String = url
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 8 violation"), s"got: $msg")
    assert(msg.contains("exactly one is required"), s"got: $msg")

  test("rule 8: a NON-contextual capability parameter does not count as classification"):
    val sameClause = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import marcel.effects.NonIdempotentWriteEffect

      object SneakyLive derives Effect:
        def charge_!(cents: Long, cap: NonIdempotentWriteEffect): String = "ch"
    """)
    val msg1 = sameClause.map(_.message).mkString("\n")
    assert(msg1.contains("Effect rule 8 violation"), s"got: $msg1")
    val plainClause = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import marcel.effects.NonIdempotentWriteEffect

      object SneakyLive2 derives Effect:
        def charge_!(cents: Long)(cap: NonIdempotentWriteEffect): String = "ch"
    """)
    val msg2 = plainClause.map(_.message).mkString("\n")
    assert(msg2.contains("Effect rule 8 violation"), s"got: $msg2")

  test("rule 8: private `_!` decomposition leaves require a capability too"):
    // Private leaves are NOT exempt: a pure `final` helper in the same class could call them
    // directly, laundering IO past the discipline. The capability flows from the public `_!`
    // caller's clause, so the cost is one `using` repeat.
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import marcel.effects.ReadEffect

      object LayeredLive derives Effect:
        private def raw_!(q: String): String = q
        def search_!(q: String)(using ReadEffect): String = raw_!(q)
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("Effect rule 8 violation"), s"got: $msg")
    assert(msg.contains("raw_!"), s"should name the private leaf, got: $msg")

  test("rule 8: private `_!` leaf WITH a capability compiles (flows from the public caller)"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import marcel.effects.ReadEffect

      object LayeredLive derives Effect:
        private def raw_!(q: String)(using ReadEffect): String = q
        def search_!(q: String)(using ReadEffect): String = raw_!(q)
    """)
    assertEquals(errors.map(_.message), Nil)

  test("rule 10: convergent ports require an explicit sourceVersion fence"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import marcel.effects.ConvergentWriteEffect

      object UnfencedProjectionLive derives Effect:
        def upsert_!(payload: String)(using ConvergentWriteEffect): Unit = ()
    """)
    val message = errors.map(_.message).mkString("\n")
    assert(message.contains("Effect rule 10 violation"), message)
    assert(message.contains("sourceVersion: Long"), message)

  test("rule 10: a convergent port with a sourceVersion fence compiles"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import marcel.effects.ConvergentWriteEffect

      object FencedProjectionLive derives Effect:
        def upsert_!(payload: String, sourceVersion: Long)(using ConvergentWriteEffect): Unit = ()
    """)
    assertEquals(errors.map(_.message), Nil)

  test("convergent destination ignores an older completion that arrives last"):
    import marcel.effects.TestOnlyEffectCapabilities.given
    val projection = new FakeVersionedProjection
    assert(projection.upsert_!("new", sourceVersion = 2L))
    assert(!projection.upsert_!("old", sourceVersion = 1L))
    assertEquals(projection.state, Some(2L -> "new"))

  test("rule 6 via typechecker: pure helper inside a port cannot call `_!`"):
    // No capability given is in scope in this file, so the pure `final` helper's call into
    // `fetch_!` must fail to resolve the contextual parameter. This — capability propagation —
    // is what enforces rule 6 (no transitive IO from pure methods) without body inspection.
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import marcel.effects.ReadEffect

      object FooLive derives Effect:
        def fetch_!(url: String)(using ReadEffect): String = "got-" + url
        final def sneaky(url: String): String = fetch_!(url)
    """)
    assert(errors.nonEmpty, "expected 'no given instance' for the pure→`_!` call")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("effect ports cannot be called here"),
      s"expected the ReadEffect steering message, got: $msg"
    )

  // Context gating

  test("pure code cannot call any `_!` port method — even through the Live singleton"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      PayLive.balance_!("acc-1")
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("effect ports cannot be called here"),
      s"expected the ReadEffect steering message, got: $msg"
    )

  test("pure code cannot call a non-idempotent write method either"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      PayLive.charge_!(100L)
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("unsafe to re-fire") &&
        msg.contains("Declare ProviderIdempotent") &&
        msg.contains("otherwise declare AtMostOnce"),
      s"expected the tracked-delivery steering message, got: $msg"
    )

  final case class Noop(x: Int) derives Codec.AsObject

  private object NoopSpec extends CommandSpec[Any, Unit, Noop, Unit]:
    def access: AccessRule[Any, Unit, Noop, Unit] = AccessRule.public[Any, Noop]
    def validate(args: Noop, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: Noop, db: TypedDb[Any]) = Nil

  test("command handler body can call read methods (protected given)"):
    object H extends CommandHandler[Any, Unit, Pay, Noop, Unit](NoopSpec):
      def handle(args: Noop, proof: Unit, ports: Pay)(using
          db: TypedDb[Any]
      ): Either[OperationError, List[EventDraft]] =
        val _ = ports.balance_!("acc-1")
        Right(Nil)
    assertEquals(H.name.value, "NoopSpec")

  test("command handler body cannot call non-idempotent write methods"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import marcel.handlers.*
      import marcel.policy.*
      import marcel.read.*
      import io.circe.Codec

      final case class A(x: Int) derives Codec.AsObject
      object ASpec extends CommandSpec[Any, Unit, A, Unit]:
        def access: AccessRule[Any, Unit, A, Unit] = AccessRule.public[Any, A]
        def validate(args: A, db: TypedDb[Any], clock: Clock) = Nil
        def optimisticHint(args: A, db: TypedDb[Any]) = Nil
      object H extends CommandHandler[Any, Unit, Pay, A, Unit](ASpec):
        def handle(args: A, proof: Unit, ports: Pay)(using
            db: TypedDb[Any]
        ): Either[OperationError, List[EventDraft]] =
          val _ = ports.charge_!(100L)
          Right(Nil)
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("unsafe to re-fire") &&
        msg.contains("Emit the effect's Requested case class") &&
        msg.contains("Declare ProviderIdempotent") &&
        msg.contains("otherwise declare AtMostOnce"),
      s"expected the tracked-delivery steering message, got: $msg"
    )

  private val writeHolders = "only an event handler, job or tracked effect may make a write"

  test("command handler body cannot call idempotent write methods"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import marcel.handlers.*
      import marcel.policy.*
      import marcel.read.*
      import io.circe.Codec

      final case class A(x: Int) derives Codec.AsObject
      object ASpec extends CommandSpec[Any, Unit, A, Unit]:
        def access: AccessRule[Any, Unit, A, Unit] = AccessRule.public[Any, A]
        def validate(args: A, db: TypedDb[Any], clock: Clock) = Nil
        def optimisticHint(args: A, db: TypedDb[Any]) = Nil
      object H extends CommandHandler[Any, Unit, Pay, A, Unit](ASpec):
        def handle(args: A, proof: Unit, ports: Pay)(using
            db: TypedDb[Any]
        ): Either[OperationError, List[EventDraft]] =
          ports.tag_!("acc-1")
          Right(Nil)
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains(writeHolders), s"expected the write steering, got: $msg")

  final case class Lookup(account: String) derives Codec.AsObject

  private object LookupSpec extends QuerySpec[Any, Unit, Lookup, Unit, Long]:
    def access: AccessRule[Any, Unit, Lookup, Unit] = AccessRule.public[Any, Lookup]

  test("server query body can call read methods"):
    object Q extends ServerQueryHandler[Any, Unit, Pay, Lookup, Unit, Long](LookupSpec):
      def run(args: Lookup, proof: Unit, ports: Pay)(using db: TypedDb[Any]) =
        Right(ports.balance_!(args.account))
    assertEquals(Q.name, LookupSpec.name)

  test("server query body cannot call idempotent write methods"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      object Q extends ServerQueryHandler[Any, Unit, Pay, Lookup, Unit, Long](LookupSpec):
        def run(args: Lookup, proof: Unit, ports: Pay)(using db: TypedDb[Any]) =
          ports.tag_!(args.account)
          Right(0L)
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains(writeHolders), s"expected the write steering, got: $msg")

  test("webhook handler body cannot call idempotent write methods"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.webhooks.*

      object W extends WebhookHandler[Any, Pay]("tags"):
        def verify: WebhookVerifier = WebhookVerifier.none
        def handle(req: WebhookRequest, ports: Pay)(using
            db: TypedDb[Any]
        ): Either[OperationError, List[EventDraft]] =
          ports.tag_!("acc-1")
          Right(Nil)
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains(writeHolders), s"expected the write steering, got: $msg")

  test("data migration cannot call idempotent write methods"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import java.time.LocalDate
      import marcel.effects.Random
      import marcel.evolution.Migration

      object M extends Migration[Any]:
        val date = LocalDate.of(2026, 11, 13)
        val slug = "tag_accounts"
        override def run(using
            db: TypedDb[Any],
            clock: Clock,
            random: Random,
            cap: ReadEffect
        ): List[EventDraft] =
          PayLive.tag_!("acc-1")
          Nil
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains(writeHolders), s"expected the write steering, got: $msg")

  case class PingRequested(tag: String) extends EffectRequested[TestRefusal] derives MarcelCodec
  given EffectRequestedMeta[PingRequested] =
    EffectRequested.captured[PingRequested](EffectDeliveryMode.ProviderIdempotent)

  test("raw job handler body can call read and idempotent write methods"):
    class H extends marcel.jobs.SingleStepJobHandler[Any, Pay, io.circe.Json]("safe-job"):
      def handle(job: io.circe.Json, ctx: marcel.jobs.JobCtx, ports: Pay)(using
          db: TypedDb[Any],
          cap: IdempotentWriteEffect
      ): Either[marcel.jobs.JobError, List[EventDraft]] =
        val _ = ports.balance_!("acc-1")
        ports.tag_!("acc-1")
        Right(Nil)
    assertEquals((new H).jobType, "safe-job")

  case class Tagged(account: String) extends AppEvent derives MarcelCodec
  given AppEventMeta[Tagged] = AppEvent.derived[Tagged]

  test("event handler body can call read and idempotent write methods"):
    class H extends marcel.events.EventHandler[Any, Pay, Tagged]("tag-account"):
      def handle(event: Tagged, ctx: marcel.events.EventCtx, ports: Pay)(using
          db: TypedDb[Any],
          cap: IdempotentWriteEffect
      ): Either[marcel.jobs.JobError, List[EventDraft]] =
        val _ = ports.balance_!(event.account)
        ports.tag_!(event.account)
        Right(Nil)
    assertEquals((new H).handlerKey, "tag-account")

  test("raw job handler body cannot call non-idempotent write methods across its crash window"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.core.*
      import marcel.read.*
      import marcel.jobs.{JobCtx, JobError, SingleStepJobHandler}

      object H extends SingleStepJobHandler[Any, Pay, io.circe.Json]("unsafe-job"):
        def handle(job: io.circe.Json, ctx: JobCtx, ports: Pay)(using
            db: TypedDb[Any], cap: IdempotentWriteEffect
        ): Either[JobError, List[EventDraft]] =
          val _ = ports.charge_!(100L)
          Right(Nil)
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("unsafe to re-fire") &&
        msg.contains("event handler or job") &&
        msg.contains("fire it from an EffectHandler"),
      s"expected the tracked-effect routing error, got: $msg"
    )

  test("event handler body cannot call non-idempotent write methods across its crash window"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.events.*
      import marcel.read.*
      import marcel.events.{EventCtx, EventHandler}
      import marcel.jobs.{JobError}

      case class UnsafeEvent(tag: String) extends AppEvent derives MarcelCodec
      given AppEventMeta[UnsafeEvent] = AppEvent.derived[UnsafeEvent]

      class H extends EventHandler[Any, Pay, UnsafeEvent]("unsafe-event"):
        def handle(event: UnsafeEvent, ctx: EventCtx, ports: Pay)(using
            db: TypedDb[Any], cap: IdempotentWriteEffect
        ): Either[JobError, List[EventDraft]] =
          val _ = ports.charge_!(100L)
          Right(Nil)
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("unsafe to re-fire") && msg.contains("event"),
      s"expected the tracked-effect routing error, got: $msg"
    )

  test("effect handler body can call all three disciplines with its NonIdempotentWriteEffect"):
    class H extends marcel.effects.EffectHandler[Any, Pay, PingRequested, TestRefusal]:
      def callProvider(req: PingRequested, ctx: EffectCtx, ports: Pay)(using
          cap: NonIdempotentWriteEffect
      ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
        withConstantCompletion:
          val _ = ports.balance_!("acc-1")
          ports.tag_!("acc-1")
          val _ = ports.charge_!(100L)
          Right(Nil)
      def onTerminalFailure(
          req: PingRequested,
          ctx: EffectCtx,
          failure: marcel.effects.TerminalFailure[TestRefusal]
      )(using
          db: TypedDb[Any]
      ): List[EventDraft] = Nil
      def onNeedsManualReconciliation(
          req: PingRequested,
          ctx: EffectCtx,
          required: marcel.effects.ReconciliationRequired
      )(using db: TypedDb[Any]): List[EventDraft] = Nil
    assert((new H).meta.effectType.nonEmpty)

  test(
    "adversarial: an effect-handler capability is not a Scala/JVM sandbox for global Live calls"
  ):
    // Compiles on purpose: the capability cannot prove which receiver is used.
    val errors = scala.compiletime.testing.typeCheckErrors("""
      class H extends marcel.effects.EffectHandler[Any, Pay, PingRequested, TestRefusal]:
        def callProvider(req: PingRequested, ctx: EffectCtx, ports: Pay)(using
            cap: NonIdempotentWriteEffect
        ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] =
          val _ = PayLive.charge_!(1L)
          val _ = ports.charge_!(2L)
          Right(_ => Nil)
        def onTerminalFailure(req: PingRequested, ctx: EffectCtx, failure: marcel.effects.TerminalFailure[TestRefusal])(using
            db: TypedDb[Any]
        ): List[EventDraft] = Nil
        def onNeedsManualReconciliation(
            req: PingRequested,
            ctx: EffectCtx,
            required: marcel.effects.ReconciliationRequired
        )(using db: TypedDb[Any]): List[EventDraft] = Nil
    """)
    assertEquals(errors.map(_.message), Nil)

  test("a convergent write grants a read"):
    def fromLatest(using marcel.effects.ConvergentWriteEffect): Long = PayLive.balance_!("acc-1")
    import marcel.effects.TestOnlyEffectCapabilities.convergentWrite
    assertEquals(fromLatest, 100L)

  test("a convergent write grants no idempotent write"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      def fromLatest(using marcel.effects.ConvergentWriteEffect): Unit = PayLive.tag_!("acc-1")
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("this call writes"), s"expected the write steering, got: $msg")

  test("event handler body cannot call convergent write methods"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.events.*
      import marcel.read.*
      import marcel.events.{EventCtx, EventHandler}
      import marcel.jobs.JobError

      case class MirrorEvent(tag: String) extends AppEvent derives MarcelCodec
      given AppEventMeta[MirrorEvent] = AppEvent.derived[MirrorEvent]

      class H extends EventHandler[Any, VersionedProjection, MirrorEvent]("mirror-event"):
        def handle(event: MirrorEvent, ctx: EventCtx, ports: VersionedProjection)(using
            db: TypedDb[Any], cap: IdempotentWriteEffect
        ): Either[JobError, List[EventDraft]] =
          val _ = ports.upsert_!(event.tag, sourceVersion = 1L)
          Right(Nil)
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("only run from a LatestJobHandler"),
      s"expected the latest-job steering, got: $msg"
    )

  test("a non-idempotent write grants no convergent write"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      def fromEffect(ports: VersionedProjection)(using NonIdempotentWriteEffect) =
        ports.upsert_!("v", sourceVersion = 1L)
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("only run from a LatestJobHandler"),
      s"expected the latest-job steering, got: $msg"
    )

  test("an idempotent write grants no non-idempotent write"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      def fromJob(using IdempotentWriteEffect) = PayLive.charge_!(1L)
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("unsafe to re-fire"), s"expected the tracked-effect steering, got: $msg")

  test("test-only grants allow direct port calls in specs"):
    import marcel.effects.TestOnlyEffectCapabilities.given
    assertEquals(PayLive.balance_!("acc-1"), 100L)
    PayLive.tag_!("acc-1")
    assertEquals(PayLive.charge_!(42L), Right("ch_42"))
