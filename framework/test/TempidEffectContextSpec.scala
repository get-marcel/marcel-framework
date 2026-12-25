package marcel.test

import java.time.Instant

import cats.effect.IO
import io.circe.Encoder
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.server.*
import marcel.effects.*
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import marcel.test.ProviderPhase.withConstantCompletion

/** Regression for the bug where `EventDraft.EffectRequested.context` was NOT rewritten during
  * tempid substitution. Symptom: a command handler that creates a parent entity AND emits an
  * `EffectRequested` carrying `parent.id` (a `RefTo[Parent]` that's still a tempid at draft time)
  * ended up with the row's `payload.parent` substituted to the real ref but `TrackedEffect.context`
  * still holding the tempid. Result: `db.trackedEffects[E].forEntity(realParentRef)` could not find
  * the row even though the payload pointed at it.
  *
  * The fix: `TempidSubstitution.rewrite` for the `EffectRequested` draft now maps both the payload
  * (via `rewriteJson`) AND each ref in `context` through the `mints` map.
  */
class TempidEffectContextSpec extends CatsEffectSuite:

  case class Account(
      id: RefTo[Account],
      createdAt: Instant,
      updatedAt: Instant,
      label: String
  ) extends Entity[Account] derives MarcelCodec, MarcelEntity

  object Account extends MarcelEntityCompanion[Account]
  case class NewAccount(label: String) derives MarcelCodec

  case class WelcomeRequested(account: RefTo[Account], note: String)
      extends EffectRequested[TestRefusal] derives MarcelCodec
  given EffectRequestedMeta[WelcomeRequested] =
    EffectRequested.captured[WelcomeRequested](EffectDeliveryMode.ProviderIdempotent)

  object WelcomeHandler extends EffectHandler[Any, Unit, WelcomeRequested, TestRefusal]:
    def callProvider(req: WelcomeRequested, ctx: EffectCtx, ports: Unit)(using
        cap: NonIdempotentWriteEffect
    ): Either[PortFailure[TestRefusal], TypedDb[Any] => List[EventDraft]] = withConstantCompletion(
      Right(Nil)
    )
    def onTerminalFailure(
        req: WelcomeRequested,
        ctx: EffectCtx,
        failure: TerminalFailure[TestRefusal]
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil
    def onNeedsManualReconciliation(
        req: WelcomeRequested,
        ctx: EffectCtx,
        required: ReconciliationRequired
    )(using
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

  private def freshOpts: IO[RuntimeOptions[Unit, Unit, Unit]] =
    IO(JFiles.createTempFile("tempid-effect-context-", ".db")).map { p =>
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = p,
        entities = List(MarcelEntity.of[Account]),
        ports = (),
        handlers = Nil,
        effectHandlers = List(WelcomeHandler)
      )
    }

  private def soleTrackedEffect(state: RawDb): TrackedEffect =
    state
      .getOrElse(EntityName("trackedEffect"), Map.empty)
      .values
      .toList
      .flatMap(inst => TrackedEffectCodec.decodeFromMap(inst).toOption) match
      case te :: Nil => te
      case other => fail(s"expected exactly one TrackedEffect row, got ${other.size}")

  test("EffectRequested emitted alongside a fresh entity gets context rewritten to the real ref"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          // Build a same-batch combo by hand: createEntity returns Created(account, draft) where
          // `account.id` is a tempid sentinel wrapped as RefTo[Account]. We pass that into the
          // EffectRequested's `account` field. Before the fix, payload's `account` got rewritten
          // by `rewriteJson` but `context` (built earlier by extractContext from the pre-
          // substitution encoded payload) kept the sentinel.
          batch <- IO.delay {
            val Created(account, accDraft) =
              EventDraft.createEntity[Account](NewAccount(label = "Acme"))
            val effectDraft: EventDraft =
              EffectRequested.toDraft(WelcomeRequested(account.id, "hi"))
            List(accDraft, effectDraft)
          }
          _ <- runtime.appendBatch(batch)
          state <- runtime.state
        yield
          // Find the real account ref from state.
          val accountRows = state
            .getOrElse(EntityName("account"), Map.empty)
            .keys
            .toList
          assertEquals(accountRows.size, 1, "expected exactly one account row")
          val realAccountRef = accountRows.head

          val te = soleTrackedEffect(state)
          assertEquals(
            te.context,
            List(realAccountRef),
            "TrackedEffect.context must hold the real account ref, not the tempid"
          )

          // The opaque payload's `account` field should also be the real ref (this part worked
          // before the fix; assert for completeness).
          val payloadAccount = te.payload.hcursor.get[String]("account").toOption
          assertEquals(payloadAccount, Some(realAccountRef.value))

          // Most important: the typed query must find the row when given the real ref.
          val q = state.trackedEffects[WelcomeRequested].forEntity(realAccountRef)
          assertEquals(q.latest.map(_.value.note), Some("hi"))
      }
    yield ()
