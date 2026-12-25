package marcel.events

import java.time.Instant

import io.circe.Json
import marcel.async.*
import marcel.core.*
import marcel.read.*
import marcel.effects.RetryPolicy
import marcel.jobs.JobError

final case class EventCtx(
    eventId: EventId,
    attemptNumber: Int,
    startedAt: Instant,
    /** Retry-stable key for this (event, handler) pair — same value on every attempt, including
      * boot recovery and an admin retry. Pass it to destinations that honor idempotency keys
      * (Stripe `Idempotency-Key`, webhook nonces). Per-handler, not per-event: two handlers
      * reacting to the same event get distinct keys, so their outbound calls never collide.
      */
    idempotencyKey: String,
    principal: JobPrincipal
)

abstract class EventHandler[-S, -Ports, E <: AppEvent](val handlerKey: String)(using
    val meta: AppEventMeta[E]
):

  require(handlerKey.trim.nonEmpty, "EventHandler handlerKey must be non-empty")

  /** Maximum write/delegation budget for system-originated events. Actor-originated events are
    * always re-authorized through the current app WriteRules.
    */
  def systemWriteScope: AsyncWriteScope = AsyncWriteScope.none

  def retryPolicy: RetryPolicy = RetryPolicy.default

  def handle(event: E, ctx: EventCtx, ports: Ports)(using
      db: TypedDb[S],
      cap: marcel.effects.IdempotentWriteEffect
  ): Either[JobError, List[EventDraft]]

  final def handleFromJson(
      payload: Json,
      ctx: EventCtx,
      ports: Ports,
      db: TypedDb[Any]
  )(using marcel.effects.IdempotentWriteEffect): Either[JobError, List[EventDraft]] =
    meta.decoder.decodeJson(payload) match
      case Left(err) =>
        Left(JobError.Permanent(s"payload decode failed for ${meta.eventType}: ${err.getMessage}"))
      case Right(event) =>
        given TypedDb[S] = db.as[S]
        handle(event, ctx, ports)
