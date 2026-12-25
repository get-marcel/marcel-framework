package marcel.jobs

import java.time.Instant

import io.circe.{Decoder, Encoder, Json}
import io.circe.syntax.*
import marcel.async.*
import marcel.core.*
import marcel.read.*
import marcel.events.*

final case class EventHandling(
    eventId: EventId,
    eventType: String,
    handlerKey: String,
    payload: Json
)

object EventHandling:
  val jobType: String = BuiltInJobTypes.EventHandling

  given Encoder[EventHandling] = Encoder.instance { value =>
    Json.obj(
      "eventId" -> value.eventId.asJson,
      "eventType" -> value.eventType.asJson,
      "handlerKey" -> value.handlerKey.asJson,
      "payload" -> value.payload
    )
  }

  given Decoder[EventHandling] = Decoder.instance { cursor =>
    for
      eventId <- cursor.get[EventId]("eventId")
      eventType <- cursor.get[String]("eventType")
      handlerKey <- cursor.get[Option[String]]("handlerKey").map(_.getOrElse(eventType))
      payload <- cursor.get[Json]("payload")
    yield EventHandling(eventId, eventType, handlerKey, payload)
  }

final class EventHandlingJobHandler[Ports](
    handlers: Map[String, EventHandler[?, Ports, ?]]
) extends SingleStepJobHandler[Any, Ports, EventHandling](
      EventHandling.jobType
    ):

  override def retryPolicy: marcel.effects.RetryPolicy = marcel.effects.RetryPolicy.none

  override private[marcel] def systemWriteScopeFromJson(
      payload: Json,
      db: TypedDb[Any]
  ): AsyncWriteScope =
    summon[Decoder[EventHandling]]
      .decodeJson(payload)
      .toOption
      .flatMap(job => handlers.get(job.handlerKey))
      .map(_.systemWriteScope)
      .getOrElse(AsyncWriteScope.none)

  override def retryAt(job: EventHandling, ctx: JobCtx, finishedAt: Instant)(using
      db: TypedDb[Any]
  ): Option[Instant] =
    handlers
      .get(job.handlerKey)
      .flatMap(_.retryPolicy.nextRetryAt(ctx.attemptNumber, finishedAt))

  def handle(job: EventHandling, ctx: JobCtx, ports: Ports)(using
      db: TypedDb[Any],
      cap: marcel.effects.IdempotentWriteEffect
  ): Either[JobError, List[EventDraft]] =
    handlers.get(job.handlerKey) match
      case None =>
        Left(JobError.Permanent(s"unknown event handler: ${job.eventType}/${job.handlerKey}"))
      case Some(handlerAny) =>
        val handler = handlerAny.asInstanceOf[EventHandler[Any, Ports, AppEvent]]
        val eventCtx = EventCtx(
          eventId = job.eventId,
          attemptNumber = ctx.attemptNumber,
          startedAt = ctx.startedAt,
          idempotencyKey = ctx.idempotencyKey,
          principal = ctx.principal
        )
        handler.handleFromJson(job.payload, eventCtx, ports, db)
