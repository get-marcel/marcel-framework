package marcel.events

import marcel.core.{EventDraft, Ref}

import io.circe.{Decoder, Encoder}

/** Marker trait for app-defined domain events. Producing and consuming these events is a framework
  * primitive: commands, crons, delayed emissions, and event handlers can all emit an `AppEvent`;
  * the runtime persists it as `Event.AppEventProduced` and dispatches subscribed handlers
  * asynchronously through the durable job worker.
  */
trait AppEvent

final class AppEventMeta[E <: AppEvent](
    val eventType: String,
    val extractContext: E => List[Ref],
    val encoder: Encoder[E],
    val decoder: Decoder[E]
)

object AppEvent:

  inline def derived[E <: AppEvent]: AppEventMeta[E] =
    ${ AppEventMacro.deriveImpl[E] }

  def toDraft[E <: AppEvent](event: E)(using meta: AppEventMeta[E]): EventDraft =
    EventDraft.AppEventProduced(
      eventType = meta.eventType,
      payload = meta.encoder(event),
      context = meta.extractContext(event)
    )

  extension [E <: AppEvent](event: E)(using meta: AppEventMeta[E])
    def produced: EventDraft = toDraft(event)

  given conv[E <: AppEvent](using meta: AppEventMeta[E]): Conversion[E, EventDraft] =
    event => toDraft(event)
