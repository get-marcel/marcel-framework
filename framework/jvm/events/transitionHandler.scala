package marcel.events

import io.circe.{Decoder, Encoder, Json}
import io.circe.syntax.*
import marcel.core.*
import marcel.entity.*
import marcel.read.*
import marcel.rules.*
import marcel.jobs.JobError

/** Framework-synthesized domain event: a declared workflow transition was performed on a row.
  * Produced by the runtime whenever a persisted `FieldUpdated` carries a transition name; never
  * emitted by app code. Dispatched to subscribed `OnTransition` handlers through the same durable
  * EventHandling job machinery as app-defined `AppEvent`s.
  */
final case class TransitionOccurred(
    entity: EntityName,
    ref: Ref,
    transition: String
) extends AppEvent

object TransitionOccurred:

  def eventTypeFor(entity: EntityName, transition: String): String =
    s"__marcel.transition.${entity.value}.$transition"

  given Encoder[TransitionOccurred] = Encoder.instance { e =>
    Json.obj(
      "entity" -> e.entity.asJson,
      "ref" -> e.ref.asJson,
      "transition" -> e.transition.asJson
    )
  }

  given Decoder[TransitionOccurred] = Decoder.instance { c =>
    for
      entity <- c.get[EntityName]("entity")
      ref <- c.get[Ref]("ref")
      transition <- c.get[String]("transition")
    yield TransitionOccurred(entity, ref, transition)
  }

  def metaFor(entity: EntityName, transition: String): AppEventMeta[TransitionOccurred] =
    AppEventMeta(
      eventType = eventTypeFor(entity, transition),
      extractContext = e => List(e.ref),
      encoder = summon[Encoder[TransitionOccurred]],
      decoder = summon[Decoder[TransitionOccurred]]
    )

/** Async reaction to one workflow transition — the home for producing collateral domain/effect
  * intents whose failure must NOT block the transition. Durable and retried per `retryPolicy`; the
  * reaction itself is at-least-once and therefore receives `IdempotentWriteEffect`. Unsafe provider
  * work is returned as a tracked `EffectRequested`, never performed inline.
  *
  * {{{
  * object TicketApprovedEmail extends OnTransition[Ticket, AppEffects](Ticket.approve):
  *   def onTransition(ticket: Ticket, ctx: EventCtx, ports: AppEffects)(using
  *       db: TypedDb[Any], cap: IdempotentWriteEffect
  *   ) =
  *     Right(List(TicketApprovedEmailRequested(ticket.id)))
  * }}}
  *
  * Register in `RuntimeOptions.eventHandlers` (it IS an `EventHandler`). The matching tracked
  * effect handler owns email delivery and its explicit crash-window mode.
  *
  * `key` distinguishes multiple reactions to the same transition; the default collides on purpose
  * (boot fails loudly on duplicates) so a second reaction must name itself.
  */
abstract class OnTransition[E, Ports](
    t: WorkflowTransition[E, ?],
    key: String = "reaction"
)(using m: MarcelEntity[E])
    extends EventHandler[Any, Ports, TransitionOccurred](key)(using
      TransitionOccurred.metaFor(m.entityDef.name, t.name)
    ):

  // The subscription is by NAME, so a transition that is not one of the machine's declarations
  // subscribes to an event type nothing ever emits — a reaction that silently never fires. Parallel
  // edges make that easy to hit: splitting `cancel` into `customer-cancel`/`admin-cancel` leaves any
  // reaction still spelling `cancel` dead. Fail at construction (boot) instead.
  WorkflowCommands.declarationError(
    m.entityDef.name,
    m.entityDef.workflow,
    t.name,
    t.from.map(_.toString),
    t.to.toString
  ) match
    case Some(message) => throw IllegalArgumentException(s"OnTransition: $message")
    case None => ()

  /** React to the transition. `row` is the entity as of handler EXECUTION time — the transition is
    * already persisted, and later writes may also be visible (async semantics). A row deleted
    * between the transition and the reaction skips the handler silently.
    */
  def onTransition(row: E, ctx: EventCtx, ports: Ports)(using
      db: TypedDb[Any],
      cap: marcel.effects.IdempotentWriteEffect
  ): Either[JobError, List[EventDraft]]

  final def handle(event: TransitionOccurred, ctx: EventCtx, ports: Ports)(using
      db: TypedDb[Any],
      cap: marcel.effects.IdempotentWriteEffect
  ): Either[JobError, List[EventDraft]] =
    db.rawDb.get(m.entityDef.name).flatMap(_.get(event.ref)) match
      case None => Right(Nil)
      case Some(data) =>
        m.entityDef.decoder.decodeJson(Json.fromFields(data)) match
          case Left(err) =>
            Left(
              JobError.Permanent(
                s"OnTransition(${m.entityDef.name.value}.${t.name}): row decode failed — " +
                  err.getMessage
              )
            )
          case Right(row) => onTransition(row, ctx, ports)
