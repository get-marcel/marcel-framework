//> using target.platform jvm

package app

import marcel.core.*
import marcel.effects.*
import marcel.forms.*
import marcel.handlers.*
import marcel.read.*

// Handlers block on a virtual thread; await Futures inline with a timeout.
//
// Keep `(using MarcelValidator[A])`: resolving it here while `A` is abstract would bind the
// no-op default and silently skip the concrete command's server-side validator.
abstract class Handler[A, P](s: CommandSpec[Schema, AuthContext, A, P])(using MarcelValidator[A])
    extends CommandHandler[Schema, AuthContext, CommandPorts, A, P](s)

// PureHandler makes the optimistic hint canonical and final, preventing client/server drift or IO.
abstract class PureHandler[A](s: CommandSpec[Schema, AuthContext, A, Any])(using MarcelValidator[A])
    extends marcel.handlers.PureHandler[Schema, AuthContext, A](s)

/** A read through a port, a secret or an external service. */
abstract class ServerQuery[A, P, R](s: QuerySpec[Schema, AuthContext, A, P, R])(using
    MarcelValidator[A]
) extends marcel.handlers.ServerQueryHandler[Schema, AuthContext, CommandPorts, A, P, R](s)

// Webhook verification sees raw bytes before decoding; dedupe on the provider's stable event id.
// `Left` is a persisted permanent 400, while a throw is an unpersisted retryable 500. Registration
// challenges bypass the handler and log entirely.
abstract class AppWebhook(webhookName: String)
    extends marcel.webhooks.WebhookHandler[Schema, CommandPorts](webhookName)

// Keep `ResultShape[Result]` here: resolved while abstract, it loses `Unit`.
abstract class CapturedAsyncHandler[E <: EffectRequested[Err], Err, Result](using
    EffectRequestedMeta[E],
    ResultShape[Result]
) extends marcel.effects.CapturedEffectHandler[Schema, Ports, E, Err, Result]

abstract class MaterializedAsyncHandler[E <: EffectRequested[Err], Err, Prepared, Result](using
    EffectRequestedMeta[E],
    ResultShape[Result]
) extends marcel.effects.MaterializedEffectHandler[Schema, Ports, E, Err, Prepared, Result]

abstract class CapturedJobHandler[J <: marcel.jobs.JobRequested, Result](using
    marcel.jobs.JobRequestedMeta[J]
) extends marcel.jobs.CapturedJobHandler[Schema, Ports, J, Result]

abstract class MaterializedJobHandler[J <: marcel.jobs.JobRequested, Prepared, Result](using
    marcel.jobs.JobRequestedMeta[J]
) extends marcel.jobs.MaterializedJobHandler[Schema, Ports, J, Prepared, Result]

abstract class LatestJobHandler[J <: marcel.jobs.JobRequested, Prepared, Result](using
    marcel.jobs.JobRequestedMeta[J]
) extends marcel.jobs.LatestJobHandler[Schema, Ports, J, Prepared, Result]

// At-least-once after a crash: emit EffectRequested for unsafe work.
abstract class DomainEventHandler[E <: marcel.events.AppEvent](key: String)(using
    marcel.events.AppEventMeta[E]
) extends marcel.events.EventHandler[Schema, Ports, E](key)

// A full Handler may refine an optimistic mutation, but its hint must still emit that mutation so
// the row appears immediately and reconciles with the server result.

object AddShoppingItemHandler extends PureHandler(AddShoppingItemCommand)
object MarkShoppingItemHandler extends PureHandler(MarkShoppingItemCommand)
object RemoveShoppingItemHandler extends PureHandler(RemoveShoppingItemCommand)
