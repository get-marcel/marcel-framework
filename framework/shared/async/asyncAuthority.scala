package marcel.async

import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.MarcelPrimitive

/** Durable, least-authority budget for asynchronous work without an end-user principal.
  *
  * The four namespaces are separate on purpose: permission to update an `invoice` row does not
  * imply permission to enqueue an arbitrary job or effect. Empty is the safe app-handler default.
  */
final case class AsyncWriteScope(
    entities: Set[EntityName] = Set.empty,
    appEvents: Set[String] = Set.empty,
    effects: Set[String] = Set.empty,
    jobs: Set[String] = Set.empty
) derives MarcelCodec:
  def intersect(other: AsyncWriteScope): AsyncWriteScope =
    AsyncWriteScope(
      entities = entities intersect other.entities,
      appEvents = appEvents intersect other.appEvents,
      effects = effects intersect other.effects,
      jobs = jobs intersect other.jobs
    )

  def permitsEntity(entity: EntityName): Boolean = entities(entity)
  def permitsAppEvent(eventType: String): Boolean = appEvents(eventType)
  def permitsEffect(effectType: String): Boolean = effects(effectType)
  def permitsJob(jobType: String): Boolean = jobs(jobType)

object AsyncWriteScope:
  val none: AsyncWriteScope = AsyncWriteScope()

  def ofEntities(names: EntityName*): AsyncWriteScope = AsyncWriteScope(entities = names.toSet)

/** The principal captured when durable work is enqueued.
  *
  * `Actor` stores only the stable user reference (or explicit anonymity). The runtime rehydrates
  * the user and rebuilds the app's AuthContext from current state for every attempt. `System`
  * carries the upstream capability budget so carrier jobs cannot turn a narrow handler into a
  * broader one after a retry or restart.
  */
enum JobPrincipal derives MarcelCodec:
  case Actor(actor: Option[RefTo[User]])
  case System(scope: AsyncWriteScope)

  /** This principal for a hook whose handler grants `handlerScope`: an actor stays as it is, and a
    * system scope keeps only what the handler also grants.
    */
  private[marcel] def narrowedTo(handlerScope: => AsyncWriteScope): JobPrincipal = this match
    case actor: Actor => actor
    case System(upstream) => System(upstream.intersect(handlerScope))

object JobPrincipal:
  val anonymous: JobPrincipal = Actor(None)
  val unprivilegedSystem: JobPrincipal = System(AsyncWriteScope.none)

enum JobPrincipalKind derives MarcelCodec:
  case Actor, System

object JobPrincipalKind:
  private[marcel] given MarcelPrimitive[JobPrincipalKind] = MarcelPrimitive.taggedEnum
