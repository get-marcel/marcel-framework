package marcel.simulator

import io.circe.Json
import marcel.core.{CommandName, EntityName, Event, OperationError, QueryName, Ref, RefTo}
import marcel.entity.{MarcelEntity, User}
import marcel.jobs.{Carrier, CarrierClosing, CarrierEnd, TrackedJob}

import java.time.Instant
import scala.concurrent.duration.FiniteDuration

/** How the worker settled one fired job. Read off the lifecycle events the dispatch appended, so a
  * step can refuse a failure instead of reporting the run green with the work undone.
  */
enum FiredJobOutcome:
  case Succeeded
  case Failed(error: String, retryAt: Option[Instant])
  case Cancelled(reason: String)

final case class FiredJob(
    jobId: RefTo[TrackedJob],
    jobType: String,
    outcome: FiredJobOutcome,
    producedEvents: List[Event]
)

object FiredJob:

  /** `None` means the dispatch appended no lifecycle event for this job — a simulator or worker
    * bug, never a normal outcome, so the caller raises rather than guessing.
    */
  def outcomeOf(jobId: RefTo[TrackedJob], events: List[Event]): Option[FiredJobOutcome] =
    events.reverse.iterator.flatMap(outcomeIn(jobId, _)).nextOption()

  private def outcomeIn(jobId: RefTo[TrackedJob], event: Event): Option[FiredJobOutcome] =
    event match
      case succeeded: Event.JobSucceeded if succeeded.trackedJobId == jobId =>
        Some(FiredJobOutcome.Succeeded)
      case failed: Event.JobFailed if failed.trackedJobId == jobId =>
        Some(FiredJobOutcome.Failed(failed.error, failed.retryAt))
      case cancelled: Event.JobCancelled if cancelled.trackedJobId == jobId =>
        Some(FiredJobOutcome.Cancelled(cancelled.reason))
      case closing =>
        Carrier.closedBy(closing).collect {
          case CarrierClosing(producer, CarrierEnd.Succeeded(_)) if producer.carrier == jobId =>
            FiredJobOutcome.Succeeded
          case CarrierClosing(producer, CarrierEnd.Failed(reason, _))
              if producer.carrier == jobId =>
            FiredJobOutcome.Failed(reason, None)
        }

enum CommandOutcomeRecord:
  case Accepted(
      createdRefsByEntityName: Map[EntityName, List[Ref]],
      producedEvents: List[Event]
  )
  // The runtime's own OperationError values, carried whole: re-encoding them to (code, text)
  // pairs would drop Field.field, Reference.entity/ref, Conflict.field and detail.
  case Rejected(errors: List[OperationError])

/** How one query step settled. The result stays JSON: pre-decoding would need the result type to
  * cross the ADT, and `world.value(name)` is the typed read.
  */
enum QueryOutcomeRecord:
  case Answered(result: Json)
  case Refused(errors: List[OperationError])

enum StepRecord:
  case Registered(stepIndex: Int, email: String, scenarioName: String, userRef: RefTo[User])
  case CommandRan(
      stepIndex: Int,
      commandName: CommandName,
      actor: ScenarioActor,
      outcome: CommandOutcomeRecord
  )
  case Queried(
      stepIndex: Int,
      queryName: QueryName,
      actor: ScenarioActor,
      args: Json,
      outcome: QueryOutcomeRecord
  )
  case Watched(
      stepIndex: Int,
      queryName: QueryName,
      actor: ScenarioActor,
      args: Json,
      result: Json
  )

  /** The value is never encoded into this record; it reaches a trace only inside the [[WorldView]]
    * a later `.expect` snapshots, and `world.value(name)` is its typed read.
    */
  case Captured(stepIndex: Int, scenarioName: String)
  case Observed(stepIndex: Int, label: String, world: WorldView)
  case ClockAdvanced(stepIndex: Int, by: FiniteDuration, landedAt: Instant)

  /** `.advanceTo` gets its own case rather than a manufactured duration: two valid instants can lie
    * further apart than a `FiniteDuration` holds.
    */
  case ClockMovedTo(stepIndex: Int, landedAt: Instant)
  case JobsFired(stepIndex: Int, firedAt: Instant, fired: List[FiredJob])
  case EffectsDrained(stepIndex: Int, drainedAt: Instant, fired: List[FiredJob])
  case WatchDenied(stepIndex: Int, queryName: QueryName, actor: ScenarioActor, args: Json)

final case class RecordedRejection(
    stepIndex: Int,
    commandName: CommandName,
    errors: List[OperationError]
)

/** One query the run ran and the app answered. `result` is the raw body. */
final case class RecordedQueryResult(
    stepIndex: Int,
    queryName: QueryName,
    args: Json,
    result: Json
)

final case class RecordedQueryRejection(
    stepIndex: Int,
    queryName: QueryName,
    args: Json,
    errors: List[OperationError]
)

/** The result of a successful run: every step, in order, with what it observed.
  *
  * Deliberately carries no transport capture. A scenario asserts that the effect EXECUTED and what
  * it produced — the `EffectRequested` payload a step's [[FiredJob.producedEvents]] carries, and
  * the rows the handler's success events wrote. What a message says is handler logic, unit-tested
  * by calling the handler directly with a fake port.
  */
final case class Trace(steps: List[StepRecord]):

  def at(label: String): Option[WorldView] =
    steps.collectFirst {
      case StepRecord.Observed(_, stepLabel, world) if stepLabel == label =>
        world
    }

  /** Every rejection here was declared with `expecting = RejectedWith(...)` — an undeclared one
    * fails the run before a `Trace` exists.
    */
  def rejections: List[RecordedRejection] =
    steps.collect {
      case StepRecord.CommandRan(index, commandName, _, CommandOutcomeRecord.Rejected(errors)) =>
        RecordedRejection(index, commandName, errors)
    }

  /** Every query the run ran and the app answered, in step order. */
  def queryResults: List[RecordedQueryResult] =
    steps.collect {
      case StepRecord.Queried(index, queryName, _, args, QueryOutcomeRecord.Answered(result)) =>
        RecordedQueryResult(index, queryName, args, result)
    }

  /** Every query refusal the run declared with `queryExpecting`; an undeclared one fails the run
    * before a `Trace` exists, exactly like a command's.
    */
  def queryRejections: List[RecordedQueryRejection] =
    steps.collect {
      case StepRecord.Queried(index, queryName, _, args, QueryOutcomeRecord.Refused(errors)) =>
        RecordedQueryRejection(index, queryName, args, errors)
    }

  def firedJobs: List[FiredJob] =
    steps.flatMap {
      case StepRecord.JobsFired(_, _, fired) => fired
      case StepRecord.EffectsDrained(_, _, fired) => fired
      case _ => Nil
    }

  /** Every event the run's accepted APP commands and fired jobs produced, in step order.
    *
    * A `.register` step is excluded, and deliberately: it is a fixture primitive that mints a user
    * through the framework's own auth command, not something the app under test did. Its outcome —
    * the minted user — is [[StepRecord.Registered]], and `createdRefs[User]` reads it from there.
    * The framework's registration handler emits no `EffectRequested`, so [[requestedEffects]] is
    * complete regardless.
    */
  def producedEvents: List[Event] =
    steps.flatMap {
      case StepRecord.CommandRan(_, _, _, CommandOutcomeRecord.Accepted(_, events)) => events
      case StepRecord.JobsFired(_, _, fired) => fired.flatMap(_.producedEvents)
      case StepRecord.EffectsDrained(_, _, fired) => fired.flatMap(_.producedEvents)
      case _ => Nil
    }

  /** Every effect the run ASKED for — from a command directly or from a job that fired one. This is
    * the request-level view a scenario asserts a send with: which intent, for whom, with what
    * payload. It says nothing about what crossed the wire, and is not meant to.
    */
  def requestedEffects: List[Event.EffectRequested] =
    producedEvents.collect { case requested: Event.EffectRequested => requested }

  /** Typed twin of the string-keyed [[createdRefs]]: the schema name comes from the entity's own
    * derivation, so a renamed entity is a compile error here instead of an empty list.
    */
  def createdRefs[E](using entityName: EntityNameOf[E]): List[RefTo[E]] =
    createdRefs(entityName.value).map(entityRef => RefTo[E](entityRef.value))

  def createdRefs(entityTypeName: EntityName): List[Ref] =
    steps.flatMap {
      // A `.register` step mints a User through the framework's own command; excluding it would
      // make `createdRefs[User]` empty for a run whose users all came from registrations.
      case StepRecord.Registered(_, _, _, userRef) if entityTypeName == Trace.userEntityName =>
        List(Ref(userRef.value))
      case StepRecord.CommandRan(
            _,
            _,
            _,
            CommandOutcomeRecord.Accepted(createdRefsByEntityName, _)
          ) =>
        createdRefsByEntityName.getOrElse(entityTypeName, Nil)
      case StepRecord.JobsFired(_, _, fired) => createdByJobs(fired, entityTypeName)
      case StepRecord.EffectsDrained(_, _, fired) => createdByJobs(fired, entityTypeName)
      case _ => Nil
    }

  private def createdByJobs(fired: List[FiredJob], entityTypeName: EntityName): List[Ref] =
    fired.flatMap(job =>
      ScenarioBindings
        .createdRefsByEntityName(job.producedEvents)
        .getOrElse(entityTypeName, Nil)
    )

object Trace:
  private val userEntityName: EntityName = MarcelEntity.of[User].name

object StepDescription:

  // complexity-allow: one exhaustive rendering per step kind; splitting it would trade the
  // compiler's exhaustivity check for a catch-all.
  def of(step: ScenarioStep): String = step match
    case ScenarioStep.Command(_, commandName, _, _, _) => s".command ${commandName.value}"
    case ScenarioStep.CommandWith(_, commandName, _, _, _) =>
      s".commandWith ${commandName.value}"
    case ScenarioStep.Query(_, queryName, _, _, _) => s".query ${queryName.value}"
    case ScenarioStep.QueryWith(_, queryName, _, _, _) => s".queryWith ${queryName.value}"
    case ScenarioStep.Watch(_, queryName, _, _) => s".watch ${queryName.value}"
    case ScenarioStep.WatchExpecting(_, queryName, _) => s".watchExpecting ${queryName.value}"
    case ScenarioStep.Register(email, bindingName) =>
      s""".register("$email", as = "$bindingName")"""
    case ScenarioStep.Expect(label, _) => s""".expect("$label")"""
    case ScenarioStep.Capture(bindingName, _) => s""".capture("$bindingName")"""
    case ScenarioStep.Advance(by) => s".advance($by)"
    case ScenarioStep.AdvanceTo(at) => s".advanceTo($at)"
    case _: ScenarioStep.FireDue => ".fireDue"
    case _: ScenarioStep.DrainEffects => ".drainEffects"
