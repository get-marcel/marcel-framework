package marcel.jobs

import io.circe.Json
import io.circe.syntax.*
import marcel.async.*
import marcel.core.*
import marcel.effects.*

private[marcel] enum EffectJob:
  case Execution(effect: RefTo[TrackedEffect])
  case Reconciliation(effect: RefTo[TrackedEffect])

  def effect: RefTo[TrackedEffect]

  def jobType: String = this match
    case _: Execution => BuiltInJobTypes.EffectExecution
    case _: Reconciliation => BuiltInJobTypes.EffectReconciliation

  def payload: Json = EffectExecution(effect).asJson

  /** The job's id is `envelope`'s, and it is due when `envelope` commits. */
  def requested(
      context: List[Ref],
      principal: JobPrincipal,
      envelope: EventEnvelope
  ): Event.JobRequested =
    Event.JobRequested(
      eventEnvelope = envelope,
      trackedJobId = RefTo[TrackedJob](envelope.id.value),
      jobType = jobType,
      payload = payload,
      context = context,
      runAt = envelope.t,
      groupKey = context.headOption.map(_.value).getOrElse(""),
      priority = 0,
      principal = principal,
      dataMode = PersistedAsyncDataMode.BuiltInJob
    )

private[marcel] object EffectJob:
  /** None for any other job type or an undecodable payload. */
  def of(jobType: String, payload: Json): Option[EffectJob] =
    byJobType
      .get(jobType)
      .flatMap(job =>
        EffectExecution.decodePayload(payload).toOption.map(_.trackedEffectId).map(job)
      )

  def of(job: TrackedJob): Option[EffectJob] = of(job.jobType, job.payload)

  def jobTypes: Set[String] = byJobType.keySet

  def isEffectJobType(jobType: String): Boolean = byJobType.contains(jobType)

  private val byJobType: Map[String, RefTo[TrackedEffect] => EffectJob] = Map(
    BuiltInJobTypes.EffectExecution -> Execution.apply,
    BuiltInJobTypes.EffectReconciliation -> Reconciliation.apply
  )
