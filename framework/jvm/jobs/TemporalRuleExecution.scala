package marcel.jobs

import java.time.Instant

import io.circe.{Decoder, Encoder, Json}
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.read.*
import marcel.rules.*

/** Fire-time payload of a temporal-rule timer. Carries only POINTERS (entity, row ref, rule key)
  * and the instant the timer was scheduled for — NOT frozen drafts. The drafts are produced from
  * the FRESH row at fire time, so a reminder always describes current state.
  */
final case class TemporalRuleExecution(
    entityName: String,
    ref: Ref,
    ruleKey: String,
    scheduledFor: Instant
)

object TemporalRuleExecution:
  import EpochMillis.given

  val jobType: String = BuiltInJobTypes.TemporalRuleExecution

  given Encoder[TemporalRuleExecution] = Encoder.instance { value =>
    Json.obj(
      "entityName" -> value.entityName.asJson,
      "ref" -> value.ref.value.asJson,
      "ruleKey" -> value.ruleKey.asJson,
      "scheduledFor" -> value.scheduledFor.asJson
    )
  }

  given Decoder[TemporalRuleExecution] = Decoder.instance { cursor =>
    for
      entityName <- cursor.get[String]("entityName")
      ref <- cursor.get[String]("ref").map(Ref.apply)
      ruleKey <- cursor.get[String]("ruleKey")
      scheduledFor <- cursor.get[Instant]("scheduledFor")
    yield TemporalRuleExecution(entityName, ref, ruleKey, scheduledFor)
  }

/** Fires a temporal-rule timer with belt-and-braces re-validation against the fresh row.
  * Correctness never depends on a perfect reconcile — any of these conditions succeeds as a no-op
  * (nothing appended beyond `JobSucceeded`):
  *
  *   - the rule was removed from the declaration after this timer was scheduled;
  *   - the target row is gone (deleted or no longer decodes);
  *   - the condition (`onlyWhile`) is now false;
  *   - the recomputed instant no longer equals this job's `scheduledFor` (the deadline moved — a
  *     freshly-scheduled timer covers the new instant).
  *
  * The re-validation + drafts live in `succeededDrafts`, NOT `handle`. The worker evaluates the
  * complete attempt through `TrackingDb` and validates every entity read while holding the writer
  * lock. If the row is disarmed, deleted, or moved after this method reads it, the stale drafts are
  * discarded and an immediate retry re-evaluates the current row; no stale reminder can commit.
  *
  * `RetryPolicy.none`: a temporal timer either applies to current state or it doesn't; there is
  * nothing to retry.
  */
final class TemporalRuleExecutionJobHandler(rules: TemporalRuleSet[?])
    extends SingleStepJobHandler[Any, Any, TemporalRuleExecution](
      TemporalRuleExecution.jobType
    ):
  override private[marcel] def preservesPersistedSystemScope: Boolean = true
  override def retryPolicy: marcel.effects.RetryPolicy = marcel.effects.RetryPolicy.none

  def handle(job: TemporalRuleExecution, ctx: JobCtx, ports: Any)(using
      db: TypedDb[Any],
      cap: marcel.effects.IdempotentWriteEffect
  ): Either[JobError, List[EventDraft]] =
    Right(Nil) // all work happens in writer-fenced succeededDrafts

  override def succeededDrafts(job: TemporalRuleExecution, ctx: JobCtx, finishedAt: Instant)(using
      db: TypedDb[Any]
  ): List[EventDraft] =
    val entity = EntityName(job.entityName)
    rules.ruleFor(entity, job.ruleKey) match
      case None => Nil // rule removed after scheduling
      case Some(rule) =>
        db.rawDb.getOrElse(entity, Map.empty).get(job.ref) match
          case None => Nil // row deleted / never existed
          case Some(inst) =>
            rule.fire(job.ref, inst) match
              case Some((recomputedRunAt, drafts)) if recomputedRunAt == job.scheduledFor =>
                drafts
              case _ => Nil // condition false, field cleared, or deadline moved
