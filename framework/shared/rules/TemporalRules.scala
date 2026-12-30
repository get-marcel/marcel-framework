package marcel.rules

import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.jobs.*
import marcel.read.*
import marcel.write.*

import io.circe.Json

import java.time.Instant
import scala.concurrent.duration.FiniteDuration

/** Typeclass absorbing the two shapes an `at` time-field extractor can legitimately return: a
  * required `Instant` (the row always has a deadline) or an `Option[Instant]` (the deadline may be
  * unset). Both collapse to `Option[Instant]` — `None` means "no timer for this row right now".
  *
  * The point of the typeclass (rather than an `E => Long` extractor) is that entity time fields are
  * `java.time.Instant` in Scala — only the codec sees epoch-ms. Accepting `Long` would let any
  * counter/price/id compile as a deadline. `TemporalField` keeps the extractor honest at the type
  * level while still accepting both the required and the optional shape.
  */
trait TemporalField[T]:
  def toInstant(value: T): Option[Instant]

object TemporalField:
  given TemporalField[Instant] with
    def toInstant(value: Instant): Option[Instant] = Some(value)

  given TemporalField[Option[Instant]] with
    def toInstant(value: Option[Instant]): Option[Instant] = value

/** One offset+drafts step of an escalation chain (`Step.before` / `Step.atDeadline` /
  * `Step.after`). The `offsetMs` is relative to the anchor instant (`at` field ± any builder-level
  * `minus`/`plus`).
  */
final case class TemporalStep[E](offsetMs: Long, drafts: E => List[EventDraft])

object Step:
  /** Fire `d` before the anchor instant. */
  def before[E](d: FiniteDuration)(drafts: E => List[EventDraft]): TemporalStep[E] =
    TemporalStep(-d.toMillis, drafts)

  def atDeadline[E](drafts: E => List[EventDraft]): TemporalStep[E] =
    TemporalStep(0L, drafts)

  /** Fire `d` after the anchor instant. */
  def after[E](d: FiniteDuration)(drafts: E => List[EventDraft]): TemporalStep[E] =
    TemporalStep(d.toMillis, drafts)

/** What a rule does with a desired instant that had already passed when the row came into
  * existence.
  *
  * There is no default. [[FireNow]] is what the runtime has always done — a late reminder beats no
  * reminder — but it was invisible, and an app whose brief said "if there is less than a day left
  * when they book, do not send it" declared a timer that fired immediately and a prose rule
  * claiming the opposite. Making the choice a compile-time stage means the question is answered
  * where the timer is written, by whoever knows the answer.
  *
  * The comparison is against the row's creation instant, never against `now`: a desired timer has
  * to be a pure function of the row, or reconcile would answer differently on every scan and a
  * replay would not agree with the live run.
  */
enum AlreadyPast:
  case Skip, FireNow

/** A single, fully-specified temporal rule: for every row of `entityDef`, WHILE `condition` holds,
  * a timer is desired at `instantOf(row)` that produces `draftsOf(row)` when it fires. The desired
  * timer is a pure function of the row — no `now`. Constructed only through the typestate builder
  * (`TemporalRule.at(...).ifAlreadyPast(...).emit`/`.escalate`); never by hand in app code.
  */
final class TemporalRule[E] private[marcel] (
    val entityDef: EntityDef[E],
    val key: String,
    private val instantOf: E => Option[Instant],
    private val condition: E => Boolean,
    private val draftsOf: E => List[EventDraft],
    val systemWriteScope: AsyncWriteScope,
    val whenAlreadyPast: AlreadyPast
):
  def entityName: EntityName = entityDef.name

  /** A row that fails to decode carries no timer, but the failure is REPORTED (like `Db.all` /
    * `db.trackedJobs` do): a schema-drift bug that breaks decoding would otherwise silently disarm
    * every temporal timer on the entity with zero diagnostics.
    */
  private def decode(ref: Ref, inst: EntityInstance): Option[E] =
    entityDef.decoder.decodeJson(Json.fromFields(inst)) match
      case Right(row) => Some(row)
      case Left(err) =>
        QueryDiagnostics.report(
          s"temporal-rules: row decode failed for ${entityDef.name.value}/${ref.value} " +
            s"(rule '$key'): ${err.getMessage}"
        )
        None

  /** Desired fire instant, at storable precision, for a raw row, or `None` when the condition is
    * false, the time field is absent, or the instant had already passed when the row was created
    * and the rule says [[AlreadyPast.Skip]]. Pure — no `now`.
    *
    * Under [[AlreadyPast.FireNow]] a past instant is still desired and the job worker fires it
    * immediately. Under [[AlreadyPast.Skip]] no timer is armed at all, which is what "if it is
    * already too late when they book, do not send it" means.
    */
  def desiredRunAt(ref: Ref, inst: EntityInstance): Option[Instant] =
    AppCodeFailure.contained(
      decode(ref, inst).flatMap(row =>
        if condition(row) then runAtOf(row).filter(isArmable(inst, _))
        else None
      )
    )

  private def runAtOf(row: E): Option[Instant] = instantOf(row).map(EpochMillis.storable)

  /** `Skip` compares the desired instant against the row's own creation time — the only reading
    * that keeps `desiredRunAt` a pure function of the row. A row with no recorded creation instant
    * (only a hand-built fixture) is armed, because there is nothing to be late relative to.
    */
  private def isArmable(inst: EntityInstance, runAt: Instant): Boolean = whenAlreadyPast match
    case AlreadyPast.FireNow => true
    case AlreadyPast.Skip => createdAtOf(inst).forall(createdAt => !runAt.isBefore(createdAt))

  private def createdAtOf(inst: EntityInstance): Option[Instant] =
    EntityTimestamps.decodeOrThrow(inst).createdAt

  /** Fire-time re-evaluation: `(recomputedRunAt, drafts)` from the FRESH row, or `None` when the
    * row no longer decodes, the condition turned false, or the time field is now absent. The caller
    * compares `recomputedRunAt` against the job's `scheduledFor` and no-ops on a mismatch.
    *
    * NOT shared with `desiredRunAt` on purpose: `fire` evaluates the app's drafts factory, which
    * must never run during a reconcile scan.
    */
  def fire(ref: Ref, inst: EntityInstance): Option[(Instant, List[EventDraft])] =
    decode(ref, inst).flatMap(row =>
      if condition(row) then runAtOf(row).map(runAt => (runAt, draftsOf(row)))
      else None
    )

/** Entry point for the typestate builder. `TemporalRule.at[Task]` fixes the entity; the following
  * `apply` fixes the time field (typed through `TemporalField`, so only `Instant` /
  * `Option[Instant]` fields compile) and the rule key.
  */
object TemporalRule:
  def at[E](using m: MarcelEntity[E]): AtBuilder[E] = new AtBuilder[E](m)

/** Second stage of `TemporalRule.at[E]` — pins the time field and key. Split from `at` so `E` can
  * be given explicitly (`at[Task]`) while `T` infers from the field lambda (Scala can't partially
  * apply type params on a single method).
  */
final class AtBuilder[E] private[marcel] (m: MarcelEntity[E]):
  def apply[T](field: E => T, key: String)(using tf: TemporalField[T]): TemporalRuleBuilder[E] =
    new TemporalRuleBuilder[E](
      entityDef = m.entityDef,
      key = key,
      extractBase = e => tf.toInstant(field(e)),
      offsetMs = 0L,
      condition = _ => true,
      systemWriteScope = AsyncWriteScope.none
    )

/** The unfinished builder. `minus`/`plus`/`onlyWhile`/`withSystemWriteScope` keep returning one;
  * only `ifAlreadyPast` moves on, and only the stage it returns can finish the rule. A rule left
  * dangling here fails to compile at the registration site, and one that never answered the
  * already-past question cannot be finished at all.
  */
final class TemporalRuleBuilder[E] private[marcel] (
    entityDef: EntityDef[E],
    key: String,
    extractBase: E => Option[Instant],
    offsetMs: Long,
    condition: E => Boolean,
    systemWriteScope: AsyncWriteScope
):
  /** Shift the anchor instant earlier (a reminder BEFORE the deadline). */
  def minus(d: FiniteDuration): TemporalRuleBuilder[E] =
    new TemporalRuleBuilder(
      entityDef,
      key,
      extractBase,
      offsetMs - d.toMillis,
      condition,
      systemWriteScope
    )

  /** Shift the anchor instant later (a follow-up AFTER the deadline). */
  def plus(d: FiniteDuration): TemporalRuleBuilder[E] =
    new TemporalRuleBuilder(
      entityDef,
      key,
      extractBase,
      offsetMs + d.toMillis,
      condition,
      systemWriteScope
    )

  /** Gate the timer on a row predicate. Semantics are continuous: while it holds the timer stays
    * armed; the moment it turns false the timer is disarmed (reconcile cancels, fire-time no-ops).
    * Chained calls compose with AND — `.onlyWhile(a).onlyWhile(b)` arms only while both hold.
    */
  def onlyWhile(p: E => Boolean): TemporalRuleBuilder[E] =
    val prev = condition
    new TemporalRuleBuilder(
      entityDef,
      key,
      extractBase,
      offsetMs,
      e => prev(e) && p(e),
      systemWriteScope
    )

  def withSystemWriteScope(scope: AsyncWriteScope): TemporalRuleBuilder[E] =
    new TemporalRuleBuilder(entityDef, key, extractBase, offsetMs, condition, scope)

  /** Answer what happens to an instant that had already passed when the row was created, and move
    * on to the stage that can finish the rule.
    */
  def ifAlreadyPast(policy: AlreadyPast): TemporalRuleTerminal[E] =
    new TemporalRuleTerminal(
      entityDef,
      key,
      extractBase,
      offsetMs,
      condition,
      systemWriteScope,
      policy
    )

/** The finishable builder: everything is decided except what the timer produces. Reachable only
  * through [[TemporalRuleBuilder.ifAlreadyPast]], which is what makes the already-past policy a
  * declaration rather than an undocumented default.
  */
final class TemporalRuleTerminal[E] private[marcel] (
    entityDef: EntityDef[E],
    key: String,
    extractBase: E => Option[Instant],
    offsetMs: Long,
    condition: E => Boolean,
    systemWriteScope: AsyncWriteScope,
    whenAlreadyPast: AlreadyPast
):
  /** Terminal: the timer produces these drafts (from the FRESH row) when it fires. */
  def emit(drafts: E => List[EventDraft]): TemporalRuleGroup =
    val off = offsetMs
    TemporalRuleGroup(
      List(
        new TemporalRule[E](
          entityDef,
          key,
          r => extractBase(r).map(_.plusMillis(off)),
          condition,
          drafts,
          systemWriteScope,
          whenAlreadyPast
        )
      )
    )

  /** Terminal sugar: expand into N independent rules sharing this builder's anchor and condition,
    * one per `(stepKey, Step)`. Keys become `"<key>/<stepKey>"`. Because the condition gates every
    * step at fire time, closing the row after an early step silently disarms the later ones.
    */
  def escalate(steps: (String, TemporalStep[E])*): TemporalRuleGroup =
    require(steps.nonEmpty, "escalate requires at least one step")
    TemporalRuleGroup(
      steps.toList.map { case (stepKey, step) =>
        val off = offsetMs + step.offsetMs
        new TemporalRule[E](
          entityDef,
          s"$key/$stepKey",
          r => extractBase(r).map(_.plusMillis(off)),
          condition,
          step.drafts,
          systemWriteScope,
          whenAlreadyPast
        )
      }
    )

/** A completed builder terminal — one rule from `emit`, N from `escalate`. Opaque to app code
  * beyond being the argument type of `TemporalRules.of`.
  */
final class TemporalRuleGroup private[marcel] (val rules: List[TemporalRule[?]])

/** The app's declared temporal-rule set, phantom-tagged by Schema `S` to match `MarcelApp`'s
  * signature. Registered via `MarcelApp.temporalRules = TemporalRules.of[Schema](...)`.
  */
final case class TemporalRuleSet[S](rules: List[TemporalRule[?]]):
  def isEmpty: Boolean = rules.isEmpty

  def ruleFor(entity: EntityName, key: String): Option[TemporalRule[?]] =
    rules.find(r => r.entityName == entity && r.key == key)

object TemporalRules:
  def empty[S]: TemporalRuleSet[S] = TemporalRuleSet[S](Nil)

  /** Register the app's temporal rules. Accepts only completed [[TemporalRuleGroup]]s, so an
    * unfinished builder (one that never reached `emit`/`escalate`) is a type error here.
    */
  def of[S](groups: TemporalRuleGroup*): TemporalRuleSet[S] =
    TemporalRuleSet[S](groups.toList.flatMap(_.rules))

  /** The stable identity prefix of a per-row timer. `runAt` completes the identity `(groupKey,
    * runAt)`; two schedulings of the same rule for the same row at the same instant are the same
    * timer.
    */
  def groupKey(entity: EntityName, rowId: String, ruleKey: String): String =
    s"__marcel.temporal/${entity.value}/$rowId/$ruleKey"

  /** One desired timer: a `(groupKey, runAt)` identity plus the pointers the job payload needs. */
  final case class DesiredTimer(
      groupKey: String,
      runAt: Instant,
      ref: Ref,
      ruleKey: String,
      entity: EntityName,
      systemWriteScope: AsyncWriteScope
  )

  /** Desired timers as a pure function of projected rows. `onlyRefs = Some(touched)` restricts the
    * scan to the rows a commit changed (per-commit reconcile); `None` scans every row (boot).
    */
  def desired(
      rules: TemporalRuleSet[?],
      db: RawDb,
      onlyRefs: Option[Set[Ref]]
  ): List[DesiredTimer] =
    rules.rules.flatMap { rule =>
      val rows = db.getOrElse(rule.entityName, Map.empty)
      // Per-commit path: look up only the touched refs (never traverse the whole entity map —
      // this runs under the writer lock on every commit). Boot path scans every row once.
      val filtered = onlyRefs match
        case Some(refs) => refs.toList.flatMap(ref => rows.get(ref).map(ref -> _))
        case None => rows.iterator
      filtered.iterator.flatMap { case (ref, inst) =>
        rule
          .desiredRunAt(ref, inst)
          .map(runAt =>
            DesiredTimer(
              groupKey(rule.entityName, ref.value, rule.key),
              runAt,
              ref,
              rule.key,
              rule.entityName,
              rule.systemWriteScope
            )
          )
      }
    }

  /** Reconcile desired timers against actual temporal jobs. `jobs` is expected to be pre-scoped to
    * the same population as `desired` (all temporal jobs at boot; `forTemporal(touched)` per
    * commit).
    *
    *   - a desired timer is SATISFIED by a temporal job with the same `(groupKey, runAt)` in status
    *     Queued / Attempting / Retrying / Succeeded / Failed (Succeeded/Failed count so a fired or
    *     permanently-failed timer never reschedules; Cancelled does NOT count);
    *   - a temporal job in Queued / Retrying whose `(groupKey, runAt)` is no longer desired is
    *     cancelled (moved deadline, condition now false, row deleted). Attempting is never
    *     cancelled — the lease is taken; fire-time re-validation neutralizes it if stale.
    */
  def diff(
      desired: List[DesiredTimer],
      jobs: List[TrackedJob]
  ): (List[DesiredTimer], List[TrackedJob]) =
    val satisfiedIdentities: Set[(String, Instant)] =
      jobs.collect {
        case j if isTemporal(j) && satisfiedStatus(j.status) => (j.groupKey, j.runAt)
      }.toSet
    val toSchedule = desired.filterNot(d => satisfiedIdentities.contains((d.groupKey, d.runAt)))
    val desiredIdentities = desired.map(d => (d.groupKey, d.runAt)).toSet
    val toCancel = jobs.filter(j =>
      isTemporal(j) && cancellableStatus(j.status) &&
        !desiredIdentities.contains((j.groupKey, j.runAt))
    )
    (toSchedule, toCancel)

  private def isTemporal(j: TrackedJob): Boolean =
    j.jobType == BuiltInJobTypes.TemporalRuleExecution

  private def satisfiedStatus(status: JobStatus): Boolean = status match
    case JobStatus.Queued => true
    case _: JobStatus.Attempting => true
    case _: JobStatus.Retrying => true
    case _: JobStatus.Succeeded => true
    case _: JobStatus.Failed => true
    case _: JobStatus.Skipped => true
    case _: JobStatus.Cancelled => false

  private def cancellableStatus(status: JobStatus): Boolean = status match
    case JobStatus.Queued => true
    case _: JobStatus.Retrying => true
    case _: JobStatus.Attempting => false
    case _: JobStatus.Succeeded => false
    case _: JobStatus.Failed => false
    case _: JobStatus.Skipped => false
    case _: JobStatus.Cancelled => false
