package marcel.test

import io.circe.Json
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.rules.*
import munit.FunSuite

import java.time.Instant
import scala.concurrent.duration.*

/** Direct unit coverage for the three pure functions on the temporal-rule model:
  * `TemporalRule.desiredRunAt` (the row → desired fire instant projection the reconciler scans
  * with), `TemporalRule.fire` (the fire-time re-evaluation the job worker settles against) and
  * `TemporalRuleSet.ruleFor` (the `(entity, key)` lookup the job payload resolves through).
  *
  * `TemporalRulesSpec` drives these through a live `Runtime` (`CatsEffectSuite`, real event log,
  * job worker). This spec is a plain `FunSuite` so each contract — condition gate, unset optional
  * field, offset arithmetic, undecodable row, past deadline — is asserted on the function itself.
  */
class TemporalRulePureSpec extends FunSuite:

  case class Reminder(
      id: RefTo[Reminder],
      createdAt: Instant,
      updatedAt: Instant,
      dueAt: Instant,
      snoozedUntil: Option[Instant],
      isDone: Boolean
  ) extends Entity[Reminder] derives MarcelCodec, MarcelEntity

  case class Note(
      id: RefTo[Note],
      createdAt: Instant,
      updatedAt: Instant,
      remindAt: Instant
  ) extends Entity[Note] derives MarcelCodec, MarcelEntity

  private val deadline: Instant = Instant.parse("2026-06-18T17:30:00Z")
  private val reminderRef: Ref = Ref("r1")

  private def noDrafts(entity: Reminder): List[EventDraft] =
    val _ = entity
    Nil

  private def instanceOf(reminder: Reminder): EntityInstance =
    encodeAsMap(reminder)

  private val openReminder: Reminder =
    Reminder(RefTo[Reminder]("r1"), Instant.EPOCH, Instant.EPOCH, deadline, None, isDone = false)

  private def firstRule(group: TemporalRuleGroup): TemporalRule[?] =
    group.rules match
      case single :: Nil => single
      case other => fail(s"expected a single rule, got ${other.size}")

  /** `desiredRunAt` is typed on the rule's own entity, but `TemporalRuleGroup` erases it — this
    * re-reads the rule at the concrete type the tests build with.
    */
  private def dueRule(build: TemporalRuleBuilder[Reminder] => TemporalRuleGroup): TemporalRule[?] =
    firstRule(build(TemporalRule.at[Reminder](_.dueAt, "due")))

  // desiredRunAt

  test("desiredRunAt is the anchor field instant"):
    val rule = dueRule(_.ifAlreadyPast(AlreadyPast.FireNow).emit(noDrafts))
    assertEquals(
      rule.desiredRunAt(reminderRef, instanceOf(openReminder)),
      Some(deadline)
    )

  test("desiredRunAt subtracts a `minus` offset from the anchor"):
    val rule = dueRule(_.minus(30.minutes).ifAlreadyPast(AlreadyPast.FireNow).emit(noDrafts))
    assertEquals(
      rule.desiredRunAt(reminderRef, instanceOf(openReminder)),
      Some(deadline.minusSeconds(30 * 60))
    )

  test("desiredRunAt adds a `plus` offset to the anchor"):
    val rule = dueRule(_.plus(2.hours).ifAlreadyPast(AlreadyPast.FireNow).emit(noDrafts))
    assertEquals(
      rule.desiredRunAt(reminderRef, instanceOf(openReminder)),
      Some(deadline.plusSeconds(2 * 3600))
    )

  test("desiredRunAt nets `minus` and `plus` into one offset"):
    val rule =
      dueRule(_.minus(1.hour).plus(15.minutes).ifAlreadyPast(AlreadyPast.FireNow).emit(noDrafts))
    assertEquals(
      rule.desiredRunAt(reminderRef, instanceOf(openReminder)),
      Some(deadline.minusSeconds(45 * 60))
    )

  test("desiredRunAt still desires a deadline already in the past (a late timer beats none)"):
    val past = openReminder.copy(dueAt = Instant.parse("1999-01-01T00:00:00Z"))
    val rule = dueRule(_.ifAlreadyPast(AlreadyPast.FireNow).emit(noDrafts))
    assertEquals(
      rule.desiredRunAt(reminderRef, instanceOf(past)),
      Some(Instant.parse("1999-01-01T00:00:00Z"))
    )

  test("desiredRunAt disarms the timer while the condition is false"):
    val rule = dueRule(_.onlyWhile(!_.isDone).ifAlreadyPast(AlreadyPast.FireNow).emit(noDrafts))
    assertEquals(
      rule.desiredRunAt(reminderRef, instanceOf(openReminder)),
      Some(deadline)
    )
    assertEquals(
      rule.desiredRunAt(reminderRef, instanceOf(openReminder.copy(isDone = true))),
      None
    )

  test("desiredRunAt requires every chained condition to hold (they compose with AND)"):
    val rule = dueRule(
      _.onlyWhile(!_.isDone)
        .onlyWhile(_.snoozedUntil.isEmpty)
        .ifAlreadyPast(AlreadyPast.FireNow)
        .emit(noDrafts)
    )
    assertEquals(
      rule.desiredRunAt(reminderRef, instanceOf(openReminder)),
      Some(deadline)
    )
    assertEquals(
      rule.desiredRunAt(reminderRef, instanceOf(openReminder.copy(snoozedUntil = Some(deadline)))),
      None
    )

  test("desiredRunAt on an Option anchor is None while the field is unset"):
    val rule = firstRule(
      TemporalRule
        .at[Reminder](_.snoozedUntil, "snooze")
        .ifAlreadyPast(AlreadyPast.FireNow)
        .emit(noDrafts)
    )
    assertEquals(rule.desiredRunAt(reminderRef, instanceOf(openReminder)), None)

  test("desiredRunAt on an Option anchor fires once the field is set"):
    val snoozed = openReminder.copy(snoozedUntil = Some(deadline))
    val rule = firstRule(
      TemporalRule
        .at[Reminder](_.snoozedUntil, "snooze")
        .ifAlreadyPast(AlreadyPast.FireNow)
        .emit(noDrafts)
    )
    assertEquals(rule.desiredRunAt(reminderRef, instanceOf(snoozed)), Some(deadline))

  test("desiredRunAt on an Option anchor applies the offset only to the set value"):
    val snoozed = openReminder.copy(snoozedUntil = Some(deadline))
    val builder = TemporalRule.at[Reminder](_.snoozedUntil, "snooze").minus(10.minutes)
    val rule = firstRule(builder.ifAlreadyPast(AlreadyPast.FireNow).emit(noDrafts))
    assertEquals(
      rule.desiredRunAt(reminderRef, instanceOf(snoozed)),
      Some(deadline.minusSeconds(600))
    )

  test("desiredRunAt carries no timer for a row that no longer decodes"):
    // Schema drift must disarm the timer rather than throw inside the writer's reconcile scan.
    val undecodable: EntityInstance = Map("id" -> Json.fromString("r1"))
    val rule = dueRule(_.ifAlreadyPast(AlreadyPast.FireNow).emit(noDrafts))
    assertEquals(rule.desiredRunAt(reminderRef, undecodable), None)

  test("desiredRunAt never evaluates the drafts factory"):
    val rule = dueRule(
      _.ifAlreadyPast(AlreadyPast.FireNow).emit(_ => fail("drafts factory was evaluated"))
    )
    assertEquals(
      rule.desiredRunAt(reminderRef, instanceOf(openReminder)),
      Some(deadline)
    )

  test("escalate gives every step the shared anchor plus its own offset"):
    val group = TemporalRule
      .at[Reminder](_.dueAt, "chase")
      .ifAlreadyPast(AlreadyPast.FireNow)
      .escalate(
        "warn" -> Step.before(1.hour)(noDrafts),
        "now" -> Step.atDeadline(noDrafts),
        "nag" -> Step.after(1.day)(noDrafts)
      )
    val instance = instanceOf(openReminder)
    assertEquals(
      group.rules.map(rule => rule.key -> rule.desiredRunAt(reminderRef, instance)),
      List(
        "chase/warn" -> Some(deadline.minusSeconds(3600)),
        "chase/now" -> Some(deadline),
        "chase/nag" -> Some(deadline.plusSeconds(86400))
      )
    )

  test("escalate steps stay gated by the builder's condition"):
    val group = TemporalRule
      .at[Reminder](_.dueAt, "chase")
      .onlyWhile(!_.isDone)
      .ifAlreadyPast(AlreadyPast.FireNow)
      .escalate("warn" -> Step.before(1.hour)(noDrafts), "now" -> Step.atDeadline(noDrafts))
    val closed = instanceOf(openReminder.copy(isDone = true))
    assertEquals(group.rules.map(_.desiredRunAt(reminderRef, closed)), List(None, None))

  // fire

  test("fire recomputes the instant from the fresh row and returns its drafts"):
    val rule = dueRule(_.ifAlreadyPast(AlreadyPast.FireNow).emit(noDrafts))
    assertEquals(
      rule.fire(reminderRef, instanceOf(openReminder)).map(_._1),
      Some(deadline)
    )

  test("desiredRunAt and fire report a sub-millisecond extractor at storable precision"):
    val rule = firstRule(
      TemporalRule
        .at[Reminder](_.dueAt.plusNanos(1_500_000L), "precise")
        .ifAlreadyPast(AlreadyPast.FireNow)
        .emit(noDrafts)
    )
    assertEquals(
      rule.desiredRunAt(reminderRef, instanceOf(openReminder)),
      Some(deadline.plusMillis(1L))
    )
    assertEquals(
      rule.fire(reminderRef, instanceOf(openReminder)).map(_._1),
      Some(deadline.plusMillis(1L))
    )

  test("fire evaluates the drafts factory — the one thing desiredRunAt must never do"):
    val emittedDraft = EventDraft.EntityDeleted(EntityName("reminder"), reminderRef)
    val rule = dueRule(_.ifAlreadyPast(AlreadyPast.FireNow).emit(_ => List(emittedDraft)))
    assertEquals(
      rule.fire(reminderRef, instanceOf(openReminder)).map(_._2),
      Some(List(emittedDraft))
    )

  test("fire applies the builder's offset, so the caller can compare against scheduledFor"):
    val rule = dueRule(_.minus(1.hour).ifAlreadyPast(AlreadyPast.FireNow).emit(noDrafts))
    assertEquals(
      rule.fire(reminderRef, instanceOf(openReminder)).map(_._1),
      Some(deadline.minusSeconds(3600))
    )

  test("fire no-ops once the condition has turned false"):
    val rule = dueRule(_.onlyWhile(!_.isDone).ifAlreadyPast(AlreadyPast.FireNow).emit(noDrafts))
    assertEquals(rule.fire(reminderRef, instanceOf(openReminder.copy(isDone = true))), None)

  test("fire no-ops on an unset optional anchor and on a row that no longer decodes"):
    val snooze =
      firstRule(
        TemporalRule
          .at[Reminder](_.snoozedUntil, "snooze")
          .ifAlreadyPast(AlreadyPast.FireNow)
          .emit(noDrafts)
      )
    assertEquals(snooze.fire(reminderRef, instanceOf(openReminder)), None)
    val undecodable: EntityInstance = Map("id" -> Json.fromString("r1"))
    assertEquals(snooze.fire(reminderRef, undecodable), None)

  test("fire does NOT re-apply the already-past policy — arming already decided that"):
    // The job exists only because reconcile armed it. Re-deciding here would drop a timer that
    // was legitimately armed before someone moved the anchor, and the caller already settles the
    // real question by comparing the recomputed instant against the job's scheduledFor.
    val rule = dueRule(_.ifAlreadyPast(AlreadyPast.Skip).emit(noDrafts))
    val late = instanceCreatedAt(openReminder, deadline.plusSeconds(3600))
    assertEquals(rule.desiredRunAt(reminderRef, late), None)
    assertEquals(rule.fire(reminderRef, late).map(_._1), Some(deadline))

  // ifAlreadyPast

  /** The instance a row really carries: `encodeAsMap` alone has no `_createdAt`, which the
    * projection writes. The already-past comparison is against that instant.
    */
  private def instanceCreatedAt(reminder: Reminder, createdAt: Instant): EntityInstance =
    instanceOf(reminder).updated(
      EntityRecord.CreatedAtField,
      Json.fromLong(createdAt.toEpochMilli)
    )

  test("FireNow keeps a timer whose instant had already passed when the row was created"):
    val rule = dueRule(_.ifAlreadyPast(AlreadyPast.FireNow).emit(noDrafts))
    assertEquals(
      rule.desiredRunAt(reminderRef, instanceCreatedAt(openReminder, deadline.plusSeconds(3600))),
      Some(deadline)
    )

  test("Skip arms nothing when the instant had already passed at creation"):
    // "If there is less than a day left when they book, do not send the reminder" — the clause an
    // app used to state in prose while declaring a timer that fired immediately.
    val rule = dueRule(_.ifAlreadyPast(AlreadyPast.Skip).emit(noDrafts))
    assertEquals(
      rule.desiredRunAt(reminderRef, instanceCreatedAt(openReminder, deadline.plusSeconds(1))),
      None
    )

  test("Skip arms a timer whose instant is still ahead of the row's creation"):
    val rule = dueRule(_.ifAlreadyPast(AlreadyPast.Skip).emit(noDrafts))
    assertEquals(
      rule.desiredRunAt(reminderRef, instanceCreatedAt(openReminder, deadline.minusSeconds(3600))),
      Some(deadline)
    )

  test("Skip arms a timer at the exact creation instant — the boundary is not already past"):
    val rule = dueRule(_.ifAlreadyPast(AlreadyPast.Skip).emit(noDrafts))
    assertEquals(
      rule.desiredRunAt(reminderRef, instanceCreatedAt(openReminder, deadline)),
      Some(deadline)
    )

  test("Skip applies the builder's offset before comparing, not the raw anchor"):
    // The reminder fires an hour BEFORE the deadline, so a row created 30 minutes before the
    // deadline is already too late even though the deadline itself is still ahead.
    val rule = dueRule(_.minus(1.hour).ifAlreadyPast(AlreadyPast.Skip).emit(noDrafts))
    assertEquals(
      rule.desiredRunAt(reminderRef, instanceCreatedAt(openReminder, deadline.minusSeconds(1800))),
      None
    )
    assertEquals(
      rule.desiredRunAt(reminderRef, instanceCreatedAt(openReminder, deadline.minusSeconds(7200))),
      Some(deadline.minusSeconds(3600))
    )

  test("a row with no recorded creation instant is armed — there is nothing to be late against"):
    val rule = dueRule(_.ifAlreadyPast(AlreadyPast.Skip).emit(noDrafts))
    assertEquals(
      rule.desiredRunAt(reminderRef, instanceOf(openReminder)),
      Some(deadline)
    )

  test("the policy is carried on every rule an escalation expands into"):
    val group = TemporalRule
      .at[Reminder](_.dueAt, "chase")
      .ifAlreadyPast(AlreadyPast.Skip)
      .escalate("warn" -> Step.before(1.hour)(noDrafts), "now" -> Step.atDeadline(noDrafts))
    assertEquals(group.rules.map(_.whenAlreadyPast), List(AlreadyPast.Skip, AlreadyPast.Skip))

  // ruleFor

  private val reminderDue: TemporalRuleGroup =
    TemporalRule.at[Reminder](_.dueAt, "due").ifAlreadyPast(AlreadyPast.FireNow).emit(noDrafts)

  private val reminderChase: TemporalRuleGroup =
    TemporalRule
      .at[Reminder](_.dueAt, "chase")
      .ifAlreadyPast(AlreadyPast.FireNow)
      .escalate("warn" -> Step.before(1.hour)(noDrafts), "nag" -> Step.after(1.day)(noDrafts))

  private val noteDue: TemporalRuleGroup =
    TemporalRule.at[Note](_.remindAt, "due").ifAlreadyPast(AlreadyPast.FireNow).emit { entity =>
      val _ = entity
      Nil
    }

  private val ruleSet: TemporalRuleSet[Any] =
    TemporalRules.of[Any](reminderDue, reminderChase, noteDue)

  test("ruleFor resolves the rule declared for that entity and key"):
    ruleSet.ruleFor(EntityName("reminder"), "due") match
      case None => fail("expected the reminder 'due' rule to resolve")
      case Some(rule) =>
        assertEquals(rule.key, "due")
        assertEquals(rule.entityName, EntityName("reminder"))

  test("ruleFor keys are entity-scoped: the same key on another entity is a different rule"):
    val onReminder = ruleSet.ruleFor(EntityName("reminder"), "due")
    val onNote = ruleSet.ruleFor(EntityName("note"), "due")
    assertEquals(onReminder.map(_.entityName), Some(EntityName("reminder")))
    assertEquals(onNote.map(_.entityName), Some(EntityName("note")))
    assertEquals(onReminder.map(_.key), onNote.map(_.key))

  test("ruleFor resolves an escalation step by its composed '<key>/<stepKey>' name"):
    assertEquals(ruleSet.ruleFor(EntityName("reminder"), "chase/nag").map(_.key), Some("chase/nag"))

  test("ruleFor does not resolve the bare key of an escalation group"):
    assertEquals(ruleSet.ruleFor(EntityName("reminder"), "chase"), None)

  test("ruleFor returns None for an unknown key"):
    assertEquals(ruleSet.ruleFor(EntityName("reminder"), "never-declared"), None)

  test("ruleFor returns None for an entity that declares no rules"):
    assertEquals(ruleSet.ruleFor(EntityName("ghost"), "due"), None)

  test("ruleFor on an empty rule set resolves nothing"):
    assertEquals(TemporalRules.empty[Any].ruleFor(EntityName("reminder"), "due"), None)
