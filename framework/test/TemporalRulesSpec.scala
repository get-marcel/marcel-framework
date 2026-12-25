package marcel.test

import marcel.effects.CommandPortRegistry
import cats.effect.IO
import marcel.async.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.jobs.{
  JobCtx,
  JobError,
  JobWorker,
  TemporalRuleExecution,
  TemporalRuleExecutionJobHandler
}
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import java.time.Instant
import java.util.concurrent.atomic.AtomicBoolean
import scala.concurrent.duration.*

/** Covers declarative temporal rules:
  *   - pure `desired`/`diff` (satisfied set, cancellable set, condition gate, Option field);
  *   - per-commit reconcile (create schedules, move deadline cancel+reschedule, delete/cascade
  *     cancel, escalation chain disarmed by a closing commit);
  *   - replay never double-fires; a stale Attempting job fires as a no-op;
  *   - boot reconcile is idempotent.
  */
class TemporalRulesSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 30.seconds

  enum TaskStatus derives EnumCodec:
    case Open
    case Done

  case class Project(
      id: RefTo[Project],
      createdAt: Instant,
      updatedAt: Instant,
      name: String
  ) extends Entity[Project] derives MarcelCodec, MarcelEntity
  object Project extends MarcelEntityCompanion[Project]

  @onDelete("projectId", OnDeleteRule.Cascade)
  case class Task(
      id: RefTo[Task],
      createdAt: Instant,
      updatedAt: Instant,
      projectId: RefTo[Project],
      dueAt: Instant,
      status: TaskStatus
  ) extends Entity[Task] derives MarcelCodec, MarcelEntity:
    def project(using db: TypedDb[Any]): Option[Project] = projectId.resolve
  object Task extends MarcelEntityCompanion[Task]

  enum TicketStatus derives EnumCodec:
    case Open
    case Closed

  case class Ticket(
      id: RefTo[Ticket],
      createdAt: Instant,
      updatedAt: Instant,
      title: String,
      slaDeadline: Instant,
      status: TicketStatus
  ) extends Entity[Ticket] derives MarcelCodec, MarcelEntity
  object Ticket extends MarcelEntityCompanion[Ticket]

  case class Sub(
      id: RefTo[Sub],
      createdAt: Instant,
      updatedAt: Instant,
      renewAt: Option[Instant]
  ) extends Entity[Sub] derives MarcelCodec, MarcelEntity
  object Sub extends MarcelEntityCompanion[Sub]

  case class Notification(
      id: RefTo[Notification],
      createdAt: Instant,
      updatedAt: Instant,
      label: String
  ) extends Entity[Notification] derives MarcelCodec, MarcelEntity
  object Notification extends MarcelEntityCompanion[Notification]

  case class NewNotification(label: String) derives io.circe.Codec.AsObject

  // Raw create drafts: `Instant` fields must be epoch-ms (JSON number) to match FieldDef.DateTime;
  // the `.create(NewX)` sugar with a `Codec.AsObject` input would encode `Instant` as an ISO string.
  private def taskDraft(projectId: RefTo[Project], dueMs: Long, status: String): EventDraft =
    EventDraft.EntityCreated(
      EntityName("task"),
      Map(
        "projectId" -> io.circe.Json.fromString(projectId.value),
        "dueAt" -> io.circe.Json.fromLong(dueMs),
        "status" -> io.circe.Json.fromString(status)
      )
    )

  private def ticketDraft(slaMs: Long, status: String): EventDraft =
    EventDraft.EntityCreated(
      EntityName("ticket"),
      Map(
        "title" -> io.circe.Json.fromString("T"),
        "slaDeadline" -> io.circe.Json.fromLong(slaMs),
        "status" -> io.circe.Json.fromString(status)
      )
    )

  private val dueReminder =
    TemporalRule
      .at[Task](_.dueAt, key = "due-reminder")
      .minus(24.hours)
      .onlyWhile(_.status == TaskStatus.Open)
      .withSystemWriteScope(AsyncWriteScope.ofEntities(EntityName("notification")))
      .ifAlreadyPast(AlreadyPast.FireNow)
      .emit(t => List(Notification.create(NewNotification(s"due:${t.id.value}")).draft))

  private val slaEscalation =
    TemporalRule
      .at[Ticket](_.slaDeadline, key = "sla")
      .onlyWhile(_.status != TicketStatus.Closed)
      .withSystemWriteScope(AsyncWriteScope.ofEntities(EntityName("notification")))
      .ifAlreadyPast(AlreadyPast.FireNow)
      .escalate(
        "warn" -> Step.before(30.minutes)(t =>
          List(Notification.create(NewNotification(s"warn:${t.id.value}")).draft)
        ),
        "breach" -> Step.atDeadline(t =>
          List(Notification.create(NewNotification(s"breach:${t.id.value}")).draft)
        ),
        "manager" -> Step.after(2.hours)(t =>
          List(Notification.create(NewNotification(s"mgr:${t.id.value}")).draft)
        )
      )

  private val renewRule =
    TemporalRule
      .at[Sub](_.renewAt, key = "renew")
      .withSystemWriteScope(AsyncWriteScope.ofEntities(EntityName("notification")))
      .ifAlreadyPast(AlreadyPast.FireNow)
      .emit(s => List(Notification.create(NewNotification(s"renew:${s.id.value}")).draft))

  private val allRules: TemporalRuleSet[Any] =
    TemporalRules.of[Any](dueReminder, slaEscalation, renewRule)

  private val entities: List[EntityDef[?]] = List(
    summon[EntityDef[Project]],
    summon[EntityDef[Task]],
    summon[EntityDef[Ticket]],
    summon[EntityDef[Sub]],
    summon[EntityDef[Notification]]
  )

  private def freshOpts: IO[RuntimeOptions[Unit, Unit, Unit]] =
    IO(JFiles.createTempFile("temporal-rules-spec-", ".db")).map { p =>
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = p,
        entities = entities,
        ports = (),
        temporalRules = allRules
      )
    }

  private def temporalJobs(db: RawDb): List[TrackedJob] =
    db.trackedJobs.ofType(BuiltInJobTypes.TemporalRuleExecution).all

  // The runtime starts its own JobWorker (which includes the temporal handler), so due timers fire
  // on their own — poll until the expected notifications land instead of firing a worker by hand.
  private def waitForNotifications(rt: Runtime[IO, ?, ?, Unit], n: Int): IO[Unit] =
    def loop(remaining: Int): IO[Unit] =
      rt.state.flatMap { db =>
        if db.getOrElse(EntityName("notification"), Map.empty).size >= n then IO.unit
        else if remaining <= 0 then
          IO.raiseError(new RuntimeException(s"timed out waiting for $n notification(s)"))
        else IO.sleep(20.millis) *> loop(remaining - 1)
      }
    loop(150)

  // Encode a fully-formed entity row into the RawDb shape the projection produces.
  private def encodeRow[A](value: A)(using ed: EntityDef[A]): Map[String, io.circe.Json] =
    encodeAsMap(value)(using ed.encoder)

  private def rawWith(entity: EntityName, rows: (String, Map[String, io.circe.Json])*): RawDb =
    Map(entity -> rows.map((r, m) => Ref(r) -> m).toMap)

  private def jobFrom(d: TemporalRules.DesiredTimer, status: JobStatus): TrackedJob =
    TrackedJob(
      id = RefTo[TrackedJob](s"job-${d.groupKey}-${d.runAt}"),
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      jobType = BuiltInJobTypes.TemporalRuleExecution,
      payload = io.circe.Json.Null,
      context = List(d.ref),
      runAt = d.runAt,
      groupKey = d.groupKey,
      priority = 0,
      status = status,
      attempts = Nil,
      principalKind = JobPrincipalKind.System,
      principalActorId = None,
      principalSystemScope = d.systemWriteScope
    )

  private val openTaskDb: RawDb =
    rawWith(
      EntityName("task"),
      "t1" -> encodeRow(
        Task(
          RefTo("t1"),
          Instant.EPOCH,
          Instant.EPOCH,
          RefTo("p1"),
          Instant.ofEpochMilli(1_000_000_000L),
          TaskStatus.Open
        )
      )
    )

  test("desired: an Open task with dueAt yields exactly one timer at dueAt - 24h") {
    val timers = TemporalRules.desired(allRules, openTaskDb, None)
    assertEquals(timers.size, 1)
    val d = timers.head
    assertEquals(d.ruleKey, "due-reminder")
    assertEquals(d.entity, EntityName("task"))
    assertEquals(d.runAt, Instant.ofEpochMilli(1_000_000_000L - 24L * 3600L * 1000L))

    assertEquals(d.groupKey, TemporalRules.groupKey(EntityName("task"), "t1", "due-reminder"))
    assertEquals(
      jobFrom(d, JobStatus.Queued).principalSystemScope,
      AsyncWriteScope.ofEntities(EntityName("notification"))
    )
  }

  test("diff: Queued / Succeeded / Failed at the same identity satisfy — nothing to schedule") {
    val d = TemporalRules.desired(allRules, openTaskDb, None).head
    for status <- List(
        JobStatus.Queued,
        JobStatus.Succeeded(Instant.ofEpochMilli(5L)),
        JobStatus.Failed("boom", Instant.ofEpochMilli(5L))
      )
    do
      val (toSchedule, toCancel) = TemporalRules.diff(List(d), List(jobFrom(d, status)))
      assertEquals(toSchedule, Nil, s"status $status should satisfy")
      assertEquals(toCancel, Nil, s"status $status is not cancellable while desired")
  }

  test("diff: Cancelled does NOT satisfy — the timer is scheduled afresh") {
    val d = TemporalRules.desired(allRules, openTaskDb, None).head
    val (toSchedule, toCancel) =
      TemporalRules.diff(
        List(d),
        List(jobFrom(d, JobStatus.Cancelled("x", Instant.ofEpochMilli(1L))))
      )
    assertEquals(toSchedule, List(d))
    assertEquals(toCancel, Nil)
  }

  test("desired: chained onlyWhile predicates compose with AND") {
    val chained = TemporalRules.of[Any](
      TemporalRule
        .at[Task](_.dueAt, key = "chained")
        .onlyWhile(_.status == TaskStatus.Open)
        .onlyWhile(_.id.value == "t2") // second predicate must not discard the first
        .ifAlreadyPast(AlreadyPast.FireNow)
        .emit(t => List(Notification.create(NewNotification(s"chained:${t.id.value}")).draft))
    )
    // t1 is Open but id != t2 → the second predicate rejects it.
    assertEquals(TemporalRules.desired(chained, openTaskDb, None), Nil)
    // A Done t2 fails the FIRST predicate even though the second matches.
    val doneT2 = rawWith(
      EntityName("task"),
      "t2" -> encodeRow(
        Task(
          RefTo("t2"),
          Instant.EPOCH,
          Instant.EPOCH,
          RefTo("p1"),
          Instant.ofEpochMilli(1_000_000_000L),
          TaskStatus.Done
        )
      )
    )
    assertEquals(TemporalRules.desired(chained, doneT2, None), Nil)
    // An Open t2 passes both.
    val openT2 = rawWith(
      EntityName("task"),
      "t2" -> encodeRow(
        Task(
          RefTo("t2"),
          Instant.EPOCH,
          Instant.EPOCH,
          RefTo("p1"),
          Instant.ofEpochMilli(1_000_000_000L),
          TaskStatus.Open
        )
      )
    )
    assertEquals(TemporalRules.desired(chained, openT2, None).map(_.ruleKey), List("chained"))
  }

  test("desired: an Option time field that is None yields no timer") {
    val db = rawWith(
      EntityName("sub"),
      "s1" -> encodeRow(Sub(RefTo("s1"), Instant.EPOCH, Instant.EPOCH, renewAt = None))
    )
    assertEquals(TemporalRules.desired(allRules, db, None), Nil)
  }

  test("diff: condition now false → the Queued timer lands in toCancel") {
    val d = TemporalRules.desired(allRules, openTaskDb, None).head
    // The row moved to Done: no timer desired, but a Queued job still exists.
    val (toSchedule, toCancel) = TemporalRules.diff(Nil, List(jobFrom(d, JobStatus.Queued)))
    assertEquals(toSchedule, Nil)
    assertEquals(toCancel.map(_.groupKey), List(d.groupKey))
  }

  test("diff: an Attempting job is never cancelled even when no longer desired") {
    val d = TemporalRules.desired(allRules, openTaskDb, None).head
    val (_, toCancel) =
      TemporalRules.diff(Nil, List(jobFrom(d, JobStatus.Attempting(None, None))))
    assertEquals(toCancel, Nil)
  }

  private def createProject(rt: Runtime[IO, ?, ?, Unit]): IO[RefTo[Project]] =
    rt.appendBatch(
      List(
        EventDraft.EntityCreated(
          EntityName("project"),
          Map("name" -> io.circe.Json.fromString("P"))
        )
      )
    ) *>
      rt.state.map(db => TypedDb.detached[Any](db).view[Project].all.head.id)

  test(
    "create schedules; moving dueAt cancels the old timer and schedules a new one in one commit"
  ) {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { rt =>
        for
          projectId <- createProject(rt)
          _ <- rt.appendBatch(
            List(
              taskDraft(projectId, 2_000_000_000_000L, "Open")
            )
          )
          afterCreate <- rt.state
          task = TypedDb.detached[Any](afterCreate).view[Task].all.head
          jobs0 = temporalJobs(afterCreate)
          _ <- rt.appendBatch(
            List(task.update(_.copy(dueAt = Instant.ofEpochMilli(2_100_000_000_000L))).draft)
          )
          afterMove <- rt.state
        yield
          assertEquals(jobs0.size, 1, "create schedules one timer")
          assertEquals(
            jobs0.head.runAt,
            Instant.ofEpochMilli(2_000_000_000_000L - 24L * 3600L * 1000L)
          )

          val jobs1 = temporalJobs(afterMove)
          val active = jobs1.filter(j =>
            j.status match
              case JobStatus.Queued => true
              case _ => false
          )
          assertEquals(active.size, 1, "exactly one active timer after the move")
          assertEquals(
            active.head.runAt,
            Instant.ofEpochMilli(2_100_000_000_000L - 24L * 3600L * 1000L)
          )

          val cancelled = jobs1.count(j =>
            j.status match
              case _: JobStatus.Cancelled => true
              case _ => false
          )
          assertEquals(cancelled, 1, "the stale timer was cancelled")
      }
    yield ()
  }

  test("deleting the task cancels its timer in the same commit") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { rt =>
        for
          projectId <- createProject(rt)
          _ <- rt.appendBatch(
            List(
              taskDraft(projectId, 2_000_000_000_000L, "Open")
            )
          )
          afterCreate <- rt.state
          task = TypedDb.detached[Any](afterCreate).view[Task].all.head
          _ <- rt.appendBatch(List(EventDraft.deleteEntity[Task](task.id)))
          afterDelete <- rt.state
        yield
          val active = temporalJobs(afterDelete).count(j =>
            j.status match
              case JobStatus.Queued => true
              case _ => false
          )
          assertEquals(active, 0, "no active timer after delete")
          assertEquals(
            temporalJobs(afterDelete).count(_.status.isInstanceOf[JobStatus.Cancelled]),
            1
          )
      }
    yield ()
  }

  test("cascade-deleting the project cancels the task timer") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { rt =>
        for
          projectId <- createProject(rt)
          _ <- rt.appendBatch(
            List(
              taskDraft(projectId, 2_000_000_000_000L, "Open")
            )
          )
          _ <- rt.appendBatch(List(EventDraft.deleteEntity[Project](projectId)))
          afterCascade <- rt.state
        yield
          assertEquals(
            afterCascade.getOrElse(EntityName("task"), Map.empty).size,
            0,
            "task cascaded"
          )
          val active = temporalJobs(afterCascade).count(j =>
            j.status match
              case JobStatus.Queued => true
              case _ => false
          )
          assertEquals(active, 0, "cascade cancelled the timer")
      }
    yield ()
  }

  test("escalation: closing the ticket disarms every remaining step in one commit") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { rt =>
        for
          _ <- rt.appendBatch(
            List(
              ticketDraft(2_000_000_000_000L, "Open")
            )
          )
          afterCreate <- rt.state
          ticket = TypedDb.detached[Any](afterCreate).view[Ticket].all.head
          jobs0 = temporalJobs(afterCreate)
          _ <- rt.appendBatch(List(ticket.update(_.copy(status = TicketStatus.Closed)).draft))
          afterClose <- rt.state
        yield
          assertEquals(jobs0.size, 3, "escalate expands into three timers")
          val active = temporalJobs(afterClose).count(j =>
            j.status match
              case JobStatus.Queued => true
              case _ => false
          )
          assertEquals(active, 0, "closing disarmed all three")
          assertEquals(
            temporalJobs(afterClose).count(_.status.isInstanceOf[JobStatus.Cancelled]),
            3
          )
      }
    yield ()
  }

  test(
    "fire then replay: the reminder fires once and a Succeeded timer is not rescheduled on reboot"
  ) {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { rt =>
        for
          projectId <- createProject(rt)
          // dueAt in the past → the reminder instant is already due → the runtime's own worker fires it.
          _ <- rt.appendBatch(List(taskDraft(projectId, 1_600_000_000_000L, "Open")))
          _ <- waitForNotifications(rt, 1)
          db <- rt.state
        yield
          assertEquals(temporalJobs(db).count(_.status.isInstanceOf[JobStatus.Succeeded]), 1)
          assertEquals(
            db.getOrElse(EntityName("notification"), Map.empty).size,
            1,
            "the reminder fired exactly once"
          )
      }
      // Reboot on the same db: replay + boot reconcile must not reschedule or re-fire.
      eventsBefore <- EventStore.readAll(opts.dbPath)
      _ <- Runtime.create(opts).use { rt =>
        // Give the runtime's worker a beat to (not) re-fire before asserting.
        IO.sleep(150.millis) *> rt.state.map { db =>
          assertEquals(temporalJobs(db).count(_.status.isInstanceOf[JobStatus.Succeeded]), 1)
          assertEquals(
            temporalJobs(db).count(j =>
              j.status match
                case JobStatus.Queued => true
                case _ => false
            ),
            0,
            "Succeeded satisfies the desired timer — no reschedule"
          )
          assertEquals(
            db.getOrElse(EntityName("notification"), Map.empty).size,
            1,
            "no double-fire on replay"
          )
        }
      }
      eventsAfter <- EventStore.readAll(opts.dbPath)
    yield assertEquals(
      eventsAfter.count(_.isInstanceOf[Event.JobRequested]),
      eventsBefore.count(_.isInstanceOf[Event.JobRequested]),
      "boot reconcile appended no new JobRequested"
    )
  }

  test(
    "fire-time re-validation: no-op when the deadline moved or the row is gone (stale-Attempting guarantee)"
  ) {
    val handler = new TemporalRuleExecutionJobHandler(allRules)
    val ctx = JobCtx(
      RefTo[TrackedJob]("job-1"),
      attemptNumber = 1,
      startedAt = Instant.EPOCH,
      principal = JobPrincipal.unprivilegedSystem,
      idempotencyKey = "job-1"
    )
    val dueMs = 2_000_000_000_000L
    val scheduledFor = Instant.ofEpochMilli(dueMs - 24L * 3600L * 1000L)

    // The re-validation lives in succeededDrafts (evaluated against the freshest state right
    // before the success append), so that's what this exercises.
    def fire(db: RawDb, payload: TemporalRuleExecution): Either[JobError, List[EventDraft]] =
      given TypedDb[Any] = TypedDb.detached[Any](db)
      Right(handler.succeededDrafts(payload, ctx, finishedAt = Instant.EPOCH))

    val openDb: RawDb = rawWith(
      EntityName("task"),
      "t1" -> encodeRow(
        Task(
          RefTo("t1"),
          Instant.EPOCH,
          Instant.EPOCH,
          RefTo("p1"),
          Instant.ofEpochMilli(dueMs),
          TaskStatus.Open
        )
      )
    )
    val doneDb: RawDb = rawWith(
      EntityName("task"),
      "t1" -> encodeRow(
        Task(
          RefTo("t1"),
          Instant.EPOCH,
          Instant.EPOCH,
          RefTo("p1"),
          Instant.ofEpochMilli(dueMs),
          TaskStatus.Done
        )
      )
    )

    // scheduledFor matches the recomputed instant → fires (one draft).
    assertEquals(
      fire(openDb, TemporalRuleExecution("task", Ref("t1"), "due-reminder", scheduledFor))
        .map(_.size),
      Right(1)
    )
    // The deadline moved after this timer was scheduled → no-op.
    assertEquals(
      fire(
        openDb,
        TemporalRuleExecution("task", Ref("t1"), "due-reminder", scheduledFor.plusMillis(1L))
      ),
      Right(Nil)
    )
    // The row is gone → no-op.
    assertEquals(
      fire(openDb, TemporalRuleExecution("task", Ref("gone"), "due-reminder", scheduledFor)),
      Right(Nil)
    )
    // The condition turned false (Done) → no-op even though scheduledFor matches.
    assertEquals(
      fire(doneDb, TemporalRuleExecution("task", Ref("t1"), "due-reminder", scheduledFor)),
      Right(Nil)
    )
    // The rule was removed from the declaration after scheduling → no-op.
    assertEquals(
      fire(openDb, TemporalRuleExecution("task", Ref("t1"), "no-such-rule", scheduledFor)),
      Right(Nil)
    )
  }

  test("writer-locked read fence rejects a temporal draft disarmed after succeededDrafts"):
    val dueMs = 2_000_000_000_000L
    val scheduledFor = Instant.ofEpochMilli(dueMs - 24L * 3600L * 1000L)
    for
      base <- freshOpts
      opts = base.copy(startJobWorker = false)
      _ <- Runtime.create(opts).use { rt =>
        val mutateOnce = new AtomicBoolean(true)
        for
          projectId <- createProject(rt)
          _ <- rt.appendBatch(List(taskDraft(projectId, dueMs, "Open")))
          before <- rt.state
          task = TypedDb.detached[Any](before).view[Task].all.head
          queued = temporalJobs(before).find(_.runAt == scheduledFor).get
          handler = new TemporalRuleExecutionJobHandler(allRules)
          worker = new JobWorker[Unit](
            rt,
            Map(BuiltInJobTypes.TemporalRuleExecution -> handler),
            ports = (),
            workerId = "temporal-read-fence",
            clock = IO.pure(scheduledFor),
            hooks = JobWorker.Hooks.noop.copy(
              beforeOutcomeAppend = IO.defer {
                if mutateOnce.compareAndSet(true, false) then
                  rt.append(task.update(_.copy(status = TaskStatus.Done)).draft).void
                else IO.unit
              }
            )
          )
          first <- worker.tick
          afterConflict <- rt.state
          conflicted = temporalJobs(afterConflict).find(_.id == queued.id).get
          second <- worker.tick
          afterRetry <- rt.state
          settled = temporalJobs(afterRetry).find(_.id == queued.id).get
          events <- EventStore.readAll(opts.dbPath)
        yield
          assertEquals(first, Some(queued.id))
          assert(conflicted.status.isInstanceOf[JobStatus.Retrying], conflicted.status.toString)
          assertEquals(
            afterConflict.getOrElse(EntityName("notification"), Map.empty).size,
            0,
            "the stale reminder must not commit"
          )
          assertEquals(second, Some(queued.id))
          assert(settled.status.isInstanceOf[JobStatus.Succeeded], settled.status.toString)
          assertEquals(afterRetry.getOrElse(EntityName("notification"), Map.empty).size, 0)
          assertEquals(events.count(_.isInstanceOf[Event.JobAttempted]), 2)
          assertEquals(events.count(_.isInstanceOf[Event.JobFailed]), 1)
      }
      _ <- Runtime.create(opts).use { rt =>
        rt.state.map { replayed =>
          assertEquals(replayed.getOrElse(EntityName("notification"), Map.empty).size, 0)
          assert(
            temporalJobs(replayed).exists(job => job.status.isInstanceOf[JobStatus.Succeeded])
          )
        }
      }
    yield ()

  test("stale Attempting job is left armed by reconcile while a fresh timer is scheduled") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { rt =>
        for
          projectId <- createProject(rt)
          // Future dueAt so the runtime worker does NOT auto-fire it before we take the lease.
          _ <- rt.appendBatch(List(taskDraft(projectId, 2_000_000_000_000L, "Open")))
          afterCreate <- rt.state
          task = TypedDb.detached[Any](afterCreate).view[Task].all.head
          queued = temporalJobs(afterCreate).head
          // Move the job into Attempting (a lease is taken) by hand.
          _ <- rt.appendInternal(
            List(env =>
              Event.JobAttempted(
                env,
                queued.id,
                attemptNumber = 1,
                workerId = Some("test-worker"),
                startedAt = Instant.ofEpochMilli(1L),
                leaseUntil = Some(Instant.ofEpochMilli(9_999_999_999_999L))
              )
            ),
            principal = JobPrincipal.unprivilegedSystem
          )
          // The deadline moves — reconcile must schedule a fresh timer and NOT cancel the Attempting one.
          _ <- rt.appendBatch(
            List(task.update(_.copy(dueAt = Instant.ofEpochMilli(2_100_000_000_000L))).draft)
          )
          db <- rt.state
        yield
          val jobs = temporalJobs(db)
          assert(
            jobs.exists(j =>
              (j.status match
                case _: JobStatus.Attempting => true
                case _ => false
              ) && j.runAt == Instant.ofEpochMilli(2_000_000_000_000L - 24L * 3600L * 1000L)
            ),
            "the Attempting timer is never cancelled by reconcile"
          )
          assert(
            jobs.exists(j =>
              (j.status match
                case JobStatus.Queued => true
                case _ => false
              ) && j.runAt == Instant.ofEpochMilli(2_100_000_000_000L - 24L * 3600L * 1000L)
            ),
            "a fresh timer covers the new instant"
          )
      }
    yield ()
  }

  test("a sub-millisecond deadline fires, and a reboot reconciles it without rescheduling") {
    val subMillisecondRules = TemporalRules.of[Any](
      TemporalRule
        .at[Task](_.dueAt.plusNanos(1L), key = "sub-millisecond")
        .withSystemWriteScope(AsyncWriteScope.ofEntities(EntityName("notification")))
        .ifAlreadyPast(AlreadyPast.FireNow)
        .emit(t => List(Notification.create(NewNotification(s"due:${t.id.value}")).draft))
    )
    def temporalRequests(opts: RuntimeOptions[Unit, Unit, Unit]): IO[Int] =
      EventStore
        .readAll(opts.dbPath)
        .map(_.count {
          case requested: Event.JobRequested =>
            requested.jobType == BuiltInJobTypes.TemporalRuleExecution
          case _ => false
        })
    for
      opts <- freshOpts.map(_.copy(temporalRules = subMillisecondRules))
      _ <- Runtime.create(opts).use { rt =>
        createProject(rt).flatMap(projectId =>
          rt.appendBatch(List(taskDraft(projectId, 1_600_000_000_000L, "Open")))
        ) *> waitForNotifications(rt, 1)
      }
      requestedBeforeReboot <- temporalRequests(opts)
      _ <- Runtime.create(opts).use(_ => IO.unit)
      requestedAfterReboot <- temporalRequests(opts)
    yield
      assertEquals(requestedBeforeReboot, 1)
      assertEquals(requestedAfterReboot, 1)
  }

  test("boot reconcile is idempotent: a second no-change boot appends nothing") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { rt =>
        for
          projectId <- createProject(rt)
          _ <- rt.appendBatch(
            List(
              taskDraft(projectId, 2_000_000_000_000L, "Open")
            )
          )
        yield ()
      }
      _ <- Runtime.create(opts).use(_ => IO.unit) // first reboot
      eventsAfterFirstReboot <- EventStore.readAll(opts.dbPath)
      _ <- Runtime.create(opts).use(_ => IO.unit) // second reboot
      eventsAfterSecondReboot <- EventStore.readAll(opts.dbPath)
    yield assertEquals(
      eventsAfterSecondReboot.size,
      eventsAfterFirstReboot.size,
      "the second no-change boot must append nothing"
    )
  }
