package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.async.*
import marcel.core.*
import marcel.entity.*
import marcel.jobs.*
import marcel.read.*
import marcel.write.*
import munit.FunSuite

class TrackedJobQuerySpec extends FunSuite:

  private val defs: Map[EntityName, EntityDef[?]] =
    Map(EntityName("trackedJob") -> summon[MarcelEntity[TrackedJob]].entityDef)

  private def env(t: Long, id: String): EventEnvelope =
    EventEnvelope(
      EventId(id),
      t = Instant.ofEpochMilli(t),
      txn = TxnId(s"txn-$id"),
      causation = None
    )

  private def request(
      id: String,
      ts: Long,
      jobType: String,
      runAt: Long,
      context: List[Ref] = Nil,
      groupKey: String = "",
      priority: Int = 0
  ): Event.JobRequested =
    Event.JobRequested(
      env(ts, s"req-$id"),
      trackedJobId = RefTo[TrackedJob](id),
      jobType = jobType,
      payload = Json.obj("id" -> Json.fromString(id)),
      context = context,
      runAt = Instant.ofEpochMilli(runAt),
      groupKey = groupKey,
      priority = priority,
      principal = JobPrincipal.unprivilegedSystem
    )

  private def project(events: List[Event]): RawDb =
    events.foldLeft(Map.empty: RawDb)((state, event) => Projection.applyEvent(state, event, defs))

  test("trackedJobs returns rows oldest-first"):
    val state = project(
      List(
        request("job-2", 200L, "B", runAt = 2000L),
        request("job-1", 100L, "A", runAt = 1000L),
        request("job-3", 300L, "A", runAt = 3000L)
      )
    )

    assertEquals(state.trackedJobs.all.map(_.id.value), List("job-1", "job-2", "job-3"))

  test("ofType, forGroup, and forEntity narrow jobs"):
    val user = Ref("user-1")
    val state = project(
      List(
        request("job-1", 100L, "Email", 1000L, context = List(user), groupKey = "user-1"),
        request("job-2", 200L, "Report", 1000L, context = List(user), groupKey = "reports"),
        request("job-3", 300L, "Email", 1000L, context = List(Ref("other")), groupKey = "other")
      )
    )

    assertEquals(state.trackedJobs.ofType("Email").all.map(_.id.value), List("job-1", "job-3"))
    assertEquals(state.trackedJobs.forGroup("user-1").all.map(_.id.value), List("job-1"))
    assertEquals(state.trackedJobs.forEntity(user).all.map(_.id.value), List("job-1", "job-2"))

  test("pending, due, succeeded, failed, and cancelled partition operational state"):
    val queued = request("queued", 100L, "Job", runAt = 1000L)
    val retrying = request("retrying", 200L, "Job", runAt = 1000L)
    val retryingFail = Event.JobFailed(
      env(250L, "retry-fail"),
      RefTo[TrackedJob]("retrying"),
      attemptNumber = 1,
      error = "timeout",
      finishedAt = Instant.ofEpochMilli(250L),
      retryAt = Some(Instant.ofEpochMilli(2000L))
    )
    val succeeded = request("succeeded", 300L, "Job", runAt = 1000L)
    val succeededAttempt = Event.JobAttempted(
      env(310L, "succeeded-attempt"),
      RefTo[TrackedJob]("succeeded"),
      1,
      None,
      Instant.ofEpochMilli(310L),
      None
    )
    val succeededDone =
      Event.JobSucceeded(
        env(320L, "succeeded-done"),
        RefTo[TrackedJob]("succeeded"),
        1,
        Instant.ofEpochMilli(320L)
      )
    val failed = request("failed", 400L, "Job", runAt = 1000L)
    val failedDone = Event.JobFailed(
      env(420L, "failed-done"),
      RefTo[TrackedJob]("failed"),
      1,
      "bad payload",
      Instant.ofEpochMilli(420L),
      retryAt = None
    )
    val cancelled = request("cancelled", 500L, "Job", runAt = 1000L)
    val cancelledDone =
      Event.JobCancelled(
        env(520L, "cancelled-done"),
        RefTo[TrackedJob]("cancelled"),
        "operator",
        Instant.ofEpochMilli(520L)
      )

    val state = project(
      List(
        queued,
        retrying,
        retryingFail,
        succeeded,
        succeededAttempt,
        succeededDone,
        failed,
        failedDone,
        cancelled,
        cancelledDone
      )
    )
    val query = state.trackedJobs

    assertEquals(query.pending.map(_.id.value), List("queued", "retrying"))
    assertEquals(query.due(now = Instant.ofEpochMilli(1500L)).map(_.id.value), List("queued"))
    assertEquals(
      query.due(now = Instant.ofEpochMilli(2500L)).map(_.id.value),
      List("queued", "retrying")
    )
    assertEquals(query.succeeded.map(_.id.value), List("succeeded"))
    assertEquals(query.failed.map(_.id.value), List("failed"))
    assertEquals(query.cancelled.map(_.id.value), List("cancelled"))

  test("pending keeps to the group, the type and the row asked for"):
    val user = Ref("user-1")
    val state = project(
      List(
        request("job-1", 100L, "Email", 1000L, context = List(user), groupKey = "daily"),
        request("job-2", 200L, "Report", 1000L, context = List(user), groupKey = "daily"),
        request("job-3", 300L, "Email", 1000L, context = List(Ref("other")), groupKey = "other"),
        request("job-4", 400L, "Email", 1000L, context = List(user), groupKey = "daily"),
        Event.JobCancelled(
          env(500L, "job-4-cancelled"),
          RefTo[TrackedJob]("job-4"),
          "operator",
          Instant.ofEpochMilli(500L)
        )
      )
    )
    def pendingIn(query: TrackedJobQuery) = query.pending.map(_.id.value)
    assertEquals(pendingIn(state.trackedJobs.forGroup("daily")), List("job-1", "job-2"))
    assertEquals(pendingIn(state.trackedJobs.forEntity(user)), List("job-1", "job-2"))
    assertEquals(pendingIn(state.trackedJobs.ofType("Email")), List("job-1", "job-3"))

  test("jobs are searched by a row first, then by group, and by type last"):
    import TrackedJobKey.*
    val criteria = List[Criterion](About(Ref("a")), InGroup("daily"), OfType("Email"))
    val searches = criteria.tails.map(_.toSet).toList
    assertEquals(searches.map(narrowest), criteria.map(Some(_)) :+ None)
    assertEquals(searches.map(narrowestPending), criteria.map(PendingAnd(_)) :+ Pending)

  test("trackedJobs also works on TypedDb"):
    val state = project(List(request("job-1", 100L, "Email", runAt = 1000L)))
    val typed = TypedDb.detached[Any](state)
    assertEquals(typed.trackedJobs.latest.map(_.id.value), Some("job-1"))

  private val temporal = BuiltInJobTypes.TemporalRuleExecution

  test("temporalJobsFor finds the temporal job whose context names the ref"):
    val subject = Ref("booking-1")
    val state = project(
      List(request("job-1", 100L, temporal, runAt = 1000L, context = List(subject)))
    )
    assertEquals(state.temporalJobsFor(Set(subject)).map(_.id.value), List("job-1"))

  test("temporalJobsFor ignores a non-temporal job even when its context matches"):
    val subject = Ref("booking-1")
    val state = project(
      List(request("job-1", 100L, "Email", runAt = 1000L, context = List(subject)))
    )
    assertEquals(state.temporalJobsFor(Set(subject)), Nil)

  test("temporalJobsFor ignores a temporal job whose context names other rows"):
    val state = project(
      List(request("job-1", 100L, temporal, runAt = 1000L, context = List(Ref("booking-2"))))
    )
    assertEquals(state.temporalJobsFor(Set(Ref("booking-1"))), Nil)

  test("temporalJobsFor ignores a temporal job with an empty context"):
    val state = project(List(request("job-1", 100L, temporal, runAt = 1000L)))
    assertEquals(state.temporalJobsFor(Set(Ref("booking-1"))), Nil)

  test("an empty ref set matches nothing, not everything"):
    val state = project(
      List(request("job-1", 100L, temporal, runAt = 1000L, context = List(Ref("booking-1"))))
    )
    assertEquals(state.temporalJobsFor(Set.empty), Nil)

  test("a job is returned once even when several of its context refs are requested"):
    val first = Ref("booking-1")
    val second = Ref("booking-2")
    val state = project(
      List(request("job-1", 100L, temporal, runAt = 1000L, context = List(first, second)))
    )
    assertEquals(state.temporalJobsFor(Set(first, second)).map(_.id.value), List("job-1"))

  test("temporalJobsFor collects every matching job across the requested refs"):
    val first = Ref("booking-1")
    val second = Ref("booking-2")
    val state = project(
      List(
        request("job-1", 100L, temporal, runAt = 1000L, context = List(first)),
        request("job-2", 200L, temporal, runAt = 2000L, context = List(second)),
        request("job-3", 300L, temporal, runAt = 3000L, context = List(Ref("booking-9")))
      )
    )
    assertEquals(
      state.temporalJobsFor(Set(first, second)).map(_.id.value).toSet,
      Set("job-1", "job-2")
    )

  test("temporalJobsFor on a state with no trackedJob rows is empty"):
    assertEquals(
      Map.empty[EntityName, Map[Ref, EntityInstance]].temporalJobsFor(Set(Ref("x"))),
      Nil
    )
