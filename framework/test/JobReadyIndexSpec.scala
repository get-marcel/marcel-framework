package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.async.*
import marcel.core.*
import marcel.jobs.*
import marcel.jobs.JobReadyIndex
import munit.FunSuite

class JobReadyIndexSpec extends FunSuite:

  private def job(
      id: String,
      status: JobStatus,
      runAt: Long,
      priority: Int = 0,
      updatedAt: Instant = Instant.ofEpochMilli(1L),
      groupKey: String = ""
  ): TrackedJob =
    TrackedJob(
      id = RefTo[TrackedJob](id),
      createdAt = Instant.ofEpochMilli(1L),
      updatedAt = updatedAt,
      jobType = "ReportJob",
      payload = Json.obj(),
      context = Nil,
      runAt = Instant.ofEpochMilli(runAt),
      groupKey = groupKey,
      priority = priority,
      status = status,
      attempts = Nil,
      principalKind = JobPrincipalKind.System,
      principalActorId = None,
      principalSystemScope = AsyncWriteScope.none
    )

  private def raw(rows: TrackedJob*): RawDb =
    Map(
      EntityName("trackedJob") -> rows
        .map(row => row.id.toRef -> TrackedJobCodec.encodeAsMap(row))
        .toMap
    )

  private def env(id: String): EventEnvelope =
    EventEnvelope(EventId(id), t = Instant.ofEpochMilli(1L), txn = TxnId(s"txn-$id"))

  test("ready order is priority descending, then original runAt and updatedAt"):
    val low = job("low", JobStatus.Queued, runAt = 1L, priority = 1)
    val highLater = job(
      "high-later",
      JobStatus.Queued,
      runAt = 20L,
      priority = 9,
      updatedAt = Instant.ofEpochMilli(3L)
    )
    val highEarlier =
      job(
        "high-earlier",
        JobStatus.Queued,
        runAt = 10L,
        priority = 9,
        updatedAt = Instant.ofEpochMilli(2L)
      )
    val state = JobReadyIndex.fromActiveSnapshot(
      Map(low.id -> low, highLater.id -> highLater, highEarlier.id -> highEarlier),
      EventId("001"),
      Set("ReportJob"),
      bootRowsDecoded = 3L
    )
    val (promoted, first) = state.select(now = Instant.ofEpochMilli(100L))
    assertEquals(first.map(_.id.value), Some("high-earlier"))

    val terminal = highEarlier.copy(
      status = JobStatus.Succeeded(Instant.ofEpochMilli(100L)),
      updatedAt = Instant.ofEpochMilli(100L)
    )
    val succeeded = Event.JobSucceeded(
      env("002"),
      highEarlier.id,
      attemptNumber = 1,
      finishedAt = Instant.ofEpochMilli(100L)
    )
    val afterFirst = promoted
      .applyCommit(
        Commit(
          events = List(succeeded),
          before = raw(low, highLater, highEarlier),
          after = raw(low, highLater, terminal),
          baseCursor = EventId("001"),
          cursor = EventId("002")
        ),
        handledTypes = Set("ReportJob")
      )
      .toOption
      .get
    val (_, second) = afterFirst.select(now = Instant.ofEpochMilli(100L))
    assertEquals(second.map(_.id.value), Some("high-later"))

  test("far-future work uses one indexed deadline and is not selected early"):
    val future = job("future", JobStatus.Queued, runAt = 9_000_000L, priority = 100)
    val state = JobReadyIndex.fromActiveSnapshot(
      Map(future.id -> future),
      EventId("001"),
      Set("ReportJob"),
      bootRowsDecoded = 1L
    )
    assertEquals(state.nextDueAt, Some(Instant.ofEpochMilli(9_000_000L)))

    val (before, selectedBefore) = state.select(Instant.ofEpochMilli(8_999_999L))
    assertEquals(selectedBefore, None)
    val (_, selectedAt) = before.select(Instant.ofEpochMilli(9_000_000L))
    assertEquals(selectedAt.map(_.id.value), Some("future"))

  test("legacy snapshot cursor chains to a UUID cursor without lexical ordering"):
    val queued = job("legacy-next", JobStatus.Queued, runAt = 1L)
    val requested = Event.JobRequested(
      env("019f-next"),
      queued.id,
      queued.jobType,
      queued.payload,
      Nil,
      queued.runAt,
      "",
      0,
      JobPrincipal.unprivilegedSystem
    )
    val initial = JobReadyIndex.fromActiveSnapshot(
      Map.empty,
      EventId("ev-legacy-cursor"),
      Set("ReportJob"),
      bootRowsDecoded = 0L
    )
    val next = initial
      .applyCommit(
        Commit(
          List(requested),
          Map.empty,
          raw(queued),
          EventId("ev-legacy-cursor"),
          EventId("019f-next")
        ),
        Set("ReportJob")
      )
      .toOption
      .get
    assertEquals(next.select(Instant.ofEpochMilli(1L))._2.map(_.id), Some(queued.id))

  test("snapshot overlap ignores multiple queued commits until the exact floor"):
    val first = job("overlap-first", JobStatus.Queued, runAt = 1L)
    val second = job("overlap-second", JobStatus.Queued, runAt = 1L)
    val third = job("overlap-third", JobStatus.Queued, runAt = 1L)
    def requested(row: TrackedJob, id: String): Event.JobRequested =
      Event.JobRequested(
        env(id),
        row.id,
        row.jobType,
        row.payload,
        Nil,
        row.runAt,
        "",
        0,
        JobPrincipal.unprivilegedSystem
      )
    val firstCommit = Commit(
      List(requested(first, "stream-1")),
      Map.empty,
      raw(first),
      EventId("legacy-base"),
      EventId("stream-1")
    )
    val floorCommit = Commit(
      List(requested(second, "stream-2")),
      raw(first),
      raw(first, second),
      EventId("stream-1"),
      EventId("stream-2")
    )
    val afterFloor = Commit(
      List(requested(third, "stream-3")),
      raw(first, second),
      raw(first, second, third),
      EventId("stream-2"),
      EventId("stream-3")
    )
    val snapshot = JobReadyIndex.fromActiveSnapshot(
      Map(first.id -> first, second.id -> second),
      EventId("stream-2"),
      Set("ReportJob"),
      bootRowsDecoded = 2L
    )
    val beforeFloor = snapshot.applyCommit(firstCommit, Set("ReportJob")).toOption.get
    assertEquals(beforeFloor.pendingSize, 2)
    val caughtUp = beforeFloor.applyCommit(floorCommit, Set("ReportJob")).toOption.get
    assertEquals(caughtUp.pendingSize, 2)
    val advanced = caughtUp.applyCommit(afterFloor, Set("ReportJob")).toOption.get
    assertEquals(advanced.pendingSize, 3)

  test("selection skips reserved groups without disturbing eligible priority order"):
    val blocked = job("blocked", JobStatus.Queued, 1L, priority = 100, groupKey = "account-1")
    val eligibleLow =
      job("eligible-low", JobStatus.Queued, 1L, priority = 1, groupKey = "account-2")
    val eligibleHigh =
      job("eligible-high", JobStatus.Queued, 1L, priority = 5, groupKey = "account-3")
    val state = JobReadyIndex.fromActiveSnapshot(
      Map(blocked.id -> blocked, eligibleLow.id -> eligibleLow, eligibleHigh.id -> eligibleHigh),
      EventId("001"),
      Set("ReportJob"),
      bootRowsDecoded = 3L
    )

    val (_, selected) =
      state.select(now = Instant.ofEpochMilli(10L), blockedGroups = Set("account-1"))
    assertEquals(selected.map(_.id.value), Some("eligible-high"))

  test("lease renewal moves the indexed recovery deadline"):
    val attempting = job(
      "renewing",
      JobStatus.Attempting(Some("worker-a"), Some(Instant.ofEpochMilli(200L))),
      runAt = 1L,
      groupKey = "account"
    )
    val renewed = attempting.copy(
      updatedAt = Instant.ofEpochMilli(150L),
      status = JobStatus.Attempting(Some("worker-a"), Some(Instant.ofEpochMilli(300L)))
    )
    val state = JobReadyIndex.fromActiveSnapshot(
      Map(attempting.id -> attempting),
      EventId("001"),
      Set("ReportJob"),
      bootRowsDecoded = 1L
    )
    val renewal = Event.JobLeaseRenewed(
      env("002"),
      attempting.id,
      attemptNumber = 1,
      workerId = "worker-a",
      previousLeaseUntil = Instant.ofEpochMilli(200L),
      renewedAt = Instant.ofEpochMilli(150L),
      leaseUntil = Instant.ofEpochMilli(300L)
    )
    val next = state
      .applyCommit(
        Commit(
          events = List(renewal),
          before = raw(attempting),
          after = raw(renewed),
          baseCursor = EventId("001"),
          cursor = EventId("002")
        ),
        handledTypes = Set("ReportJob")
      )
      .toOption
      .get

    assertEquals(next.nextDueAt, Some(Instant.ofEpochMilli(300L)))

    assertEquals(next.select(Instant.ofEpochMilli(299L))._2, None)

  test("duplicate and stale commit notifications cannot reinsert terminal work"):
    val queued = job("j", JobStatus.Queued, runAt = 1L)
    val requested = Event.JobRequested(
      env("002"),
      queued.id,
      queued.jobType,
      queued.payload,
      Nil,
      queued.runAt,
      "",
      0,
      JobPrincipal.unprivilegedSystem
    )
    val requestCommit = Commit(
      List(requested),
      Map.empty,
      raw(queued),
      EventId("001"),
      EventId("002")
    )
    val terminal = queued.copy(
      status = JobStatus.Succeeded(Instant.ofEpochMilli(3L)),
      updatedAt = Instant.ofEpochMilli(3L)
    )
    val succeeded = Event.JobSucceeded(
      env("003"),
      queued.id,
      attemptNumber = 1,
      finishedAt = Instant.ofEpochMilli(3L)
    )
    val terminalCommit = Commit(
      List(succeeded),
      raw(queued),
      raw(terminal),
      EventId("002"),
      EventId("003")
    )
    val initial = JobReadyIndex.fromActiveSnapshot(
      Map.empty,
      EventId("001"),
      Set("ReportJob"),
      bootRowsDecoded = 0L
    )
    val afterRequest = initial.applyCommit(requestCommit, Set("ReportJob")).toOption.get
    assertEquals(afterRequest.pendingSize, 1)
    val afterTerminal = afterRequest.applyCommit(terminalCommit, Set("ReportJob")).toOption.get
    assertEquals(afterTerminal.pendingSize, 0)

    assert(afterTerminal.applyCommit(requestCommit, Set("ReportJob")).isLeft)
    val afterDuplicate = afterTerminal
      .applyCommit(terminalCommit, Set("ReportJob"))
      .toOption
      .get
    assertEquals(afterDuplicate.pendingSize, 0)
    assertEquals(afterDuplicate.metrics.deltaRowsDecoded, 2L)

  test("a post-snapshot stream gap is rejected for subscriber resync"):
    val queued = job("gap", JobStatus.Queued, runAt = 1L)
    val requested = Event.JobRequested(
      env("002"),
      queued.id,
      queued.jobType,
      queued.payload,
      Nil,
      queued.runAt,
      "",
      0,
      JobPrincipal.unprivilegedSystem
    )
    val initial = JobReadyIndex.fromActiveSnapshot(
      Map.empty,
      EventId("001"),
      Set("ReportJob"),
      bootRowsDecoded = 0L
    )
    val caughtUp = initial
      .applyCommit(
        Commit(List(requested), Map.empty, raw(queued), EventId("001"), EventId("002")),
        Set("ReportJob")
      )
      .toOption
      .get
    val gap = Commit(Nil, raw(queued), raw(queued), EventId("003"), EventId("004"))
    assert(caughtUp.applyCommit(gap, Set("ReportJob")).isLeft)

  test("direct worker fence blocks older same-row refresh without skipping unrelated work"):
    val first = job("first", JobStatus.Queued, runAt = 1L)
    val second = job("second", JobStatus.Queued, runAt = 1L)
    val staleFirstRequested = Event.JobRequested(
      env("002-first"),
      first.id,
      first.jobType,
      first.payload,
      Nil,
      first.runAt,
      "",
      0,
      JobPrincipal.unprivilegedSystem
    )
    val secondRequested = Event.JobRequested(
      env("002"),
      second.id,
      second.jobType,
      second.payload,
      Nil,
      second.runAt,
      "",
      0,
      JobPrincipal.unprivilegedSystem
    )
    val secondCommit = Commit(
      List(staleFirstRequested, secondRequested),
      raw(first),
      raw(first, second),
      EventId("001"),
      EventId("002")
    )
    val terminal = first.copy(
      status = JobStatus.Succeeded(Instant.ofEpochMilli(3L)),
      updatedAt = Instant.ofEpochMilli(3L)
    )
    val firstSucceeded = Event.JobSucceeded(env("003"), first.id, 1, Instant.ofEpochMilli(3L))
    val directCommit = Commit(
      List(firstSucceeded),
      raw(first, second),
      raw(terminal, second),
      EventId("002"),
      EventId("003")
    )
    val initial = JobReadyIndex.fromActiveSnapshot(
      Map(first.id -> first),
      EventId("001"),
      Set("ReportJob"),
      bootRowsDecoded = 1L
    )

    val direct = initial.applyDirectCommit(directCommit, Set("ReportJob")).toOption.get
    assertEquals(direct.pendingSize, 0)
    val withOlderStream = direct.applyCommit(secondCommit, Set("ReportJob")).toOption.get
    assertEquals(withOlderStream.pendingSize, 1)
    val caughtUp = withOlderStream.applyCommit(directCommit, Set("ReportJob")).toOption.get
    val (_, selected) = caughtUp.select(Instant.ofEpochMilli(1L))
    assertEquals(selected.map(_.id), Some(second.id))
    assertEquals(caughtUp.metrics.deltaRowsDecoded, 2L)

  test("hot-path selection never decodes or scans terminal history"):
    val terminal =
      (1 to 10_000).map(i =>
        job(s"done-$i", JobStatus.Succeeded(Instant.ofEpochMilli(i.toLong)), runAt = i.toLong)
      )
    val ready = job("ready", JobStatus.Queued, runAt = 0L, priority = 1)
    val (active, decoded) = JobReadyIndex.activeFromRaw(raw((terminal :+ ready)*)).toOption.get
    assertEquals(decoded, 10_001L)
    assertEquals(active.keySet, Set(ready.id))

    val initial = JobReadyIndex.fromActiveSnapshot(
      active,
      EventId("boot"),
      Set("ReportJob"),
      bootRowsDecoded = decoded
    )
    val selectedMany = (1 to 100).foldLeft(initial) { (state, _) =>
      state.select(Instant.ofEpochMilli(1L))._1
    }
    assertEquals(selectedMany.metrics.bootRowsDecoded, 10_001L)
    assertEquals(selectedMany.metrics.deltaRowsDecoded, 0L)
    assertEquals(selectedMany.metrics.selectionCalls, 100L)

  // affectedJobIds — which rows of a durable commit the recovery cache must
  // reconsider. Over-collecting only costs a decode; UNDER-collecting leaves the
  // active cache holding a job whose real status has moved on, so every job
  // lifecycle event needs its own assertion.

  private def requestedEvent(id: String): Event =
    Event.JobRequested(
      env(s"req-$id"),
      trackedJobId = RefTo[TrackedJob](id),
      jobType = "ReportJob",
      payload = Json.obj(),
      context = Nil,
      runAt = Instant.ofEpochMilli(10L),
      groupKey = "",
      priority = 0,
      principal = JobPrincipal.unprivilegedSystem
    )

  private def succeededEvent(id: String): Event =
    Event.JobSucceeded(
      env(s"ok-$id"),
      RefTo[TrackedJob](id),
      attemptNumber = 1,
      finishedAt = Instant.ofEpochMilli(20L)
    )

  private def cancelledEvent(id: String): Event =
    Event.JobCancelled(
      env(s"cancel-$id"),
      RefTo[TrackedJob](id),
      "no longer needed",
      Instant.ofEpochMilli(20L)
    )

  test("affectedJobIds collects the id from every job-lifecycle event kind"):
    val events = List(
      requestedEvent("j1"),
      Event.JobAttempted(
        env("att"),
        RefTo[TrackedJob]("j2"),
        1,
        Some("worker-1"),
        Instant.ofEpochMilli(30L),
        Some(Instant.ofEpochMilli(40L))
      ),
      Event.JobSkipped(
        env("skip"),
        RefTo[TrackedJob]("j3"),
        "already done",
        Instant.ofEpochMilli(20L)
      ),
      Event.JobLeaseRenewed(
        env("lease"),
        RefTo[TrackedJob]("j4"),
        1,
        "worker-1",
        Instant.ofEpochMilli(30L),
        Instant.ofEpochMilli(40L),
        Instant.ofEpochMilli(50L)
      ),
      succeededEvent("j5"),
      Event.JobFailed(
        env("fail"),
        RefTo[TrackedJob]("j6"),
        1,
        "boom",
        Instant.ofEpochMilli(20L),
        None
      ),
      cancelledEvent("j7")
    )
    assertEquals(
      JobReadyIndex.affectedJobIds(events),
      Set("j1", "j2", "j3", "j4", "j5", "j6", "j7")
    )

  test("affectedJobIds ignores events that are not job lifecycle"):
    val entityEvent = Event.EntityCreated(
      env("entity"),
      EntityName("report"),
      Ref("r1"),
      Map("title" -> Json.fromString("Q3")),
      Version(1)
    )
    assertEquals(JobReadyIndex.affectedJobIds(List(entityEvent)), Set.empty[String])

  test("affectedJobIds deduplicates a job touched several times in one commit"):
    assertEquals(
      JobReadyIndex.affectedJobIds(List(requestedEvent("j1"), succeededEvent("j1"))),
      Set("j1")
    )

  test("affectedJobIds on an empty commit is empty"):
    assertEquals(JobReadyIndex.affectedJobIds(Nil), Set.empty[String])

  // applyActiveCommit — the active-only recovery cache's delta application

  private def commitOf(events: List[Event], after: RawDb): Commit =
    Commit(
      events = events,
      before = Map.empty,
      after = after,
      baseCursor = EventId("000"),
      cursor = EventId("001")
    )

  test("applyActiveCommit adds a newly requested job to the cache"):
    val queued = job("j1", JobStatus.Queued, runAt = 10L)
    val updated = JobReadyIndex.applyActiveCommit(
      Map.empty,
      commitOf(List(requestedEvent("j1")), raw(queued))
    )
    assertEquals(updated.map(_.keySet), Right(Set(queued.id)))

  test("applyActiveCommit evicts a job whose new status is terminal"):
    val done = job("j1", JobStatus.Succeeded(Instant.ofEpochMilli(20L)), runAt = 10L)
    val updated = JobReadyIndex.applyActiveCommit(
      Map(done.id -> job("j1", JobStatus.Queued, runAt = 10L)),
      commitOf(List(succeededEvent("j1")), raw(done))
    )
    assertEquals(updated.map(_.keySet), Right(Set.empty[RefTo[TrackedJob]]))

  test("applyActiveCommit evicts a cancelled job"):
    val cancelled =
      job("j1", JobStatus.Cancelled("no longer needed", Instant.ofEpochMilli(20L)), runAt = 10L)
    val updated = JobReadyIndex.applyActiveCommit(
      Map(cancelled.id -> job("j1", JobStatus.Queued, runAt = 10L)),
      commitOf(List(cancelledEvent("j1")), raw(cancelled))
    )
    assertEquals(updated.map(_.keySet), Right(Set.empty[RefTo[TrackedJob]]))

  test("applyActiveCommit drops a job whose row is absent from the post-commit state"):
    val stale = job("j1", JobStatus.Queued, runAt = 10L)
    val updated = JobReadyIndex.applyActiveCommit(
      Map(stale.id -> stale),
      commitOf(List(succeededEvent("j1")), Map.empty)
    )
    assertEquals(updated.map(_.keySet), Right(Set.empty[RefTo[TrackedJob]]))

  test("applyActiveCommit replaces the cached row with the post-commit one"):
    val before = job("j1", JobStatus.Queued, runAt = 10L, updatedAt = Instant.ofEpochMilli(1L))
    val after = job(
      "j1",
      JobStatus.Retrying(retryAt = Instant.ofEpochMilli(99L)),
      runAt = 10L,
      updatedAt = Instant.ofEpochMilli(2L)
    )
    val updated = JobReadyIndex.applyActiveCommit(
      Map(before.id -> before),
      commitOf(
        List(
          Event.JobFailed(
            env("fail"),
            before.id,
            1,
            "boom",
            Instant.ofEpochMilli(20L),
            Some(Instant.ofEpochMilli(99L))
          )
        ),
        raw(after)
      )
    )
    assertEquals(
      updated.map(_.get(before.id).map(_.updatedAt)),
      Right(Some(Instant.ofEpochMilli(2L)))
    )

  test("applyActiveCommit leaves jobs the commit did not touch alone"):
    val untouched = job("other", JobStatus.Queued, runAt = 5L)
    val queued = job("j1", JobStatus.Queued, runAt = 10L)
    val updated = JobReadyIndex.applyActiveCommit(
      Map(untouched.id -> untouched),
      commitOf(List(requestedEvent("j1")), raw(queued, untouched))
    )
    assertEquals(updated.map(_.keySet), Right(Set(untouched.id, queued.id)))

  test("a commit with no job events leaves the cache untouched"):
    val untouched = job("other", JobStatus.Queued, runAt = 5L)
    val active = Map(untouched.id -> untouched)
    val entityEvent = Event.EntityCreated(
      env("entity"),
      EntityName("report"),
      Ref("r1"),
      Map("title" -> Json.fromString("Q3")),
      Version(1)
    )
    assertEquals(
      JobReadyIndex.applyActiveCommit(active, commitOf(List(entityEvent), Map.empty)),
      Right(active)
    )

  test("an undecodable trackedJob row fails the whole application, naming the job"):
    val undecodable: RawDb =
      Map(EntityName("trackedJob") -> Map(Ref("j1") -> Map("jobType" -> Json.fromInt(7))))
    JobReadyIndex.applyActiveCommit(
      Map.empty,
      commitOf(List(requestedEvent("j1")), undecodable)
    ) match
      case Left(message) =>
        assert(
          message.startsWith("TrackedJob 'j1' failed to decode for active cache: "),
          message
        )
      case Right(cache) => fail(s"expected a decode failure, got $cache")
