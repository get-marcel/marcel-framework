package marcel.test

import java.time.Instant

import io.circe.Json
import io.circe.syntax.*
import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.write.*
import marcel.appaccess.{AppMembership, MembershipStatus}
import munit.FunSuite

/** Covers row-level app read policies and relationship invalidation for authorized Db patches. */
class ReadPolicySpec extends FunSuite:

  case class Org(
      id: RefTo[Org],
      createdAt: Instant,
      updatedAt: Instant,
      name: String
  ) extends Entity[Org] derives MarcelCodec, MarcelEntity

  case class Project(
      id: RefTo[Project],
      createdAt: Instant,
      updatedAt: Instant,
      orgId: RefTo[Org],
      name: String
  ) extends Entity[Project] derives MarcelCodec, MarcelEntity:
    def org(using db: TypedDb[Any]): Option[Org] = orgId.resolve

  case class Task(
      id: RefTo[Task],
      createdAt: Instant,
      updatedAt: Instant,
      projectId: RefTo[Project],
      title: String
  ) extends Entity[Task] derives MarcelCodec, MarcelEntity:
    def project(using db: TypedDb[Any]): Option[Project] = projectId.resolve

  type Schema = (orgs: Org, projects: Project, tasks: Task)

  private val orgEntity = EntityName("org")
  private val projectEntity = EntityName("project")
  private val taskEntity = EntityName("task")
  private val systemEntity = EntityName("__marcel.system_secret")

  private val orgA = RefTo[Org]("org-a")
  private val orgB = RefTo[Org]("org-b")
  private val userA = RefTo[User]("user-a")
  private val project1 = Ref("project-1")
  private val project2 = Ref("project-2")
  private val task1 = Ref("task-1")
  private val task2 = Ref("task-2")

  private val systemDef = EntityDef[Json](
    name = systemEntity,
    fields = Map("secret" -> FieldDef.Str(required = true)),
    system = true
  )

  private val defs: Map[EntityName, EntityDef[?]] =
    Map(
      orgEntity -> MarcelEntity.of[Org],
      projectEntity -> MarcelEntity.of[Project],
      taskEntity -> MarcelEntity.of[Task],
      systemEntity -> systemDef
    )

  private object AppReadPolicy extends ReadPolicy[Schema]:
    type AuthContext = Option[RefTo[Org]]

    def buildAuthContext(actor: Option[User])(using db: TypedDb[Schema]): AuthContext =
      actor.collect { case user if user.id == userA => orgA }

    private val sameOrgProject: ReadRule[Schema, AuthContext, Project] =
      ReadRule.fromPredicate(
        ReadPredicate.auth[Schema, AuthContext, Project]((project, auth) =>
          auth.contains(project.orgId)
        )
      )

    // Cross-row rule through viaRef: the project-edge invalidation is derived, not declared.
    private val sameOrgTask: ReadRule[Schema, AuthContext, Task] =
      ReadRule.fromPredicate(
        ReadPredicate.viaRef[Schema, AuthContext, Task, Project](_.projectId)(
          ReadPredicate.auth((project, auth) => auth.contains(project.orgId))
        )
      )

    def rules: ReadRules[Schema, AuthContext] =
      ReadRules.exhaustive[Schema, AuthContext](
        ReadRuleEntry.of[Schema, AuthContext, Org](ReadRule.hidden),
        ReadRuleEntry.of[Schema, AuthContext, Project](sameOrgProject),
        ReadRuleEntry.of[Schema, AuthContext, Task](sameOrgTask)
      )

  private object NestedReadPolicy extends ReadPolicy[Schema]:
    type AuthContext = Unit

    def buildAuthContext(actor: Option[User])(using db: TypedDb[Schema]): AuthContext = ()

    def rules: ReadRules[Schema, AuthContext] =
      ReadRules.exhaustive[Schema, AuthContext](
        ReadRuleEntry.of[Schema, AuthContext, Org](ReadRule.hidden),
        ReadRuleEntry.of[Schema, AuthContext, Project](
          ReadRule.fromPredicate(
            ReadPredicate.viaRef[Schema, AuthContext, Project, Org](_.orgId)(
              ReadPredicate.where(_.name != "Archived")
            )
          )
        ),
        ReadRuleEntry.of[Schema, AuthContext, Task](
          ReadRule.fromPredicate(
            ReadPredicate.viaRef[Schema, AuthContext, Task, Project](_.projectId)(
              ReadPredicate.viaRef[Schema, AuthContext, Project, Org](_.orgId)(
                ReadPredicate.where(_.name != "Archived")
              )
            )
          )
        )
      )

  test("ReadPolicy.denyAll hides every app row"):
    val visible =
      ReadPolicy.denyAll.visibleDb(
        actor = Some(userA),
        db = TypedDb.detached(db(project1Org = orgA, project2Org = orgB)),
        defs = defs
      )

    assertEquals(visible, Map.empty: RawDb)

  test("ReadPolicy.unsafeUnfiltered still hides system rows"):
    val rawDb =
      db(project1Org = orgA, project2Org = orgB) +
        (systemEntity -> Map(Ref("s1") -> row(Ref("s1"), "secret" -> "hidden".asJson)))

    val visible =
      ReadPolicy.unsafeUnfiltered.visibleDb(
        actor = Some(userA),
        db = TypedDb.detached(rawDb),
        defs = defs
      )

    assert(!visible.contains(systemEntity), s"system rows must stay hidden; got $visible")
    assert(visible.contains(orgEntity), "unfiltered should still show non-system app rows")

  test("ReadPolicy.unsafeUnfiltered does not emit patches for system rows"):
    val before = Map.empty: RawDb
    val after = Map(systemEntity -> Map(Ref("s1") -> row(Ref("s1"), "secret" -> "hidden".asJson)))
    val created =
      Event.EntityCreated(
        EventEnvelope(EventId("e-system"), Instant.EPOCH, TxnId("t-system")),
        systemEntity,
        Ref("s1"),
        Map("secret" -> "hidden".asJson),
        Version(1)
      )

    val unfiltered = ReadPolicy.unsafeUnfiltered
    val incrementalPatch =
      unfiltered.patchForCommit(
        actor = Some(userA),
        commit =
          Commit(List(created), before, after, EventId("base-system"), EventId("cursor-system")),
        defs = defs
      )

    assert(
      incrementalPatch.isEmpty,
      s"incremental patch must not expose system rows; got $incrementalPatch"
    )

  // Authorization reads the actor's `User` row, so the projection must hold it.
  private def withActorUser(
      base: RawDb,
      membership: MembershipStatus = MembershipStatus.Active
  ): RawDb =
    val userRow = Map(
      "id" -> userA.value.asJson,
      "createdAt" -> 0L.asJson,
      "updatedAt" -> 0L.asJson,
      "email" -> "user-a@x.com".asJson,
      "isActive" -> true.asJson,
      "scopes" -> PermissionScopes.empty.asJson
    )
    val membershipRef = Ref("membership-a")
    val membershipRow = Map(
      "id" -> membershipRef.value.asJson,
      "createdAt" -> 0L.asJson,
      "updatedAt" -> 0L.asJson,
      "email" -> Json.Null,
      "userId" -> userA.asJson,
      "status" -> membership.asJson
    )
    base +
      (EntityName("user") -> Map(userA.toRef -> userRow)) +
      (MarcelEntity.of[AppMembership].name -> Map(membershipRef -> membershipRow))

  test("supplied payload authorization uses current dependencies and admitted actor"):
    val historical = withActorUser(db(project1Org = orgA, project2Org = orgA))
    val payload = Map(taskEntity -> historical(taskEntity))
    val current = withActorUser(db(project1Org = orgB, project2Org = orgA))
    assertEquals(
      AppReadPolicy.filterReadableRows(Some(userA), TypedDb.detached(historical), payload, defs),
      payload
    )
    assertEquals(
      AppReadPolicy.filterReadableRows(Some(userA), TypedDb.detached(current), payload, defs),
      Map(taskEntity -> Map(task2 -> historical(taskEntity)(task2)))
    )
    val removed =
      withActorUser(current, MembershipStatus.Removed(marcel.appaccess.RemovedFrom.Active))
    assertEquals(
      AppReadPolicy.filterReadableRows(Some(userA), TypedDb.detached(removed), payload, defs),
      Map.empty
    )
    assertEquals(
      AppReadPolicy.filterReadableRows(None, TypedDb.detached(current), payload, defs),
      Map.empty
    )

  test("patchForCommit deletes child rows whose relationship-dependent policy turned false"):
    val before = withActorUser(db(project1Org = orgA, project2Org = orgA))
    val after = withActorUser(db(project1Org = orgB, project2Org = orgA))
    val visible =
      AppReadPolicy.visibleDb(Some(userA), TypedDb.detached(before), defs)

    val patch =
      AppReadPolicy.patchForCommit(
        actor = Some(userA),
        commit = Commit(
          List(projectOrgChanged(orgB)),
          before,
          after,
          EventId("base-1"),
          EventId("cursor-1")
        ),
        defs = defs
      )
    val nextVisible = DbPatch.applyTo(visible, patch)

    assertEquals(patch.deletes.getOrElse(projectEntity, Set.empty), Set(project1))
    assertEquals(patch.deletes.getOrElse(taskEntity, Set.empty), Set(task1))
    assert(!patch.deletes.getOrElse(taskEntity, Set.empty).contains(task2))
    assert(!nextVisible.get(projectEntity).exists(_.contains(project1)))
    assert(!nextVisible.get(taskEntity).exists(_.contains(task1)))
    assert(nextVisible.get(projectEntity).exists(_.contains(project2)))
    assert(nextVisible.get(taskEntity).exists(_.contains(task2)))

  test("patchForCommit upserts child rows whose relationship-dependent policy turned true"):
    val before = withActorUser(db(project1Org = orgB, project2Org = orgA))
    val after = withActorUser(db(project1Org = orgA, project2Org = orgA))
    val visible =
      AppReadPolicy.visibleDb(Some(userA), TypedDb.detached(before), defs)

    val patch =
      AppReadPolicy.patchForCommit(
        actor = Some(userA),
        commit = Commit(
          List(projectOrgChanged(orgA)),
          before,
          after,
          EventId("base-2"),
          EventId("cursor-2")
        ),
        defs = defs
      )
    val nextVisible = DbPatch.applyTo(visible, patch)

    assert(patch.upserts.getOrElse(projectEntity, Map.empty).contains(project1))
    assert(patch.upserts.getOrElse(taskEntity, Map.empty).contains(task1))
    assert(nextVisible.get(projectEntity).exists(_.contains(project1)))
    assert(nextVisible.get(taskEntity).exists(_.contains(task1)))

  test("patchForCommit does not rescan untouched rows when authContext is unchanged"):
    object CountingReadPolicy extends ReadPolicy[Schema]:
      type AuthContext = Unit
      var checks: Int = 0

      def buildAuthContext(actor: Option[User])(using db: TypedDb[Schema]): AuthContext = ()

      private val countedProjects: ReadRule[Schema, AuthContext, Project] =
        ReadRule.fromPredicate(
          ReadPredicate.auth[Schema, AuthContext, Project] { (_, _) =>
            checks += 1
            true
          }
        )

      def rules: ReadRules[Schema, AuthContext] =
        ReadRules.exhaustive[Schema, AuthContext](
          ReadRuleEntry.of[Schema, AuthContext, Org](ReadRule.hidden),
          ReadRuleEntry.of[Schema, AuthContext, Project](countedProjects),
          ReadRuleEntry.of[Schema, AuthContext, Task](ReadRule.hidden)
        )

    val before = db(project1Org = orgA, project2Org = orgA)
    val after = before.updated(
      projectEntity,
      before(projectEntity).updated(
        project1,
        before(projectEntity)(project1).updated("name", "Renamed".asJson)
      )
    )
    val patch =
      CountingReadPolicy.patchForCommit(
        actor = Some(userA),
        commit = Commit(
          List(projectNameChanged),
          before,
          after,
          EventId("base-count"),
          EventId("cursor-count")
        ),
        defs = defs
      )

    // One check for the row before the commit and one after it.
    assertEquals(CountingReadPolicy.checks, 2)
    assertEquals(patch.upserts.getOrElse(projectEntity, Map.empty).keySet, Set(project1))
    assert(!patch.upserts.getOrElse(projectEntity, Map.empty).contains(project2))

  test("patchForCommit rescans authContext-sensitive rows when buildAuthContext changes"):
    object OrgPresencePolicy extends ReadPolicy[Schema]:
      type AuthContext = Boolean

      def buildAuthContext(actor: Option[User])(using db: TypedDb[Schema]): AuthContext =
        db.view[Org].find(orgA).isDefined

      private val projectWhenOrgExists: ReadRule[Schema, AuthContext, Project] =
        ReadRule.fromPredicate(
          ReadPredicate.auth[Schema, AuthContext, Project]((project, auth) =>
            auth && project.orgId == orgA
          )
        )

      def rules: ReadRules[Schema, AuthContext] =
        ReadRules.exhaustive[Schema, AuthContext](
          ReadRuleEntry.of[Schema, AuthContext, Org](ReadRule.hidden),
          ReadRuleEntry.of[Schema, AuthContext, Project](projectWhenOrgExists),
          ReadRuleEntry.of[Schema, AuthContext, Task](ReadRule.hidden)
        )

    val before = dbWithoutOrgs(project1Org = orgA, project2Org = orgB)
    val after = before.updated(
      orgEntity,
      Map(orgA.toRef -> row(orgA.toRef, "name" -> "Org A".asJson))
    )
    val visible =
      OrgPresencePolicy.visibleDb(Some(userA), TypedDb.detached(before), defs)

    val patch =
      OrgPresencePolicy.patchForCommit(
        actor = Some(userA),
        commit = Commit(
          List(orgCreated),
          before,
          after,
          EventId("base-authContext"),
          EventId("cursor-authContext")
        ),
        defs = defs
      )
    val nextVisible = DbPatch.applyTo(visible, patch)

    assert(patch.upserts.getOrElse(projectEntity, Map.empty).contains(project1))
    assert(!patch.upserts.getOrElse(projectEntity, Map.empty).contains(project2))
    assert(nextVisible.get(projectEntity).exists(_.contains(project1)))

  test("rows that share a target evaluate its rule once in one read"):
    var checks = 0
    var rulesBuilt = 0
    object CountingTargets extends ReadPolicy[Schema]:
      type AuthContext = Boolean
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Schema]): AuthContext =
        db.view[Org].find(orgA).isDefined
      def rules: ReadRules[Schema, AuthContext] =
        rulesBuilt += 1
        val ofReadableProject = ReadRule.fromPredicate(
          ReadPredicate.viaRef[Schema, AuthContext, Task, Project](_.projectId)(
            ReadPredicate.auth { (_, hasOrg) =>
              checks += 1
              hasOrg
            }
          )
        )
        ReadRules.exhaustive[Schema, AuthContext](
          ReadRuleEntry.of[Schema, AuthContext, Org](ReadRule.hidden),
          ReadRuleEntry.of[Schema, AuthContext, Project](ReadRule.hidden),
          ReadRuleEntry.of[Schema, AuthContext, Task](
            ReadRule.hidden
              .or(ofReadableProject.and(ReadRule.public))
              .invalidatedBy[Project](_.projectId)
          )
        )
    def checksOf[A](read: => A): (A, Int) =
      checks = 0
      val answer = read
      (answer, checks)
    val withoutOrg: RawDb = dbWithoutOrgs(project1Org = orgA, project2Org = orgA).updated(
      taskEntity,
      List("t1" -> project1, "t2" -> project1, "t3" -> project2, "t4" -> Ref("missing"))
        .map((task, project) =>
          Ref(task) -> row(Ref(task), "projectId" -> project.value.asJson, "title" -> "T".asJson)
        )
        .toMap
    )
    val withOrg =
      withoutOrg.updated(orgEntity, Map(orgA.toRef -> row(orgA.toRef, "name" -> "A".asJson)))
    val expected = Set("t1", "t2", "t3").map(Ref(_))
    val rows = CountingTargets.viewerRows(None, TypedDb.detached(withOrg), defs)
    // Sessions keep these rows, so they build rules only for a read.
    assertEquals(rulesBuilt, 0)
    assertEquals(checksOf(rows.of(taskEntity).keySet), (expected, 2))
    assertEquals(rulesBuilt, 1)
    val taskKeys = withOrg(taskEntity).keySet.map(RowKey(taskEntity, _))
    assertEquals(
      checksOf(
        CountingTargets.visibleKeys(
          None,
          TypedDb.detached(withOrg),
          authContext = true,
          taskKeys,
          defs
        )
      ),
      (expected.map(RowKey(taskEntity, _)), 2)
    )
    val commit = Commit(List(orgCreated), withoutOrg, withOrg, EventId("a"), EventId("b"))
    // Two projects, each checked before and after the commit.
    assertEquals(
      checksOf(
        CountingTargets.patchForCommit(None, commit, defs).upserts.view.mapValues(_.keySet).toMap
      ),
      (Map(taskEntity -> expected), 4)
    )

  private object SignedInSeesProjects extends ReadPolicy[Schema]:
    type AuthContext = Unit
    def buildAuthContext(actor: Option[User])(using db: TypedDb[Schema]): AuthContext = ()
    def rules: ReadRules[Schema, AuthContext] =
      ReadRules.exhaustive[Schema, AuthContext](
        ReadRuleEntry.of[Schema, AuthContext, Org](ReadRule.hidden),
        ReadRuleEntry.of[Schema, AuthContext, Project](ReadRule.authenticated),
        ReadRuleEntry.of[Schema, AuthContext, Task](ReadRule.hidden)
      )

  private val projectRows = Set(RowKey(projectEntity, project1), RowKey(projectEntity, project2))

  private def rowKeys(rows: RawDb): Set[RowKey] =
    rows.toSet.flatMap((entity, byRef) => byRef.keySet.map(RowKey(entity, _)))

  test("an actor whose membership is not Active sees what an anonymous caller sees"):
    val rawDb = db(project1Org = orgA, project2Org = orgA)
    val statuses = List(
      MembershipStatus.Active -> projectRows,
      MembershipStatus.AwaitingApproval(java.time.Instant.EPOCH) -> Set.empty,
      MembershipStatus.Removed(marcel.appaccess.RemovedFrom.Active) -> Set.empty
    )
    statuses.foreach { case (status, expected) =>
      val visible =
        SignedInSeesProjects.visibleDb(
          Some(userA),
          TypedDb.detached(withActorUser(rawDb, status)),
          defs
        )
      assertEquals(rowKeys(visible), expected, status.toString)
    }

  test("patchForCommit drops every protected row when the actor stops being Active"):
    val before = withActorUser(db(project1Org = orgA, project2Org = orgA))
    val after = withActorUser(
      db(project1Org = orgA, project2Org = orgA),
      MembershipStatus.Removed(marcel.appaccess.RemovedFrom.Active)
    )
    val visible =
      SignedInSeesProjects.visibleDb(Some(userA), TypedDb.detached(before), defs)

    val patch =
      SignedInSeesProjects.patchForCommit(
        actor = Some(userA),
        commit = Commit(Nil, before, after, EventId("base-removed"), EventId("cursor-removed")),
        defs = defs
      )
    val nextVisible = DbPatch.applyTo(visible, patch)

    assertEquals(rowKeys(visible), projectRows)
    assertEquals(patch.deletes.getOrElse(projectEntity, Set.empty), Set(project1, project2))
    assertEquals(patch.upserts, Map.empty)
    assertEquals(nextVisible, Map.empty)

  test("patchForCommit delivers the rows once the actor becomes Active"):
    val waiting = MembershipStatus.AwaitingApproval(java.time.Instant.EPOCH)
    val before = withActorUser(db(project1Org = orgA, project2Org = orgA), waiting)
    val after = withActorUser(db(project1Org = orgA, project2Org = orgA))
    val visible =
      SignedInSeesProjects.visibleDb(Some(userA), TypedDb.detached(before), defs)

    val patch =
      SignedInSeesProjects.patchForCommit(
        actor = Some(userA),
        commit = Commit(Nil, before, after, EventId("base-admitted"), EventId("cursor-admitted")),
        defs = defs
      )
    val nextVisible = DbPatch.applyTo(visible, patch)

    assertEquals(visible, Map.empty)
    assertEquals(patch.upserts.getOrElse(projectEntity, Map.empty).keySet, Set(project1, project2))
    assertEquals(rowKeys(nextVisible), projectRows)

  private def db(project1Org: RefTo[Org], project2Org: RefTo[Org]): RawDb =
    Map(
      orgEntity -> Map(
        orgA.toRef -> row(orgA.toRef, "name" -> "Org A".asJson),
        orgB.toRef -> row(orgB.toRef, "name" -> "Org B".asJson)
      ),
      projectEntity -> Map(
        project1 -> row(
          project1,
          "orgId" -> project1Org.value.asJson,
          "name" -> "Project 1".asJson
        ),
        project2 -> row(
          project2,
          "orgId" -> project2Org.value.asJson,
          "name" -> "Project 2".asJson
        )
      ),
      taskEntity -> Map(
        task1 -> row(
          task1,
          "projectId" -> project1.value.asJson,
          "title" -> "Task 1".asJson
        ),
        task2 -> row(
          task2,
          "projectId" -> project2.value.asJson,
          "title" -> "Task 2".asJson
        )
      )
    )

  private def dbWithoutOrgs(project1Org: RefTo[Org], project2Org: RefTo[Org]): RawDb =
    db(project1Org, project2Org).updated(orgEntity, Map.empty)

  private def row(ref: Ref, fields: (String, Json)*): EntityInstance =
    Map(
      "id" -> ref.value.asJson,
      "createdAt" -> 0L.asJson,
      "updatedAt" -> 0L.asJson,
      EntityRecord.CreatedAtField -> 0L.asJson,
      EntityRecord.UpdatedAtField -> 0L.asJson
    ) ++ fields

  test("a history's visibility changes without a new version only through a rule's dependencies"):
    def touching(event: Event): Commit =
      Commit.between(
        List(event),
        CommittedState(Map.empty, EventId("before"), None),
        CommittedState(Map.empty, event.envelope.id, None)
      )
    val taskRetitled = Event.FieldUpdated(
      EventEnvelope(EventId("event-task"), Instant.EPOCH, TxnId("txn-task")),
      taskEntity,
      task1,
      Map("title" -> "Renamed".asJson),
      Version(1)
    )
    assert(AppReadPolicy.canChangeHistoryVisibility(taskEntity, touching(projectNameChanged)))
    assert(!AppReadPolicy.canChangeHistoryVisibility(taskEntity, touching(orgCreated)))
    assert(!AppReadPolicy.canChangeHistoryVisibility(taskEntity, touching(taskRetitled)))
    assert(!AppReadPolicy.canChangeHistoryVisibility(projectEntity, touching(projectNameChanged)))

  test("every hop of a nested viaRef can change a history's visibility"):
    def touching(event: Event): Commit =
      Commit.between(
        List(event),
        CommittedState(Map.empty, EventId("before"), None),
        CommittedState(Map.empty, event.envelope.id, None)
      )
    assert(NestedReadPolicy.canChangeHistoryVisibility(taskEntity, touching(orgCreated)))
    assert(NestedReadPolicy.canChangeHistoryVisibility(taskEntity, touching(projectNameChanged)))
    assert(NestedReadPolicy.canChangeHistoryVisibility(projectEntity, touching(orgCreated)))
    assert(!NestedReadPolicy.canChangeHistoryVisibility(orgEntity, touching(orgCreated)))

  test("patchForCommit re-filters rows whose rule reads a job only a job event changed"):
    val runEntity =
      EntityDef[Json](EntityName("run"), Map("jobId" -> FieldDef.Str(required = true)))
    val job = RefTo[TrackedJob]("job-1")
    val run = Ref("run-1")
    val policy = new ReadPolicy[Any]:
      type AuthContext = Unit
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): Unit = ()
      def rules: ReadRules[Any, Unit] = ReadRules.unsafePartial(
        ReadRuleEntry(
          runEntity,
          ReadRule.fromPredicate(
            ReadPredicate.ViaRef[Any, Unit, Json, TrackedJob](
              "jobId",
              row => row.hcursor.get[String]("jobId").toOption.toList.map(Ref(_)),
              MarcelEntity.of[TrackedJob],
              ReadPredicate.auth((job, _) => job.status == JobStatus.Queued),
              ReadPredicate.RefArity.Required
            )
          )
        )
      )
    val runDefs: Map[EntityName, EntityDef[?]] = Map(runEntity.name -> runEntity)
    val requested = Event.JobRequested(
      EventEnvelope(EventId("event-job"), Instant.EPOCH, TxnId("txn-job")),
      job,
      "index",
      Json.obj(),
      Nil,
      Instant.EPOCH,
      "",
      0,
      JobPrincipal.unprivilegedSystem
    )
    val attempted = Event.JobAttempted(
      EventEnvelope(EventId("event-attempt"), Instant.EPOCH, TxnId("txn-attempt")),
      job,
      1,
      None,
      Instant.EPOCH,
      None
    )
    val withRun = withActorUser(Map(runEntity.name -> Map(run -> row(run, "jobId" -> job.asJson))))
    val before = Projection.projectFrom(withRun, List(requested), runDefs)
    val after = Projection.projectFrom(before, List(attempted), runDefs)
    val visible =
      policy.visibleDb(Some(userA), TypedDb.detached(before), runDefs)
    val patch = policy.patchForCommit(
      actor = Some(userA),
      commit =
        Commit(List(attempted), before, after, requested.envelope.id, EventId("event-attempt")),
      defs = runDefs
    )
    val nextVisible = DbPatch.applyTo(visible, patch)

    assert(visible.get(runEntity.name).exists(_.contains(run)))
    assertEquals(patch.deletes.getOrElse(runEntity.name, Set.empty), Set(run))
    assert(!nextVisible.get(runEntity.name).exists(_.contains(run)))

  private def projectOrgChanged(orgId: RefTo[Org]): Event =
    Event.FieldUpdated(
      eventEnvelope = EventEnvelope(EventId("event-1"), Instant.EPOCH, TxnId("txn-1")),
      entity = projectEntity,
      ref = project1,
      data = Map("orgId" -> orgId.value.asJson),
      version = Version(1)
    )

  private def projectNameChanged: Event =
    Event.FieldUpdated(
      eventEnvelope = EventEnvelope(EventId("event-name"), Instant.EPOCH, TxnId("txn-name")),
      entity = projectEntity,
      ref = project1,
      data = Map("name" -> "Renamed".asJson),
      version = Version(1)
    )

  private def orgCreated: Event =
    Event.EntityCreated(
      eventEnvelope = EventEnvelope(EventId("event-org"), Instant.EPOCH, TxnId("txn-org")),
      entity = orgEntity,
      ref = orgA.toRef,
      data = Map("name" -> "Org A".asJson),
      version = Version(1)
    )
