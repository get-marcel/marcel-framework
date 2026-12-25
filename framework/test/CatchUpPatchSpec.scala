package marcel.test

import java.time.Instant

import io.circe.Json
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.*
import marcel.values.*
import marcel.test.AppAccessFixtures.withActiveMember
import munit.FunSuite

class CatchUpPatchSpec extends FunSuite:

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

  private val orgA = RefTo[Org]("org-a")
  private val orgB = RefTo[Org]("org-b")
  private val userA = RefTo[User]("user-a")
  private val project1 = Ref("project-1")
  private val project2 = Ref("project-2")
  private val task1 = Ref("task-1")
  private val task2 = Ref("task-2")

  private val defs: Map[EntityName, EntityDef[?]] =
    Map(
      orgEntity -> MarcelEntity.of[Org],
      projectEntity -> MarcelEntity.of[Project],
      taskEntity -> MarcelEntity.of[Task],
      EntityName("user") -> MarcelEntity.of[User]
    )

  private object AppReadPolicy extends ReadPolicy[Schema]:
    type AuthContext = Option[RefTo[Org]]

    def buildAuthContext(actor: Option[User])(using db: TypedDb[Schema]): AuthContext =
      actor.collect { case user if user.id == userA => orgA }

    def rules: ReadRules[Schema, AuthContext] =
      ReadRules.exhaustive[Schema, AuthContext](
        ReadRuleEntry.of[Schema, AuthContext, Org](ReadRule.hidden),
        ReadRuleEntry.of[Schema, AuthContext, Project](
          ReadRule.fromPredicate(
            ReadPredicate.auth[Schema, AuthContext, Project]((project, auth) =>
              auth.contains(project.orgId)
            )
          )
        ),
        ReadRuleEntry.of[Schema, AuthContext, Task](
          ReadRule.fromPredicate(
            ReadPredicate.viaRef[Schema, AuthContext, Task, Project](_.projectId)(
              ReadPredicate.auth((project, auth) => auth.contains(project.orgId))
            )
          )
        )
      )

  private val base = EventId("cursor-base")
  private val head = EventId("cursor-head")

  test("touched row visible now lands in upserts"):
    val current = withActorUser(db(project1Org = orgA, project2Org = orgB))
    val patch = AppReadPolicy.catchUpPatch(
      actor = Some(userA),
      state = CommittedState(current, head, None),
      tail = List(fieldUpdated(projectEntity, project1, "name" -> "Renamed".asJson)),
      baseCursor = base,
      defs = defs
    )

    assertEquals(patch.baseCursor, base)
    assertEquals(patch.cursor, head)
    assertEquals(patch.upserts.getOrElse(projectEntity, Map.empty).keySet, Set(project1))
    assert(patch.deletes.isEmpty, s"nothing should be deleted: $patch")

  test("touched row that no longer exists lands in deletes"):
    val current = withActorUser(db(project1Org = orgA, project2Org = orgB))
    val patch = AppReadPolicy.catchUpPatch(
      actor = Some(userA),
      state = CommittedState(current, head, None),
      tail = List(entityDeleted(taskEntity, Ref("task-gone"))),
      baseCursor = base,
      defs = defs
    )

    assertEquals(patch.deletes.getOrElse(taskEntity, Set.empty), Set(Ref("task-gone")))
    assert(patch.upserts.isEmpty, s"nothing should be upserted: $patch")

  test("visibility flip while offline: dependency-invalidated child rows are deleted"):
    // Tail says project1 was touched; current state has it (and its task) in org B — out of the
    // viewer's scope. Both must appear as deletes even though the task row itself was never
    // touched: the viaRef dependency promotes it into the candidate set.
    val current = withActorUser(db(project1Org = orgB, project2Org = orgA))
    val patch = AppReadPolicy.catchUpPatch(
      actor = Some(userA),
      state = CommittedState(current, head, None),
      tail = List(fieldUpdated(projectEntity, project1, "orgId" -> orgB.value.asJson)),
      baseCursor = base,
      defs = defs
    )

    assertEquals(patch.deletes.getOrElse(projectEntity, Set.empty), Set(project1))
    assertEquals(patch.deletes.getOrElse(taskEntity, Set.empty), Set(task1))
    assert(!patch.upserts.contains(projectEntity), s"project1 must not be upserted: $patch")

  test("visibility flip while offline: dependency-invalidated child rows are upserted"):
    val current = withActorUser(db(project1Org = orgA, project2Org = orgB))
    val patch = AppReadPolicy.catchUpPatch(
      actor = Some(userA),
      state = CommittedState(current, head, None),
      tail = List(fieldUpdated(projectEntity, project1, "orgId" -> orgA.value.asJson)),
      baseCursor = base,
      defs = defs
    )

    assert(patch.upserts.getOrElse(projectEntity, Map.empty).contains(project1))
    assert(patch.upserts.getOrElse(taskEntity, Map.empty).contains(task1))
    assert(!patch.upserts.getOrElse(taskEntity, Map.empty).contains(task2))

  test("rows hidden from the viewer never appear in upserts (no leak through catch-up)"):
    // org rows are ReadRule.hidden; touching one while offline must not ship it.
    val current = withActorUser(db(project1Org = orgA, project2Org = orgB))
    val patch = AppReadPolicy.catchUpPatch(
      actor = Some(userA),
      state = CommittedState(current, head, None),
      tail = List(fieldUpdated(orgEntity, orgA.toRef, "name" -> "Renamed Org".asJson)),
      baseCursor = base,
      defs = defs
    )

    assert(!patch.upserts.contains(orgEntity), s"hidden rows must not leak: $patch")
    // The no-op delete is fine (the client can't have the row), but it must not be an upsert.
    assertEquals(patch.deletes.getOrElse(orgEntity, Set.empty), Set(orgA.toRef))

  test("untouched, dependency-unrelated rows stay out of the patch"):
    val current = withActorUser(db(project1Org = orgA, project2Org = orgA))
    val patch = AppReadPolicy.catchUpPatch(
      actor = Some(userA),
      state = CommittedState(current, head, None),
      tail = List(fieldUpdated(taskEntity, task1, "title" -> "Renamed Task".asJson)),
      baseCursor = base,
      defs = defs
    )

    assertEquals(patch.upserts.getOrElse(taskEntity, Map.empty).keySet, Set(task1))
    assert(!patch.upserts.contains(projectEntity), s"projects were not affected: $patch")
    assert(!patch.upserts.getOrElse(taskEntity, Map.empty).contains(task2))

  test("system entity rows never appear even when touched"):
    val current = withActorUser(db(project1Org = orgA, project2Org = orgB))
    val patch = AppReadPolicy.catchUpPatch(
      actor = Some(userA),
      state = CommittedState(current, head, None),
      tail = List(fieldUpdated(EntityName("user"), userA.toRef, "email" -> "x@y.com".asJson)),
      baseCursor = base,
      defs = defs
    )

    assert(patch.isEmpty, s"system rows must never reach a catch-up patch: $patch")

  test("job and effect lifecycle events in the tail never reach a catch-up patch"):
    val current = withActorUser(db(project1Org = orgA, project2Org = orgB))
    val runtimeDefs = defs ++ SystemEntities.defs.map(entity => entity.name -> entity)
    val at = EventEnvelope(EventId("event-job"), Instant.EPOCH, TxnId("txn-job"))
    val patch = AppReadPolicy.catchUpPatch(
      actor = None,
      state = CommittedState(current, head, None),
      tail = List(
        Event.JobAttempted(at, RefTo[TrackedJob]("job-1"), 1, None, Instant.EPOCH, None),
        Event.EffectSkipped(at, RefTo[TrackedEffect]("effect-1"), "skipped", Instant.EPOCH)
      ),
      baseCursor = base,
      defs = runtimeDefs
    )

    assert(patch.isEmpty, s"job and effect rows must never reach a catch-up patch: $patch")

  test("clientReqIds of commands in the tail are carried on the patch"):
    val current = withActorUser(db(project1Org = orgA, project2Org = orgB))
    val invoked = Event.CommandInvoked(
      EventEnvelope(EventId("event-cmd"), Instant.EPOCH, TxnId("txn-cmd")),
      CommandName("rename_project"),
      Map.empty,
      Some(userA),
      ClientReqId("rid-offline-1")
    )
    val patch = AppReadPolicy.catchUpPatch(
      actor = Some(userA),
      state = CommittedState(current, head, None),
      tail = List(invoked, fieldUpdated(projectEntity, project1, "name" -> "X".asJson)),
      baseCursor = base,
      defs = defs
    )

    assertEquals(patch.clientReqIds, List(ClientReqId("rid-offline-1")))

  test("empty tail produces an empty patch"):
    val current = withActorUser(db(project1Org = orgA, project2Org = orgB))
    val patch = AppReadPolicy.catchUpPatch(
      actor = Some(userA),
      state = CommittedState(current, head, None),
      tail = Nil,
      baseCursor = base,
      defs = defs
    )
    assert(patch.isEmpty, s"no events → no patch content: $patch")

  private def withActorUser(base: RawDb): RawDb =
    withActiveMember(
      base + (EntityName("user") -> Map(
        userA.toRef -> Map(
          "id" -> userA.value.asJson,
          "createdAt" -> 0L.asJson,
          "updatedAt" -> 0L.asJson,
          "email" -> "user-a@x.com".asJson,
          "isActive" -> true.asJson,
          "scopes" -> PermissionScopes.empty.asJson
        )
      )),
      Email.unsafe("user-a@x.com")
    )

  private def db(project1Org: RefTo[Org], project2Org: RefTo[Org]): RawDb =
    Map(
      orgEntity -> Map(
        orgA.toRef -> row(orgA.toRef, "name" -> "Org A".asJson),
        orgB.toRef -> row(orgB.toRef, "name" -> "Org B".asJson)
      ),
      projectEntity -> Map(
        project1 -> row(project1, "orgId" -> project1Org.value.asJson, "name" -> "P1".asJson),
        project2 -> row(project2, "orgId" -> project2Org.value.asJson, "name" -> "P2".asJson)
      ),
      taskEntity -> Map(
        task1 -> row(task1, "projectId" -> project1.value.asJson, "title" -> "T1".asJson),
        task2 -> row(task2, "projectId" -> project2.value.asJson, "title" -> "T2".asJson)
      )
    )

  private def row(ref: Ref, fields: (String, Json)*): EntityInstance =
    Map(
      "id" -> ref.value.asJson,
      "createdAt" -> 0L.asJson,
      "updatedAt" -> 0L.asJson
    ) ++ fields

  private def fieldUpdated(entity: EntityName, ref: Ref, fields: (String, Json)*): Event =
    Event.FieldUpdated(
      eventEnvelope = EventEnvelope(EventId(s"event-${ref.value}"), Instant.EPOCH, TxnId("txn")),
      entity = entity,
      ref = ref,
      data = fields.toMap,
      version = Version(1)
    )

  private def entityDeleted(entity: EntityName, ref: Ref): Event =
    Event.EntityDeleted(
      eventEnvelope =
        EventEnvelope(EventId(s"event-del-${ref.value}"), Instant.EPOCH, TxnId("txn")),
      entity = entity,
      ref = ref,
      version = Version(1)
    )
