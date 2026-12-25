package marcel.test

import java.time.Instant

import io.circe.Json
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.values.*
import marcel.test.AppAccessFixtures.withActiveMember
import munit.FunSuite

/** Covers the `ReadPredicate` AST: the WS-staleness class it kills (the load-bearing repro),
  * derived multi-hop invalidation, auth-context inference, optional-ref semantics, and the rendered
  * visibility report strings.
  */
class ReadPredicateSpec extends FunSuite:

  case class Org(
      id: RefTo[Org],
      createdAt: Instant,
      updatedAt: Instant,
      open: Boolean
  ) extends Entity[Org] derives MarcelCodec, MarcelEntity

  case class Project(
      id: RefTo[Project],
      createdAt: Instant,
      updatedAt: Instant,
      orgId: RefTo[Org],
      shared: Boolean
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

  case class Doc(
      id: RefTo[Doc],
      createdAt: Instant,
      updatedAt: Instant,
      projectId: Option[RefTo[Project]],
      label: String
  ) extends Entity[Doc] derives MarcelCodec, MarcelEntity:
    def project(using db: TypedDb[Any]): Option[Project] = projectId.flatMap(_.resolve)

  type Schema = (orgs: Org, projects: Project, tasks: Task, docs: Doc)

  private val orgEntity = EntityName("org")
  private val projectEntity = EntityName("project")
  private val taskEntity = EntityName("task")
  private val docEntity = EntityName("doc")

  private val org1 = RefTo[Org]("org-1")
  private val project1 = RefTo[Project]("project-1")
  private val task1 = Ref("task-1")
  private val doc1 = Ref("doc-1")

  private val defs: Map[EntityName, EntityDef[?]] =
    Map(
      orgEntity -> MarcelEntity.of[Org],
      projectEntity -> MarcelEntity.of[Project],
      taskEntity -> MarcelEntity.of[Task],
      docEntity -> MarcelEntity.of[Doc]
    )

  private def row(ref: Ref, fields: (String, Json)*): EntityInstance =
    Map(
      "id" -> ref.value.asJson,
      "createdAt" -> 0L.asJson,
      "updatedAt" -> 0L.asJson
    ) ++ fields

  private def db(orgOpen: Boolean = true, projectShared: Boolean = true): RawDb =
    Map(
      orgEntity -> Map(org1.toRef -> row(org1.toRef, "open" -> orgOpen.asJson)),
      projectEntity -> Map(
        project1.toRef -> row(
          project1.toRef,
          "orgId" -> org1.value.asJson,
          "shared" -> projectShared.asJson
        )
      ),
      taskEntity -> Map(
        task1 -> row(task1, "projectId" -> project1.value.asJson, "title" -> "t".asJson)
      )
    )

  private def projectSharedChanged(shared: Boolean): Event =
    Event.FieldUpdated(
      eventEnvelope = EventEnvelope(EventId("event-shared"), Instant.EPOCH, TxnId("txn-shared")),
      entity = projectEntity,
      ref = project1.toRef,
      data = Map("shared" -> shared.asJson),
      version = Version(1)
    )

  private def orgOpenChanged(open: Boolean): Event =
    Event.FieldUpdated(
      eventEnvelope = EventEnvelope(EventId("event-open"), Instant.EPOCH, TxnId("txn-open")),
      entity = orgEntity,
      ref = org1.toRef,
      data = Map("open" -> open.asJson),
      version = Version(1)
    )

  /** Policy whose Task rule is built by the caller — everything else public, so the tests isolate
    * the task rule's behavior.
    */
  private def policyWithTaskRule(
      taskRule: ReadRule[Schema, Unit, Task]
  ): ReadPolicy.Aux[Schema, Unit] =
    new ReadPolicy[Schema]:
      type AuthContext = Unit
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Schema]): Unit = ()
      def rules: ReadRules[Schema, Unit] =
        ReadRules.unsafePartial[Schema, Unit](
          ReadRuleEntry.of[Schema, Unit, Org](ReadRule.public),
          ReadRuleEntry.of[Schema, Unit, Project](ReadRule.public),
          ReadRuleEntry.of[Schema, Unit, Doc](ReadRule.public),
          ReadRuleEntry.of(taskRule)
        )

  private def patchFor(
      policy: ReadPolicy.Aux[Schema, Unit],
      before: RawDb,
      after: RawDb,
      event: Event
  ): (DbPatch, VisibleState) =
    val (authContext, visible) = policy.visibleState(None, TypedDb.detached(before), defs)
    val (patch, _, nextVisible) = policy.patchForCommit(
      actor = None,
      previousAuthContext = authContext,
      previous = visible,
      commit = Commit(List(event), before, after, EventId("base"), EventId("cursor")),
      defs = defs
    )
    (patch, nextVisible)

  // The load-bearing staleness repro
  // Both policies express the same rule: "a task is visible while its project is shared".
  // Policy A hides the cross-row read inside an opaque lambda and (falsely) asserts
  // selfRowOnly — this IS yesterday's forgotten-`invalidatedBy` bug, now at least spelled
  // out at the declaration site. Policy B says the same thing through viaRef with ZERO
  // invalidation declared anywhere.

  private val opaqueLyingRule: ReadRule[Schema, Unit, Task] =
    ReadRule.unsafeOpaque[Schema, Unit, Task](
      invalidation = Invalidation.selfRowOnly,
      dependsOnAuthContext = false
    ) { (task, ctx) =>
      ctx.db.view[Project].find(task.projectId).exists(_.shared)
    }

  private val viaRefRule: ReadRule[Schema, Unit, Task] =
    ReadRule.fromPredicate(
      ReadPredicate.viaRef[Schema, Unit, Task, Project](_.projectId)(
        ReadPredicate.where(_.shared)
      )
    )

  test("opaque lambda lying about its cross-row read reproduces the WS staleness bug"):
    val before = db(projectShared = true)
    val after = db(projectShared = false)
    val (patch, nextVisible) =
      patchFor(policyWithTaskRule(opaqueLyingRule), before, after, projectSharedChanged(false))

    // The live patch MISSES the task delete: only the project row was touched, no dependency
    // edge exists, so the task never enters the candidate set...
    assertEquals(patch.deletes.getOrElse(taskEntity, Set.empty), Set.empty[Ref])
    assert(nextVisible.rows.contains(RowKey(taskEntity, task1)), "live state keeps the stale task")

    // ...while a fresh snapshot (page reload) correctly hides it. That divergence is the bug.
    val (_, fresh) =
      policyWithTaskRule(opaqueLyingRule).visibleState(None, TypedDb.detached(after), defs)
    assert(!fresh.rows.contains(RowKey(taskEntity, task1)), "fresh snapshot hides the task")

  test("viaRef emits the task delete with zero invalidation declared anywhere"):
    val before = db(projectShared = true)
    val after = db(projectShared = false)
    val (patch, nextVisible) =
      patchFor(policyWithTaskRule(viaRefRule), before, after, projectSharedChanged(false))

    assertEquals(patch.deletes.getOrElse(taskEntity, Set.empty), Set(task1))
    assert(!nextVisible.rows.contains(RowKey(taskEntity, task1)))

    val (_, fresh) =
      policyWithTaskRule(viaRefRule).visibleState(None, TypedDb.detached(after), defs)
    assertEquals(nextVisible.rows.keySet, fresh.rows.keySet, "live state matches fresh snapshot")

  test("viaRef emits the task upsert on the reveal direction (false -> true)"):
    val before = db(projectShared = false)
    val after = db(projectShared = true)
    val (patch, nextVisible) =
      patchFor(policyWithTaskRule(viaRefRule), before, after, projectSharedChanged(true))

    assert(patch.upserts.getOrElse(taskEntity, Map.empty).contains(task1))
    assert(nextVisible.rows.contains(RowKey(taskEntity, task1)))

  // Nested hops: task -> project -> org

  private val nestedRule: ReadRule[Schema, Unit, Task] =
    ReadRule.fromPredicate(
      ReadPredicate.viaRef[Schema, Unit, Task, Project](_.projectId)(
        ReadPredicate.viaRef[Schema, Unit, Project, Org](_.orgId)(
          ReadPredicate.where(_.open)
        )
      )
    )

  test("nested viaRef: touching only the org row repatches the task two hops away"):
    val before = db(orgOpen = true)
    val after = db(orgOpen = false)
    val (patch, nextVisible) =
      patchFor(policyWithTaskRule(nestedRule), before, after, orgOpenChanged(false))

    assertEquals(patch.deletes.getOrElse(taskEntity, Set.empty), Set(task1))
    assert(!nextVisible.rows.contains(RowKey(taskEntity, task1)))

  test("nested viaRef: reveal direction upserts the task when the org reopens"):
    val before = db(orgOpen = false)
    val after = db(orgOpen = true)
    val (patch, _) =
      patchFor(policyWithTaskRule(nestedRule), before, after, orgOpenChanged(true))

    assert(patch.upserts.getOrElse(taskEntity, Map.empty).contains(task1))

  // dependsOnAuthContext inference

  test("auth(...) node infers dependsOnAuthContext = true; pure nodes infer false"):
    val pure = ReadRule.fromPredicate(
      ReadPredicate.where[Schema, Unit, Task](_ => true)
    )
    val withAuth = ReadRule.fromPredicate(
      ReadPredicate.auth[Schema, Unit, Task]((_, _) => true)
    )
    val nestedAuth = ReadRule.fromPredicate(
      ReadPredicate.viaRef[Schema, Unit, Task, Project](_.projectId)(
        ReadPredicate.auth((_, _) => true)
      )
    )
    val combined = ReadRule.fromPredicate(
      ReadPredicate
        .where[Schema, Unit, Task](_ => true)
        .or(ReadPredicate.auth((_, _) => true))
    )
    assertEquals(pure.dependsOnAuthContext, false)
    assertEquals(withAuth.dependsOnAuthContext, true)
    assertEquals(nestedAuth.dependsOnAuthContext, true)
    assertEquals(combined.dependsOnAuthContext, true)

  // requireScope: scope grants must repatch live connections

  private val userA = RefTo[User]("user-a")

  private def userRow(scopes: PermissionScopes): EntityInstance =
    Map(
      "id" -> userA.value.asJson,
      "createdAt" -> 0L.asJson,
      "updatedAt" -> 0L.asJson,
      "email" -> "user-a@x.com".asJson,
      "isActive" -> true.asJson,
      "scopes" -> scopes.asJson
    )

  private val billingView = PermissionScope("billing:view")

  test("requireScope: granting the scope on the actor's user row repatches gated rows"):
    val scopedRule: ReadRule[Schema, Unit, Task] =
      ReadRule.fromPredicate(ReadPredicate.requireScope[Schema, Unit, Task](billingView))
    val policy = policyWithTaskRule(scopedRule)
    val userEntity = EntityName("user")
    val member = Email.unsafe("user-a@x.com")
    val before = withActiveMember(
      db() + (userEntity -> Map(userA.toRef -> userRow(PermissionScopes.empty))),
      member
    )
    val after = withActiveMember(
      db() + (userEntity -> Map(
        userA.toRef -> userRow(PermissionScopes.empty.grant(List(billingView)))
      )),
      member
    )
    val scopeGranted = Event.FieldUpdated(
      eventEnvelope = EventEnvelope(EventId("event-grant"), Instant.EPOCH, TxnId("txn-grant")),
      entity = userEntity,
      ref = userA.toRef,
      data = Map("scopes" -> PermissionScopes.empty.grant(List(billingView)).asJson),
      version = Version(1)
    )

    val (authContext, visible) = policy.visibleState(Some(userA), TypedDb.detached(before), defs)
    assert(!visible.rows.contains(RowKey(taskEntity, task1)), "no scope yet -> task hidden")

    val (patch, _, nextVisible) = policy.patchForCommit(
      actor = Some(userA),
      previousAuthContext = authContext,
      previous = visible,
      commit = Commit(List(scopeGranted), before, after, EventId("base-g"), EventId("cursor-g")),
      defs = defs
    )

    assert(
      patch.upserts.getOrElse(taskEntity, Map.empty).contains(task1),
      s"scope grant must reveal the gated row on the live connection; got $patch"
    )
    assert(nextVisible.rows.contains(RowKey(taskEntity, task1)))

  // viaRefOptional

  private def docDb(withProject: Boolean, projectShared: Boolean = true): RawDb =
    val docFields =
      if withProject then List("projectId" -> project1.value.asJson, "label" -> "d".asJson)
      else List("projectId" -> Json.Null, "label" -> "d".asJson)
    db(projectShared = projectShared) +
      (docEntity -> Map(doc1 -> row(doc1, docFields*)))

  private val optionalRule: ReadRule[Schema, Unit, Doc] =
    ReadRule.fromPredicate(
      ReadPredicate.viaRefOptional[Schema, Unit, Doc, Project](_.projectId)(
        ReadPredicate.where(_.shared)
      )
    )

  private def docPolicy(rule: ReadRule[Schema, Unit, Doc]): ReadPolicy.Aux[Schema, Unit] =
    new ReadPolicy[Schema]:
      type AuthContext = Unit
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Schema]): Unit = ()
      def rules: ReadRules[Schema, Unit] =
        ReadRules.unsafePartial[Schema, Unit](
          ReadRuleEntry.of[Schema, Unit, Org](ReadRule.public),
          ReadRuleEntry.of[Schema, Unit, Project](ReadRule.public),
          ReadRuleEntry.of[Schema, Unit, Task](ReadRule.public),
          ReadRuleEntry.of(rule)
        )

  test("viaRefOptional: absent ref means hidden"):
    val (_, visible) =
      docPolicy(optionalRule).visibleState(
        None,
        TypedDb.detached(docDb(withProject = false)),
        defs
      )
    assert(!visible.rows.contains(RowKey(docEntity, doc1)))

  test("viaRefOptional: present ref delegates to the inner predicate"):
    val policy = docPolicy(optionalRule)
    val (_, sharedVisible) =
      policy.visibleState(
        None,
        TypedDb.detached(docDb(withProject = true, projectShared = true)),
        defs
      )
    assert(sharedVisible.rows.contains(RowKey(docEntity, doc1)))
    val (_, unsharedVisible) =
      policy.visibleState(
        None,
        TypedDb.detached(docDb(withProject = true, projectShared = false)),
        defs
      )
    assert(!unsharedVisible.rows.contains(RowKey(docEntity, doc1)))

  test("viaRefOptional: .or(where(absent)) opens unparented rows"):
    val openWhenUnparented = ReadRule.fromPredicate(
      ReadPredicate
        .viaRefOptional[Schema, Unit, Doc, Project](_.projectId)(
          ReadPredicate.where(_.shared)
        )
        .or(ReadPredicate.where(_.projectId.isEmpty))
    )
    val (_, visible) =
      docPolicy(openWhenUnparented).visibleState(
        None,
        TypedDb.detached(docDb(withProject = false)),
        defs
      )
    assert(visible.rows.contains(RowKey(docEntity, doc1)))

  // Rendered visibility report

  test("render: predicate rules produce legible report lines"):
    assertEquals(viaRefRule.rendered, "via projectId -> project[where(<row condition>)]")
    assertEquals(
      nestedRule.rendered,
      "via projectId -> project[via orgId -> org[where(<row condition>)]]"
    )
    assertEquals(
      ReadRule
        .fromPredicate(
          ReadPredicate
            .authenticated[Schema, Unit, Task]
            .or(ReadPredicate.requireScope(PermissionScope("billing:view")))
        )
        .rendered,
      "(authenticated OR requireScope(billing:view))"
    )

  test("selector macro rejects non-field lambdas in sameUser/viaRef"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.policy.*
      import marcel.read.*
      case class Row(id: RefTo[Row], createdAt: Instant, updatedAt: Instant, ownerId: RefTo[User])
          extends Entity[Row] derives MarcelCodec, MarcelEntity:
        def owner(using db: TypedDb[Any]): Option[User] = ownerId.resolve
      val bad = ReadPredicate.sameUser[Any, Unit, Row](r => RefTo[User](r.ownerId.value))
    """)
    assert(errors.nonEmpty, "expected a computed selector to fail compilation")
    assert(
      errors.map(_.message).mkString.contains("selected directly"),
      s"error should point at the _.field convention, got: ${errors.map(_.message)}"
    )

  test("render: presets and opaque rules say what they are"):
    assertEquals(ReadRule.public[Schema, Unit, Task].rendered, "public")
    assertEquals(ReadRule.hidden[Schema, Unit, Task].rendered, "hidden")
    assertEquals(ReadRule.authenticated[Schema, Unit, Task].rendered, "authenticated")
    assertEquals(opaqueLyingRule.rendered, "UNSAFE OPAQUE (self-row only)")
    val declared = ReadRule.unsafeOpaque[Schema, Unit, Task](
      invalidation = Invalidation.byRef(_.projectId),
      dependsOnAuthContext = false
    )((_, _) => true)
    assertEquals(declared.rendered, "UNSAFE OPAQUE (invalidated by: project)")

  test("describeVisibility: unlisted entities get the fail-open/fail-closed verdict"):
    val closed = ReadRules.unsafePartial[Schema, Unit]()
    assertEquals(closed.describeVisibility(taskEntity), "hidden (unlisted)")
    val open = ReadRules.unsafeAllowAll[Schema, Unit]
    assertEquals(
      open.describeVisibility(taskEntity),
      "VISIBLE TO EVERYONE (unlisted, fail-open policy)"
    )
