package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.*
import marcel.values.*
import marcel.testkit.*
import munit.FunSuite

class TestDbSpec extends FunSuite:

  type Schema = (projects: Project, tasks: Task, notes: Note)
  type Db = TypedDb[Schema]

  case class Project(
      id: RefTo[Project],
      createdAt: Instant,
      updatedAt: Instant,
      name: String
  ) extends Entity[Project] derives MarcelCodec, MarcelEntity:
    // Back-ref accessor required by the schema-entities lint (Project is a ref target of Task).
    def tasks(using db: Db): List[Task] =
      db.tasks.where(_.projectId == this.id)

  // `parentId` is a self-ref (Task → Task): the lint exempts self-refs, and our runtime check
  // still validates it — exercised by the optional-ref tests below.
  case class Task(
      id: RefTo[Task],
      createdAt: Instant,
      updatedAt: Instant,
      title: String,
      projectId: RefTo[Project],
      parentId: Option[RefTo[Task]]
  ) extends Entity[Task] derives MarcelCodec, MarcelEntity:
    // Resolved accessors required by the entity macro (one per RefTo field).
    def project(using db: Db): Option[Project] = projectId.resolve
    def parent(using db: Db): Option[Task] = parentId.resolve

  // `authorId` points at the framework's `User`, which no app `Schema` declares.
  case class Note(
      id: RefTo[Note],
      createdAt: Instant,
      updatedAt: Instant,
      text: String,
      authorId: RefTo[User]
  ) extends Entity[Note] derives MarcelCodec, MarcelEntity:
    def author(using db: Db): Option[User] = authorId.resolve

  private val p1 =
    Project(RefTo("p1"), Instant.ofEpochMilli(1L), Instant.ofEpochMilli(1L), "Launch")
  private val t1 = Task(
    RefTo("t1"),
    Instant.ofEpochMilli(2L),
    Instant.ofEpochMilli(2L),
    "Draft",
    RefTo("p1"),
    None
  )
  private val u1 =
    User(
      RefTo("u1"),
      Instant.EPOCH,
      Instant.EPOCH,
      Email.unsafe("u1@x.com"),
      isActive = true,
      PermissionScopes.empty
    )
  private val n1 =
    Note(RefTo("n1"), Instant.ofEpochMilli(3L), Instant.ofEpochMilli(3L), "Hello", RefTo("u1"))

  // Happy path

  test("TestDb.of: resolvable refs build a consistent Db"):
    val db = TestDb.of[Schema](row(p1), row(t1))
    assertEquals(db.projects.all.map(_.name), List("Launch"))
    assertEquals(db.tasks.find(t1.id).map(_.title), Some("Draft"))
    assertEquals(db.tasks.find(t1.id).map(_.projectId), Some(RefTo[Project]("p1")))

  test("TestDb.of: a ref to the system entity User resolves against a seeded user row"):
    val db = TestDb.of[Schema](row(u1), row(n1))
    assertEquals(db.notes.find(n1.id).map(_.authorId), Some(RefTo[User]("u1")))
    assertEquals(Users.find(RefTo[User]("u1"))(using db).map(_.email), Some(u1.email))

  test("TestDb.of: a ref to a User that was never seeded is a dangling ref"):
    val err = intercept[TestDbError](TestDb.of[Schema](row(n1)))
    assert(clue(err.getMessage).contains("dangling ref 'u1' from note.authorId"))

  test("SystemEntities.merged: a framework definition wins over a same-named app definition"):
    val merged = SystemEntities.merged(List(MarcelEntity.of[User], MarcelEntity.of[Project]))
    assertEquals(merged.count(_.name == EntityName("user")), 1)
    assertEquals(merged.map(_.name), SystemEntities.defs.map(_.name) :+ EntityName("project"))

  test("SystemEntities.merged: an explicit system list is the one whose names win"):
    val systemDefs = List(MarcelEntity.of[User], MarcelEntity.of[Project])
    val merged =
      SystemEntities.merged(systemDefs, List(MarcelEntity.of[Project], MarcelEntity.of[Task]))
    assertEquals(
      merged.map(_.name),
      List(EntityName("user"), EntityName("project"), EntityName("task"))
    )
    assert(merged.exists(_ eq systemDefs(1)))

  test("TestDb.of: an unset optional ref is not a dangling ref"):
    // parentId = None → key absent after encode → skipped, same as the writer skips null.
    val db = TestDb.of[Schema](row(p1), row(t1))
    assertEquals(db.tasks.find(t1.id).flatMap(_.parentId), None)

  // Loud failures

  test("TestDb.of: a dangling required ref fails loudly"):
    val err = intercept[TestDbError](TestDb.of[Schema](row(t1))) // no project seeded
    assertEquals(err.problems.size, 1)
    assert(
      clue(err.getMessage).contains("dangling ref 'p1' from task.projectId"),
      "message should name the field and the missing ref"
    )

  test("TestDb.of: a dangling optional ref fails loudly when it IS set"):
    val orphan = t1.copy(parentId = Some(RefTo[Task]("missing")))
    val err = intercept[TestDbError](TestDb.of[Schema](row(p1), row(orphan)))
    assert(clue(err.getMessage).contains("task.parentId"))
    assert(clue(err.getMessage).contains("missing"))

  test("TestDb.of: duplicate ids fail loudly instead of silently overwriting"):
    val err = intercept[TestDbError](TestDb.of[Schema](row(p1), row(p1.copy(name = "Other"))))
    assert(clue(err.getMessage).contains("duplicate seed for project/p1"))

  test("TestDb.of: a row whose entity is off-schema fails loudly"):
    type Narrow = (projects: Project)
    val err = intercept[TestDbError](TestDb.of[Narrow](row(p1), row(t1)))
    assert(clue(err.getMessage).contains("entity 'task'"))

  // assertConsistent on a raw-built Db (the negative-test escape hatch, asserted)

  test("assertConsistent: passes on a consistent raw Db and returns it for chaining"):
    val raw = TypedDb.detached[Schema](
      Map(
        EntityName("project") -> Map(Ref("p1") -> encodeAsMap(p1)),
        EntityName("task") -> Map(Ref("t1") -> encodeAsMap(t1))
      )
    )
    assertEquals(raw.assertConsistent().projects.count, 1)

  test("assertConsistent: throws on a raw Db with a dangling ref"):
    val raw = TypedDb.detached[Schema](Map(EntityName("task") -> Map(Ref("t1") -> encodeAsMap(t1))))
    intercept[TestDbError](raw.assertConsistent())

  // DbConsistency.buildOrThrow — the assembly + check `TestDb.of` delegates to.
  //
  // Asserted DIRECTLY on the returned `RawDb` and on `TestDbError.problems`, never through
  // `TestDb.of` or the `expect*` helpers: this spec is the oracle for the testkit, so using the
  // testkit as its own oracle would make a mutual regression invisible.

  private val schemaDefs: List[EntityDef[?]] =
    List(MarcelEntity.of[Project], MarcelEntity.of[Task])

  test("buildOrThrow: rows are keyed by (entity, ref) with the encoded instance as the value"):
    val raw = DbConsistency.buildOrThrow(Seq(row(p1), row(t1)), schemaDefs)
    assertEquals(raw.keySet, Set(EntityName("project"), EntityName("task")))
    assertEquals(raw(EntityName("project")).keySet, Set(Ref("p1")))
    assertEquals(
      raw(EntityName("task"))(Ref("t1")).get("title").flatMap(_.asString),
      Some("Draft")
    )

  test("buildOrThrow: rows of the same entity merge into one slice"):
    val t2 = t1.copy(id = RefTo("t2"), title = "Second")
    val raw = DbConsistency.buildOrThrow(Seq(row(p1), row(t1), row(t2)), schemaDefs)
    assertEquals(raw(EntityName("task")).keySet, Set(Ref("t1"), Ref("t2")))

  test("buildOrThrow: no rows builds an empty Db rather than failing"):
    assertEquals(DbConsistency.buildOrThrow(Seq.empty[TestRow], schemaDefs), Map.empty: RawDb)

  test("buildOrThrow: the framework sort keys are injected next to the declared timestamps"):
    val raw = DbConsistency.buildOrThrow(Seq(row(p1)), schemaDefs)
    val instance = raw(EntityName("project"))(Ref("p1"))
    assertEquals(
      instance.get(EntityRecord.CreatedAtField).flatMap(_.asNumber).flatMap(_.toLong),
      Some(1L)
    )
    assertEquals(
      instance.get(EntityRecord.UpdatedAtField).flatMap(_.asNumber).flatMap(_.toLong),
      Some(1L)
    )

  test("buildOrThrow: a dangling ref is reported as DanglingRef naming field and target"):
    val err = intercept[TestDbError](DbConsistency.buildOrThrow(Seq(row(t1)), schemaDefs))
    assertEquals(
      err.problems,
      List(
        DbInconsistency.DanglingRef(
          EntityName("task"),
          Ref("t1"),
          "projectId",
          EntityName("project"),
          "p1"
        )
      )
    )

  test("buildOrThrow: a duplicate seed is reported with the number of colliding rows"):
    val err = intercept[TestDbError](
      DbConsistency.buildOrThrow(Seq(row(p1), row(p1.copy(name = "Other"))), schemaDefs)
    )
    assertEquals(
      err.problems,
      List(DbInconsistency.DuplicateSeed(EntityName("project"), Ref("p1"), 2))
    )

  test("buildOrThrow: an off-schema entity is reported as UnknownEntity"):
    val err = intercept[TestDbError](
      DbConsistency.buildOrThrow(Seq(row(p1), row(t1)), List(MarcelEntity.of[Project]))
    )
    assertEquals(err.problems, List(DbInconsistency.UnknownEntity(EntityName("task"))))

  test("buildOrThrow: every problem is reported at once, not one per run"):
    val orphan = t1.copy(id = RefTo("t9"), parentId = Some(RefTo[Task]("nowhere")))
    val err = intercept[TestDbError](
      DbConsistency.buildOrThrow(Seq(row(p1), row(p1), row(orphan)), schemaDefs)
    )
    assertEquals(
      err.problems.toSet,
      Set(
        DbInconsistency.DuplicateSeed(EntityName("project"), Ref("p1"), 2),
        DbInconsistency.DanglingRef(
          EntityName("task"),
          Ref("t9"),
          "parentId",
          EntityName("task"),
          "nowhere"
        )
      )
    )

  test("buildOrThrow: the rendered message counts the problems and lists each one"):
    val err = intercept[TestDbError](DbConsistency.buildOrThrow(Seq(row(t1)), schemaDefs))
    assertEquals(
      err.getMessage,
      "TestDb integrity check failed (1 problem):\n" +
        "  - dangling ref 'p1' from task.projectId (row task/t1) — no project with id 'p1' was seeded"
    )

  // expectOnly / expectRow — the decode-or-fail-loudly oracles every app test leans on.
  // Fixtures skip TestDb.of so the helper never validates itself.

  private def rawDbOf(slices: (EntityName, Map[Ref, EntityInstance])*): TypedDb[Schema] =
    TypedDb.detached[Schema](slices.toMap)

  private def projectSlice(rows: (Ref, EntityInstance)*): (EntityName, Map[Ref, EntityInstance]) =
    EntityName("project") -> rows.toMap

  private def projectRow(project: Project): (Ref, EntityInstance) =
    Ref(project.id.value) -> (encodeAsMap(project)
      + (EntityRecord.CreatedAtField -> Json.fromLong(project.createdAt.toEpochMilli))
      + (EntityRecord.UpdatedAtField -> Json.fromLong(project.updatedAt.toEpochMilli)))

  test("expectOnly: returns the decoded single row so its FIELDS can be asserted"):
    val db = rawDbOf(projectSlice(projectRow(p1)))
    assertEquals(db.expectOnly[Project].name, "Launch")
    assertEquals(db.expectOnly[Project].id, RefTo[Project]("p1"))

  test("expectOnly: an empty Db fails naming the entity and the 'persisted nothing' cause"):
    val err = intercept[AssertionError](rawDbOf().expectOnly[Project])
    assertEquals(
      err.getMessage,
      "expectOnly[project]: expected exactly 1 row, found none — " +
        "the command under test persisted nothing (rejected? wrong entity?)"
    )

  test("expectOnly: a seeded-but-empty slice fails the same way as a missing slice"):
    val err = intercept[AssertionError](rawDbOf(projectSlice()).expectOnly[Project])
    assert(clue(err.getMessage).contains("found none"))

  test("expectOnly: several rows fail listing the ids in sorted order"):
    val db = rawDbOf(projectSlice(projectRow(p1), projectRow(p1.copy(id = RefTo("p0")))))
    val err = intercept[AssertionError](db.expectOnly[Project])
    assertEquals(
      err.getMessage,
      "expectOnly[project]: expected exactly 1 row, found 2 (ids: p0, p1) — " +
        "use expectRow(id) or .view[A].where(...) instead"
    )

  test("expectOnly: a single row that does not decode fails as a shape mismatch, not as 'none'"):
    // Cardinality is checked on the RAW slice on purpose: counting DECODED rows would report
    // "found none" here and hide the real cause (the persisted shape drifted from the entity).
    val malformed = Ref("p1") -> Map("id" -> Json.fromString("p1"))
    val err = intercept[AssertionError](rawDbOf(projectSlice(malformed)).expectOnly[Project])
    assertEquals(
      err.getMessage,
      "expectOnly[project]: the single stored row failed to decode into project — " +
        "the persisted shape doesn't match the entity"
    )

  test("expectOnly: one valid row plus one malformed row is a cardinality failure, not a pass"):
    val malformed = Ref("p2") -> Map("id" -> Json.fromString("p2"))
    val db = rawDbOf(projectSlice(projectRow(p1), malformed))
    val err = intercept[AssertionError](db.expectOnly[Project])
    assert(clue(err.getMessage).contains("found 2"))

  test("expectRow(id): returns the decoded row with the given id, ignoring its siblings"):
    val db =
      rawDbOf(projectSlice(projectRow(p1), projectRow(p1.copy(id = RefTo("p2"), name = "Other"))))
    assertEquals(db.expectRow[Project]("p2").name, "Other")

  test("expectRow(id): a missing id fails listing the ids actually present"):
    val db = rawDbOf(projectSlice(projectRow(p1)))
    val err = intercept[AssertionError](db.expectRow[Project]("p9"))
    assertEquals(err.getMessage, "expectRow[project]('p9'): no such row — ids present: p1")

  test("expectRow(id): a missing id on an empty Db says so instead of listing nothing"):
    val err = intercept[AssertionError](rawDbOf().expectRow[Project]("p9"))
    assertEquals(err.getMessage, "expectRow[project]('p9'): no such row — no rows at all")

  test("expectRow(id): a row that exists but does not decode is a shape mismatch, not a miss"):
    val malformed = Ref("p1") -> Map("id" -> Json.fromString("p1"))
    val err = intercept[AssertionError](rawDbOf(projectSlice(malformed)).expectRow[Project]("p1"))
    assertEquals(
      err.getMessage,
      "expectRow[project]('p1'): the row exists but failed to decode into project — " +
        "the persisted shape doesn't match the entity"
    )

  test("expectRow(RefTo): the typed overload resolves the same row as the string one"):
    val db = rawDbOf(projectSlice(projectRow(p1)))
    assertEquals(db.expectRow[Project](p1.id), db.expectRow[Project]("p1"))

  test("expectRow(RefTo): a typed ref with no row fails naming that ref's value"):
    val err = intercept[AssertionError](rawDbOf().expectRow[Project](RefTo[Project]("ghost")))
    assert(clue(err.getMessage).contains("expectRow[project]('ghost')"))
