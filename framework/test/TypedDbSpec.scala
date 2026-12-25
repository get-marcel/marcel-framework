package marcel.test

import java.time.Instant

import io.circe.Json
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.read.*
import munit.FunSuite

/** Covers `TypedDb[Schema]` label dispatch via `Dynamic` + macro: `tdb.users` resolves to a
  * precisely-typed `EntityView[User]`, queries return decoded `User` directly (no `Entity[A]`
  * wrapper), and `RefTo[E]` enforces cross-entity safety at compile time.
  *
  * Entities now declare framework fields (id/createdAt/updatedAt) explicitly — the `MarcelEntity`
  * macro validates them at derivation. Fixture instance maps populate the same fields so decoding
  * produces fully-formed values.
  */
class TypedDbSpec extends FunSuite:

  case class User(
      id: RefTo[User],
      createdAt: Instant,
      updatedAt: Instant,
      email: String,
      active: Boolean
  ) extends Entity[User] derives MarcelCodec, MarcelEntity

  case class Project(
      id: RefTo[Project],
      createdAt: Instant,
      updatedAt: Instant,
      name: String,
      ownerId: RefTo[User]
  ) extends Entity[Project] derives MarcelCodec, MarcelEntity:
    def owner(using db: TypedDb[Any]): Option[User] = ownerId.resolve

  type Schema = (projects: Project, users: User)

  private val aliceRef = Ref("user-alice")
  private val bobRef = Ref("user-bob")
  private val projRef = Ref("project-a")

  /** Builds an entity instance map populated with the framework fields the projection would inject
    * at write time. Tests use this to skip the runtime/projection layers and exercise the read path
    * directly.
    */
  private def inst(rowRef: Ref, extra: (String, Json)*): Map[String, Json] =
    Map(
      "id" -> Json.fromString(rowRef.value),
      "createdAt" -> Json.fromLong(0L),
      "updatedAt" -> Json.fromLong(0L),
      EntityRecord.CreatedAtField -> Json.fromLong(0L),
      EntityRecord.UpdatedAtField -> Json.fromLong(0L)
    ) ++ extra

  private val db: RawDb = Map(
    EntityName("user") -> Map(
      aliceRef -> inst(aliceRef, "email" -> "alice@x.com".asJson, "active" -> true.asJson),
      bobRef -> inst(bobRef, "email" -> "bob@x.com".asJson, "active" -> false.asJson)
    ),
    EntityName("project") -> Map(
      projRef -> inst(projRef, "name" -> "Marcel".asJson, "ownerId" -> aliceRef.value.asJson)
    )
  )

  test("tdb.users.all returns List[User] (no Entity wrapper)"):
    val tdb = TypedDb.detached[Schema](db)
    val users: List[User] = tdb.users.all
    assertEquals(users.map(_.email).toSet, Set("alice@x.com", "bob@x.com"))

  test("tdb.projects.all returns List[Project]"):
    val tdb = TypedDb.detached[Schema](db)
    val projects: List[Project] = tdb.projects.all
    assertEquals(projects.map(_.name), List("Marcel"))

  test("decoded User carries id field populated from the instance map"):
    val tdb = TypedDb.detached[Schema](db)
    val alice = tdb.users.find(RefTo[User](aliceRef.value)).get
    assertEquals(alice.id, RefTo[User](aliceRef.value))

  test("tdb.users.find with a typed RefTo[User] returns the user"):
    val tdb = TypedDb.detached[Schema](db)
    val refTo: RefTo[User] = RefTo(aliceRef.value)
    val u: Option[User] = tdb.users.find(refTo)
    assertEquals(u.map(_.email), Some("alice@x.com"))

  test("tdb.users.findByRef with an untyped Ref also works"):
    val tdb = TypedDb.detached[Schema](db)
    val u: Option[User] = tdb.users.findByRef(bobRef)
    assertEquals(u.map(_.email), Some("bob@x.com"))

  test("tdb.users.where filters by predicate on the decoded value"):
    val tdb = TypedDb.detached[Schema](db)
    val active: List[User] = tdb.users.where(_.active)
    assertEquals(active.map(_.email), List("alice@x.com"))

  test("tdb.users.findOrReject returns Right for a known typed ref"):
    val tdb = TypedDb.detached[Schema](db)
    val r = tdb.users.findOrReject(RefTo[User](aliceRef.value), code = "USER_NOT_FOUND")
    assertEquals(r.map(_.email), Right("alice@x.com"))

  test("tdb.users.findOrReject returns Reference error for unknown ref"):
    val tdb = TypedDb.detached[Schema](db)
    val r = tdb.users.findOrReject(RefTo[User]("bogus"), code = "USER_NOT_FOUND")
    assert(r.isLeft)
    r.swap.foreach { e =>
      assert(e.isInstanceOf[OperationError.Reference])
      assertEquals(OperationError.code(e), "USER_NOT_FOUND")
    }

  test("tdb.projects.find — owner ref from a project resolves via tdb.users"):
    val tdb = TypedDb.detached[Schema](db)
    val proj = tdb.projects.find(RefTo[Project](projRef.value)).get
    val owner = tdb.users.find(proj.ownerId).get
    assertEquals(owner.email, "alice@x.com")

  test("as reads the same rows at the same basis through another schema"):
    val positioned = CommittedState(db, EventId("cursor-1"), None).db
    val typed: TypedDb[Schema] = positioned.as[Schema]
    assertEquals(typed.basis, DbBasis.At(EventId("cursor-1")))
    assertEquals(typed.users.all.map(_.email).toSet, Set("alice@x.com", "bob@x.com"))

  test("a detached db sits at no log position"):
    assertEquals(TypedDb.detached[Schema](db).basis, DbBasis.Detached)

  test("count and count(p)"):
    val tdb = TypedDb.detached[Schema](db)
    assertEquals(tdb.users.count, 2)
    assertEquals(tdb.users.count(_.active), 1)

  test("entityDef escape hatch — read the underlying schema name"):
    val tdb = TypedDb.detached[Schema](db)
    assertEquals(tdb.users.entityDef.name, EntityName("user"))
    assertEquals(tdb.projects.entityDef.name, EntityName("project"))

  //
  // Every `tdb.users` above is a `selectDynamic("users")` the compiler rewrote. These call it
  // explicitly so its own contract — the label maps to that schema slot, and the static type comes
  // out precise rather than `Any` — is asserted rather than merely relied upon.

  test("selectDynamic('users') returns a statically precise EntityView[User]"):
    val tdb = TypedDb.detached[Schema](db)
    // Typed annotation, not inference: `selectDynamic` is declared to return `Any`, so this only
    // compiles because the macro recovers the precise type through `transparent inline`.
    val view: EntityView[User] = tdb.selectDynamic("users")
    assertEquals(view.entityDef.name, EntityName("user"))
    assertEquals(view.all.map(_.email).toSet, Set("alice@x.com", "bob@x.com"))

  test("selectDynamic resolves each label to its own schema slot"):
    val tdb = TypedDb.detached[Schema](db)
    val projects: EntityView[Project] = tdb.selectDynamic("projects")
    assertEquals(projects.all.map(_.name), List("Marcel"))

  test("selectDynamic and the dotted form are the same call"):
    val tdb = TypedDb.detached[Schema](db)
    assertEquals(tdb.selectDynamic("users").all, tdb.users.all)

  test("selectDynamic on an empty projection yields an empty view, not a failure"):
    val empty: EntityView[User] = TypedDb.detached[Schema](Map.empty).selectDynamic("users")
    assertEquals(empty.all, Nil)

  test("a label the schema does not declare is a compile error"):
    val errors = compiletime.testing.typeCheckErrors(
      """marcel.read.TypedDb.detached[Schema](Map.empty).invoices"""
    )
    assertEquals(errors.map(_.message.contains("has no entity 'invoices'")), List(true))
