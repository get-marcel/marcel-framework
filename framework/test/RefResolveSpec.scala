package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.read.*
import munit.FunSuite

class RefResolveSpec extends FunSuite:

  // Test entity. `derives MarcelEntity` gives `given EntityDef[User]` automatically.
  case class User(
      id: RefTo[User],
      createdAt: Instant,
      updatedAt: Instant,
      name: String
  ) extends Entity[User] derives MarcelCodec, MarcelEntity

  // Schema with a single entity. The resolve extensions use `TypedDb[Any]` (covariance accepts
  // any concrete schema), but we still need a schema in the using clause.
  type Schema = (users: User)

  private def dbWith(users: User*): TypedDb[Schema] =
    val rows = users
      .map(u =>
        Ref(u.id.value) -> Map(
          "id" -> Json.fromString(u.id.value),
          "createdAt" -> Json.fromLong(u.createdAt.toEpochMilli),
          "updatedAt" -> Json.fromLong(u.updatedAt.toEpochMilli),
          "name" -> Json.fromString(u.name),
          // Framework-level createdAt/updatedAt fields read by `Db.all` ordering.
          EntityRecord.CreatedAtField -> Json.fromLong(u.createdAt.toEpochMilli),
          EntityRecord.UpdatedAtField -> Json.fromLong(u.updatedAt.toEpochMilli)
        )
      )
      .toMap
    TypedDb.detached[Schema](Map(EntityName("user") -> rows))

  private val empty: TypedDb[Schema] = TypedDb.detached[Schema](Map.empty)

  private val alice =
    User(RefTo[User]("u1"), Instant.ofEpochMilli(1L), Instant.ofEpochMilli(1L), "Alice")
  private val bob =
    User(RefTo[User]("u2"), Instant.ofEpochMilli(2L), Instant.ofEpochMilli(2L), "Bob")

  // RefTo[A].resolve

  test("RefTo[A].resolve: returns Some(value) when ref is in the db") {
    given TypedDb[Schema] = dbWith(alice, bob)
    assertEquals(alice.id.resolve, Some(alice))
    assertEquals(bob.id.resolve, Some(bob))
  }

  test("RefTo[A].resolve: returns None for dangling ref") {
    given TypedDb[Schema] = dbWith(alice)
    val dangling: RefTo[User] = RefTo[User]("does-not-exist")
    assertEquals(dangling.resolve, None)
  }

  test("RefTo[A].resolve: returns None against an empty db") {
    given TypedDb[Schema] = empty
    assertEquals(alice.id.resolve, None)
  }

  // Option[RefTo[A]].resolve

  test("Option[RefTo[A]].resolve: Some(ref) -> Some(value) when ref resolves") {
    given TypedDb[Schema] = dbWith(alice)
    val maybeRef: Option[RefTo[User]] = Some(alice.id)
    assertEquals(maybeRef.resolve, Some(alice))
  }

  test("Option[RefTo[A]].resolve: None -> None (no lookup attempted)") {
    given TypedDb[Schema] = dbWith(alice)
    val maybeRef: Option[RefTo[User]] = None
    assertEquals(maybeRef.resolve, None)
  }

  test("Option[RefTo[A]].resolve: Some(dangling) -> None") {
    given TypedDb[Schema] = dbWith(alice)
    val maybeRef: Option[RefTo[User]] = Some(RefTo[User]("ghost"))
    assertEquals(maybeRef.resolve, None)
  }

  // List[RefTo[A]].resolve

  test("List[RefTo[A]].resolve: maps every ref to its resolved value") {
    given TypedDb[Schema] = dbWith(alice, bob)
    val refs = List(alice.id, bob.id)
    assertEquals(refs.resolve, List(alice, bob))
  }

  test("List[RefTo[A]].resolve: skips dangling refs (does not throw, does not insert None)") {
    given TypedDb[Schema] = dbWith(alice)
    val refs = List(alice.id, RefTo[User]("ghost"), RefTo[User]("phantom"))
    assertEquals(refs.resolve, List(alice))
  }

  test("List[RefTo[A]].resolve: empty list -> empty result") {
    given TypedDb[Schema] = dbWith(alice)
    assertEquals(List.empty[RefTo[User]].resolve, Nil)
  }

  // Composition with handler (using Db) idiom

  test("composes inside a method that takes (using Db) — no extra binding ceremony") {
    def authorOf(maybeRef: Option[RefTo[User]])(using db: TypedDb[Schema]): Option[User] =
      maybeRef.resolve // db is found contextually; no `db.users.find(...)` ceremony

    given TypedDb[Schema] = dbWith(alice)
    assertEquals(authorOf(Some(alice.id)), Some(alice))
    assertEquals(authorOf(None), None)
  }
