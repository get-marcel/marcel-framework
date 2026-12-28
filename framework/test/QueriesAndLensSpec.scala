package marcel.test

import io.circe.{Codec, Json}
import marcel.core.*
import marcel.read.*
import marcel.write.*
import munit.FunSuite
import marcel.i18n.TestMessages

class QueriesAndLensSpec extends FunSuite:

  final case class User(name: String, age: Int) derives Codec.AsObject

  private val userDef: EntityDef[User] = EntityDef[User](EntityName("user"), Map.empty)
  private val ghostDef: EntityDef[User] = EntityDef[User](EntityName("ghost"), Map.empty)

  private def userInst(name: String, age: Int): EntityInstance =
    Map("name" -> Json.fromString(name), "age" -> Json.fromInt(age))

  private val db: RawDb = Map(
    EntityName("user") -> Map(
      Ref("u1") -> userInst("Alice", 30),
      Ref("u2") -> userInst("Bob", 25),
      Ref("u3") -> userInst("Carol", 40),
      Ref("broken") -> Map("name" -> Json.fromInt(123)) // decode fails -> filtered
    )
  )

  // queries.scala

  test("all: decoded entries; failures filtered out (lenient)") {
    val users = db.all(userDef)
    assertEquals(users.size, 3, "broken entry should be filtered out")
    assertEquals(users.map(_.value.name).toSet, Set("Alice", "Bob", "Carol"))
  }

  test("all: missing entity -> Nil") {
    assertEquals(db.all(ghostDef), Nil)
  }

  test("find: hit, miss-on-ref, miss-on-decode all behave correctly") {
    assertEquals(db.find(userDef, Ref("u1")), Some(User("Alice", 30)))
    assertEquals(db.find(userDef, Ref("missing")), None)
    assertEquals(db.find(ghostDef, Ref("x")), None)
    assertEquals(db.find(userDef, Ref("broken")), None) // decode fails
  }

  test("where: applies predicate over decoded values") {
    val olderThan28 = db.where(userDef)(_.age > 28)
    assertEquals(olderThan28.map(_.value.name).toSet, Set("Alice", "Carol"))
  }

  test("where: empty result when no row matches") {
    assertEquals(db.where(userDef)(_.age > 100), Nil)
  }

  test("count: with predicate / without predicate") {
    assertEquals(db.count(userDef)(), 3, "all decodable rows")
    assertEquals(db.count(userDef)(_.age >= 30), 2)
    assertEquals(db.count(ghostDef)(), 0)
  }

  test("EntityView.count: with a filter / without one") {
    val typed = TypedDb.detached[Any](db)
    assertEquals(typed.view(using userDef).count, 3, "all decodable rows")
    assertEquals(typed.view(using userDef).count(_.age >= 30), 2)
    assertEquals(typed.view(using ghostDef).count, 0)
  }

  test("Map.as[A]: decode an event-data shape into a case class") {
    val data: Map[String, Json] = Map(
      "name" -> Json.fromString("Z"),
      "age" -> Json.fromInt(99)
    )
    assertEquals(data.as[User], Right(User("Z", 99)))
  }

  test("Map.as[A]: decode failure -> Left with message") {
    val bad: Map[String, Json] = Map("name" -> Json.fromString("Z")) // missing age
    bad.as[User] match
      case Left(_) => ()
      case Right(_) => fail("expected Left for missing field")
  }

  private val tinyDb: RawDb = Map(
    EntityName("user") -> Map(
      Ref("u1") -> Map("name" -> Json.fromString("Alice"), "age" -> Json.fromInt(30))
    ),
    EntityName("post") -> Map(
      Ref("p1") -> Map("title" -> Json.fromString("hi"))
    )
  )

  test("Lens.view: empty lens is identity") {
    assertEquals(Lens.view(tinyDb, Lens()), tinyDb)
  }

  test("Lens.view: entityRenames moves keys; values intact") {
    val out =
      Lens.view(tinyDb, Lens(entityRenames = Map(EntityName("user") -> EntityName("person"))))
    assert(out.contains(EntityName("person")))
    assert(!out.contains(EntityName("user")))
    assertEquals(
      out(EntityName("person"))(Ref("u1")).get("name").flatMap(_.asString),
      Some("Alice")
    )
    // post not renamed -> stays
    assert(out.contains(EntityName("post")))
  }

  test("Lens.view: fieldRenames rewrites field keys within the entity") {
    val out = Lens.view(
      tinyDb,
      Lens(fieldRenames = Map(EntityName("user") -> Map("name" -> "fullName")))
    )
    val u1 = out(EntityName("user"))(Ref("u1"))
    assert(u1.contains("fullName"))
    assert(!u1.contains("name"))
    assertEquals(u1("fullName").asString, Some("Alice"))
    // unrenamed field stays
    assertEquals(u1("age").asNumber.flatMap(_.toInt), Some(30))
  }

  test("Lens.view: combination — fields keyed by ORIGINAL entity name (lookup is pre-rename)") {
    val out = Lens.view(
      tinyDb,
      Lens(
        entityRenames = Map(EntityName("user") -> EntityName("person")),
        fieldRenames = Map(EntityName("user") -> Map("name" -> "fullName"))
      )
    )
    // Entity is now "person", but the field rename map was keyed by the ORIGINAL "user".
    val u1 = out(EntityName("person"))(Ref("u1"))
    assert(u1.contains("fullName"))
    assert(!u1.contains("name"))
  }

  test("Lens.view: field NOT listed in renames passes through unchanged") {
    val out = Lens.view(
      tinyDb,
      Lens(fieldRenames = Map(EntityName("user") -> Map("name" -> "fullName")))
    )
    assertEquals(
      out(EntityName("user"))(Ref("u1")).get("age").flatMap(_.asNumber).flatMap(_.toInt),
      Some(30)
    )
  }

  // allByRef — the ref-keyed twin of `all`

  test("allByRef keys every decodable row by its ref") {
    val byRef = db.allByRef(userDef)
    assertEquals(byRef.keySet, Set(Ref("u1"), Ref("u2"), Ref("u3")))
    assertEquals(byRef(Ref("u2")).value.name, "Bob")
  }

  test("allByRef drops undecodable rows, exactly like all") {
    assertEquals(db.allByRef(userDef).size, db.all(userDef).size)
    assertEquals(db.allByRef(userDef).get(Ref("broken")), None)
  }

  test("allByRef on a missing entity is the empty map") {
    assertEquals(db.allByRef(ghostDef), Map.empty[Ref, EntityRecord[User]])
  }

  test("allByRef carries the same records `all` produced, not fresh decodes") {
    val byRef = db.allByRef(userDef)
    db.all(userDef).foreach { record =>
      assertEquals(byRef.get(record.ref).map(_.value), Some(record.value))
    }
  }

  test("allByRef memoizes on snapshot identity, returning the same map instance") {
    assert(db.allByRef(userDef) eq db.allByRef(userDef))
  }

  // findByRefTo — the typed-ref lookup

  test("findByRefTo returns the decoded value for a known typed ref") {
    assertEquals(db.findByRefTo(userDef, RefTo[User]("u1")).map(_.name), Some("Alice"))
  }

  test("findByRefTo returns None for a ref that is not in the table") {
    assertEquals(db.findByRefTo(userDef, RefTo[User]("nope")), None)
  }

  test("findByRefTo returns None for a present but undecodable row") {
    assertEquals(db.findByRefTo(userDef, RefTo[User]("broken")), None)
  }

  test("findByRefTo returns None for every ref of an entity with no rows") {
    assertEquals(db.findByRefTo(ghostDef, RefTo[User]("u1")), None)
  }

  test("findByRefTo agrees with the untyped find on the same ref") {
    assertEquals(db.findByRefTo(userDef, RefTo[User]("u3")), db.find(userDef, Ref("u3")))
  }

  // findByRefToOrReject — the Reference-error form

  test("findByRefToOrReject returns the value for a resolvable ref") {
    assertEquals(
      db.findByRefToOrReject(userDef, RefTo[User]("u2"), "NO_USER").map(_.name),
      Right("Bob")
    )
  }

  test("findByRefToOrReject names the entity in its generated message, through the catalog") {
    // The generated sentence is a framework TEMPLATE with the entity as an argument, not a Scala
    // interpolation: a concatenated one could never be translated.
    assertEquals(
      db.findByRefToOrReject(userDef, RefTo[User]("nope"), "NO_USER"),
      Left(
        OperationError.Reference(
          EntityName("user"),
          Ref("nope"),
          "NO_USER",
          marcel.i18n.Message(marcel.i18n.FrameworkCopy.entityNotFound, "entity" -> "user")
        )
      )
    )
  }

  test("findByRefToOrReject uses the caller's reason when one is given") {
    assertEquals(
      db.findByRefToOrReject(
        userDef,
        RefTo[User]("nope"),
        "NO_USER",
        Some(TestMessages.text("that account was closed"))
      ),
      Left(
        OperationError.Reference(
          EntityName("user"),
          Ref("nope"),
          "NO_USER",
          TestMessages.text("that account was closed")
        )
      )
    )
  }

  test("findByRefToOrReject rejects an undecodable row as if it were absent") {
    assertEquals(
      db.findByRefToOrReject(userDef, RefTo[User]("broken"), "NO_USER").left.map(_.code),
      Left("NO_USER")
    )
  }

  // firstOrReject on RawDb — returns the RECORD, unlike EntityView's value form

  test("firstOrReject returns the first matching record in all's ordering") {
    assertEquals(
      db.firstOrReject(userDef, "NO_ADULT", TestMessages.text("no adult"))(
        _.age >= 30
      ).map(_.ref),
      Right(Ref("u1"))
    )
  }

  test("firstOrReject returns the record, so the ref and timestamps stay reachable") {
    db.firstOrReject(userDef, "NO_ONE", TestMessages.text("none"))(
      _.name == "Carol"
    ) match
      case Right(record) =>
        assertEquals(record.ref, Ref("u3"))
        assertEquals(record.value.age, 40)
      case Left(error) => fail(s"expected Carol, got $error")
  }

  test("firstOrReject returns a Form error with the code and reason verbatim") {
    assertEquals(
      db.firstOrReject(userDef, "NO_TEENAGER", TestMessages.text("nobody under 20"))(
        _.age < 20
      ),
      Left(OperationError.Form("NO_TEENAGER", TestMessages.text("nobody under 20")))
    )
  }

  test("firstOrReject on an entity with no rows rejects rather than throwing") {
    assertEquals(
      db.firstOrReject(ghostDef, "NO_GHOST", TestMessages.text("no ghosts here"))(_ => true),
      Left(OperationError.Form("NO_GHOST", TestMessages.text("no ghosts here")))
    )
  }

  test("firstOrReject never returns an undecodable row, even when the predicate is total") {
    db.firstOrReject(userDef, "NO_ONE", TestMessages.text("none"))(_ => true) match
      case Right(record) => assertNotEquals(record.ref, Ref("broken"))
      case Left(error) => fail(s"expected a decodable row, got $error")
  }
