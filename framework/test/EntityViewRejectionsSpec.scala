package marcel.test

import java.time.Instant

import io.circe.Json
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.read.*
import munit.FunSuite
import marcel.i18n.TestMessages

/** The rejection half of the query API — `*OrReject` / `requireExists*` / `firstOrReject`. Handlers
  * short-circuit on these, so the value on the `Left` IS the error the client sees; asserting only
  * `isLeft` would let the code, the message and the field silently drift.
  *
  * Also covers the JVM-only full-query extensions `PartialEntityView` gets from
  * `PartialEntityViewPlatform` — the same contracts, reached through `asFull`.
  */
class EntityViewRejectionsSpec extends FunSuite:

  final case class Member(
      id: RefTo[Member],
      createdAt: Instant,
      updatedAt: Instant,
      name: String,
      active: Boolean
  ) extends Entity[Member] derives MarcelCodec, MarcelEntity

  private val memberDef: EntityDef[Member] = MarcelEntity.of[Member]

  private val aliceRef = Ref("member-alice")
  private val bobRef = Ref("member-bob")
  private val carolRef = Ref("member-carol")
  private val missingRef = Ref("member-ghost")

  private def inst(rowRef: Ref, createdAt: Instant, name: String, active: Boolean): EntityInstance =
    Map(
      "id" -> Json.fromString(rowRef.value),
      "createdAt" -> Json.fromLong(createdAt.toEpochMilli),
      "updatedAt" -> Json.fromLong(createdAt.toEpochMilli),
      EntityRecord.CreatedAtField -> Json.fromLong(createdAt.toEpochMilli),
      EntityRecord.UpdatedAtField -> Json.fromLong(createdAt.toEpochMilli),
      "name" -> name.asJson,
      "active" -> active.asJson
    )

  private val populated: RawDb = Map(
    memberDef.name -> Map(
      // Deliberately out of insertion order so "first" can only mean createdAt-ascending.
      carolRef -> inst(carolRef, Instant.ofEpochMilli(30L), "Carol", active = true),
      aliceRef -> inst(aliceRef, Instant.ofEpochMilli(10L), "Alice", active = true),
      bobRef -> inst(bobRef, Instant.ofEpochMilli(20L), "Bob", active = false)
    )
  )

  private val empty: RawDb = Map.empty

  private def view(rawDb: RawDb): EntityView[Member] =
    new EntityView[Member](TypedDb.detached(rawDb), memberDef)

  private def partial(rawDb: RawDb): PartialEntityView[Member] =
    new PartialEntityView[Member](TypedDb.detached(rawDb), memberDef)

  private val customError: OperationError =
    OperationError.Form("MEMBER_REQUIRED", TestMessages.text("pick a member first"))

  // findByRefOrReject — canned Reference error

  test("findByRefOrReject returns the decoded row for a known ref"):
    assertEquals(
      view(populated).findByRefOrReject(aliceRef, "NO_MEMBER").map(_.name),
      Right("Alice")
    )

  test("findByRefOrReject builds a Reference error naming the entity and the missing ref"):
    assertEquals(
      view(populated).findByRefOrReject(missingRef, "NO_MEMBER"),
      Left(
        OperationError.Reference(
          memberDef.name,
          missingRef,
          "NO_MEMBER",
          marcel.i18n.Message(marcel.i18n.FrameworkCopy.entityNotFound, "entity" -> "member")
        )
      )
    )

  test("findByRefOrReject prefers the caller's reason over the generated sentence"):
    assertEquals(
      view(populated)
        .findByRefOrReject(missingRef, "NO_MEMBER", app.Copy.memberLeft),
      Left(
        OperationError.Reference(
          memberDef.name,
          missingRef,
          "NO_MEMBER",
          TestMessages.text("that member left the team")
        )
      )
    )

  test("findByRefOrReject rejects every ref against an empty table"):
    assertEquals(
      view(empty).findByRefOrReject(aliceRef, "NO_MEMBER").left.map(_.code),
      Left("NO_MEMBER")
    )

  test("findByRefOrReject with a caller-supplied error returns exactly that error"):
    assertEquals(view(populated).findByRefOrReject(missingRef, customError), Left(customError))

  test("the caller-supplied error is not built on the happy path"):
    var built = 0
    val found = view(populated).findByRefOrReject(
      aliceRef, {
        built += 1
        customError
      }
    )
    assertEquals(found.map(_.name), Right("Alice"))
    assertEquals(built, 0)

  // requireExists / requireExistsByRef

  test("requireExists discards the value when the typed ref resolves"):
    assertEquals(
      view(populated).requireExists(RefTo[Member](aliceRef.value), customError),
      Right(())
    )

  test("requireExists returns the supplied error for an unknown typed ref"):
    assertEquals(
      view(populated).requireExists(RefTo[Member](missingRef.value), customError),
      Left(customError)
    )

  test("requireExists does not evaluate the error when the ref resolves"):
    var built = 0
    val checked = view(populated).requireExists(
      RefTo[Member](aliceRef.value), {
        built += 1
        customError
      }
    )
    assertEquals(checked, Right(()))
    assertEquals(built, 0)

  test("requireExists fails against an empty table"):
    assertEquals(
      view(empty).requireExists(RefTo[Member](aliceRef.value), customError),
      Left(customError)
    )

  test("requireExistsByRef accepts an untyped ref that resolves"):
    assertEquals(view(populated).requireExistsByRef(bobRef, customError), Right(()))

  test("requireExistsByRef returns the supplied error for an unknown untyped ref"):
    assertEquals(view(populated).requireExistsByRef(missingRef, customError), Left(customError))

  test("requireExistsByRef rejects a row that exists but cannot be decoded"):
    // A row whose payload does not fit the entity is NOT an existing row as far as the typed query
    // API is concerned — otherwise a handler would proceed on a value it can never read.
    val undecodable: RawDb = Map(memberDef.name -> Map(aliceRef -> Map("name" -> Json.fromInt(1))))
    assertEquals(view(undecodable).requireExistsByRef(aliceRef, customError), Left(customError))

  // firstOrReject — predicate search with a Form error

  test("firstOrReject returns the createdAt-earliest match, not the map's first entry"):
    assertEquals(
      view(populated)
        .firstOrReject("NO_ACTIVE", app.Copy.noActiveMember)(_.active)
        .map(_.name),
      Right("Alice")
    )

  test("firstOrReject returns a Form error carrying the code and reason verbatim"):
    assertEquals(
      view(populated).firstOrReject("NO_ADMIN", app.Copy.teamHasNoAdmin)(
        _.name == "Dave"
      ),
      Left(
        OperationError.Form("NO_ADMIN", TestMessages.text("this team has no admin"))
      )
    )

  test("firstOrReject carries the reason it was given, verbatim"):
    assertEquals(
      view(populated).firstOrReject("NO_ADMIN", app.Copy.nobodyIsAnAdmin)(
        _.name == "Dave"
      ),
      Left(OperationError.Form("NO_ADMIN", TestMessages.text("nobody is an admin")))
    )

  test("firstOrReject skips a row that does not decode"):
    val broken = inst(Ref("member-0"), Instant.EPOCH, "Zed", active = true) - "active"
    val rows = populated(memberDef.name).updated(Ref("member-0"), broken)
    assertEquals(
      view(Map(memberDef.name -> rows))
        .firstOrReject("NO_ONE", app.Copy.noneMatch)(_.name != "")
        .map(_.name),
      Right("Alice")
    )

  test("firstOrReject on an empty table rejects with the same Form error"):
    assertEquals(
      view(empty).firstOrReject("NO_MEMBER", app.Copy.nobodyHere)(_.active),
      Left(OperationError.Form("NO_MEMBER", TestMessages.text("nobody here")))
    )

  test("firstOrReject with several matches picks exactly one, the earliest"):
    val matches = view(populated).where(_.active).map(_.name)
    assertEquals(matches, List("Alice", "Carol"))
    assertEquals(
      view(populated).firstOrReject("NO_ACTIVE", app.Copy.noneMatch)(_.active).map(_.name),
      Right("Alice")
    )

  // PartialEntityView's JVM-only full-query extensions

  test("asFull exposes the whole-collection scan the client deliberately cannot do"):
    assertEquals(partial(populated).asFull.all.map(_.name), List("Alice", "Bob", "Carol"))

  test("asFull is backed by the same rows, so all/where/count agree with the EntityView"):
    assertEquals(partial(populated).all, view(populated).all)
    assertEquals(partial(populated).where(_.active), view(populated).where(_.active))
    assertEquals(partial(populated).count, 3)
    assertEquals(partial(populated).count(_.active), 2)

  test("asFull on an empty projection yields an empty scan, never an error"):
    assertEquals(partial(empty).asFull.all, Nil)
    assertEquals(partial(empty).count, 0)

  test("asFull.find and findByRef return an immediate Option"):
    assertEquals(partial(populated).findByRef(bobRef).map(_.name), Some("Bob"))
    assertEquals(
      partial(populated).asFull.find(RefTo[Member](bobRef.value)).map(_.name),
      Some("Bob")
    )
    assertEquals(partial(populated).findByRef(missingRef), None)

  test("the partial view's findByRefOrReject produces the same Reference error"):
    assertEquals(
      partial(populated).findByRefOrReject(missingRef, "NO_MEMBER"),
      view(populated).findByRefOrReject(missingRef, "NO_MEMBER")
    )

  test("the partial view's findOrReject accepts a caller-supplied error"):
    assertEquals(
      partial(populated).findOrReject(RefTo[Member](missingRef.value), customError),
      Left(customError)
    )

  test("the partial view's requireExists mirrors the full view"):
    assertEquals(
      partial(populated).requireExists(RefTo[Member](aliceRef.value), customError),
      Right(())
    )
    assertEquals(
      partial(populated).requireExists(RefTo[Member](missingRef.value), customError),
      Left(customError)
    )

  test("the partial view's firstOrReject returns the earliest match"):
    assertEquals(
      partial(populated).firstOrReject("NO_ACTIVE", app.Copy.noneMatch)(_.active).map(_.name),
      Right("Alice")
    )

  test("the partial view's firstOrReject rejects with the Form error when nothing matches"):
    assertEquals(
      partial(populated).firstOrReject("NO_ADMIN", app.Copy.noAdmin)(_.name == "Dave"),
      Left(OperationError.Form("NO_ADMIN", TestMessages.text("no admin")))
    )
