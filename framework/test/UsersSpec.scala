package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.values.*
import munit.FunSuite

/** `Users.findByEmail` — the lookup every auth surface goes through (login by password, OAuth
  * link-or-create). It lives in `shared/` so the Scala.js frontend resolves users the same way the
  * JVM handlers do. Social-identity resolution is `UserCredentials.findByExternalIdentity`, covered
  * by `UserCredentialsSpec`.
  */
class UsersSpec extends FunSuite:

  private def userRow(
      id: String,
      email: String,
      isActive: Boolean = true,
      scopes: PermissionScopes = PermissionScopes.empty
  ): (Ref, EntityInstance) =
    val value = User(
      id = RefTo[User](id),
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      email = Email.unsafe(email),
      isActive = isActive,
      scopes = scopes
    )
    Ref(id) -> (encodeAsMap(value)
      + (EntityRecord.CreatedAtField -> Json.fromLong(0L))
      + (EntityRecord.UpdatedAtField -> Json.fromLong(0L)))

  private def dbOf(rows: (Ref, EntityInstance)*): TypedDb[Any] =
    TypedDb.detached[Any](Map(MarcelEntity.of[User].name -> rows.toMap))

  private given db: TypedDb[Any] = dbOf(
    userRow("u-alice", "alice@example.com"),
    userRow("u-bob", "bob@example.com"),
    userRow("u-carol", "carol@example.com", isActive = false)
  )

  // findByEmail

  test("findByEmail resolves the user holding that address"):
    assertEquals(
      Users.findByEmail(Email.unsafe("bob@example.com")).map(_.id),
      Some(RefTo[User]("u-bob"))
    )

  test("findByEmail returns None for an address no user holds"):
    assertEquals(Users.findByEmail(Email.unsafe("nobody@example.com")), None)

  test("findByEmail matches through Email normalization (case and surrounding space)"):
    // `Email.parse` lowercases and trims, so a differently-typed address is the SAME Email value.
    assertEquals(
      Users.findByEmail(Email.unsafe("  ALICE@Example.COM  ")).map(_.id),
      Some(RefTo[User]("u-alice"))
    )

  test("findByEmail also resolves a soft-disabled user (activity is the caller's gate)"):
    assertEquals(
      Users.findByEmail(Email.unsafe("carol@example.com")).map(_.isActive),
      Some(false)
    )

  test("findByEmail returns None against an empty projection"):
    val emptyDb: TypedDb[Any] = TypedDb.detached[Any](Map.empty)
    assertEquals(Users.findByEmail(Email.unsafe("alice@example.com"))(using emptyDb), None)

  test("findByEmail does not match on a prefix of the stored address"):
    assertEquals(Users.findByEmail(Email.unsafe("alice@example.com.br")), None)

  test("activeHoldingAll lists the active users who hold every scope"):
    val required = PermissionScopes(Set(PermissionScope("billing"), PermissionScope("reports")))
    given TypedDb[Any] = dbOf(
      userRow("u-all", "all@example.com", scopes = required),
      userRow(
        "u-one",
        "one@example.com",
        scopes = PermissionScopes(Set(PermissionScope("billing")))
      ),
      userRow("u-gone", "gone@example.com", isActive = false, scopes = required)
    )
    assertEquals(Users.activeHoldingAll(required).map(_.id.value).toList, List("u-all"))
    assertEquals(
      Users.activeHoldingAll(PermissionScopes.empty).map(_.id.value).toSet,
      Set("u-all", "u-one")
    )
