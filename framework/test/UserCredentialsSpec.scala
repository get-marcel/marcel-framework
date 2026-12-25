package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.auth.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.values.*
import munit.FunSuite

/** `UserCredentials` — the JVM-only lookups the auth routes and system handlers resolve secrets
  * through. `findByExternalIdentity` must match on the `(provider, subjectId)` PAIR: matching the
  * provider alone would cross-wire two upstream accounts, and matching the subjectId alone would
  * let one provider's id impersonate another's.
  */
class UserCredentialsSpec extends FunSuite:

  private def withFrameworkFields(value: EntityInstance): EntityInstance =
    value
      + (EntityRecord.CreatedAtField -> Json.fromLong(0L))
      + (EntityRecord.UpdatedAtField -> Json.fromLong(0L))

  private def userRow(id: String, email: String): (Ref, EntityInstance) =
    val value = User(
      id = RefTo[User](id),
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      email = Email.unsafe(email),
      isActive = true,
      scopes = PermissionScopes.empty
    )
    Ref(id) -> withFrameworkFields(encodeAsMap(value))

  private def credentialRow(
      id: String,
      userId: String,
      hashedPassword: Option[String],
      identities: List[ExternalIdentity] = Nil
  ): (Ref, EntityInstance) =
    val value = UserCredential(
      id = RefTo[UserCredential](id),
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      userId = RefTo[User](userId),
      hashedPassword = hashedPassword,
      externalIdentities = identities
    )
    Ref(id) -> withFrameworkFields(encodeAsMap(value))

  private def dbOf(
      users: List[(Ref, EntityInstance)],
      credentials: List[(Ref, EntityInstance)]
  ): TypedDb[Any] =
    TypedDb.detached[Any](
      Map(
        MarcelEntity.of[User].name -> users.toMap,
        MarcelEntity.of[UserCredential].name -> credentials.toMap
      )
    )

  private val googleAlice = ExternalIdentity("google", "sub-alice")
  private val githubAlice = ExternalIdentity("github", "sub-alice")
  private val alice = RefTo[User]("u-alice")
  private val bob = RefTo[User]("u-bob")
  private val carol = RefTo[User]("u-carol")
  private val dave = RefTo[User]("u-dave")

  private given db: TypedDb[Any] = dbOf(
    users = List(
      userRow("u-alice", "alice@example.com"),
      userRow("u-bob", "bob@example.com"),
      userRow("u-carol", "carol@example.com"),
      userRow("u-dave", "dave@example.com")
    ),
    credentials = List(
      credentialRow("c-alice", "u-alice", Some("hash-alice"), List(googleAlice, githubAlice)),
      credentialRow("c-bob", "u-bob", None, List(ExternalIdentity("google", "sub-bob"))),
      credentialRow("c-carol", "u-carol", Some("hash-carol"))
    )
  )

  private val emptyDb: TypedDb[Any] = TypedDb.detached[Any](Map.empty)

  // find / passwordHashOf / externalIdentitiesOf

  test("find resolves the credential row keyed by the user"):
    assertEquals(UserCredentials.find(alice).map(_.id), Some(RefTo[UserCredential]("c-alice")))

  test("find returns None for a user with no credential row (a migration-seeded shell)"):
    assertEquals(UserCredentials.find(dave), None)

  test("passwordHashOf reads the hash through the credential row"):
    assertEquals(UserCredentials.passwordHashOf(carol), Some("hash-carol"))

  test("passwordHashOf is None for a social-only user and for a user with no row"):
    assertEquals(UserCredentials.passwordHashOf(bob), None)
    assertEquals(UserCredentials.passwordHashOf(dave), None)

  test("externalIdentitiesOf lists every linked identity, and nothing for a user with no row"):
    assertEquals(UserCredentials.externalIdentitiesOf(alice), List(googleAlice, githubAlice))
    assertEquals(UserCredentials.externalIdentitiesOf(carol), Nil)
    assertEquals(UserCredentials.externalIdentitiesOf(dave), Nil)

  test("find returns None against an empty projection"):
    assertEquals(UserCredentials.find(alice)(using emptyDb), None)

  // findByExternalIdentity / findUserByExternalIdentity

  test("findByExternalIdentity resolves by the (provider, subjectId) pair"):
    assertEquals(
      UserCredentials.findByExternalIdentity("google", "sub-alice").map(_.userId),
      Some(alice)
    )

  test("findByExternalIdentity searches every linked identity, not just the first"):
    assertEquals(
      UserCredentials.findByExternalIdentity("github", "sub-alice").map(_.userId),
      Some(alice)
    )

  test("findByExternalIdentity does not match a subjectId belonging to another provider"):
    assertEquals(UserCredentials.findByExternalIdentity("github", "sub-bob"), None)

  test("findByExternalIdentity does not match a provider alone"):
    assertEquals(UserCredentials.findByExternalIdentity("google", "sub-nobody"), None)

  test("findByExternalIdentity returns None for an unknown provider"):
    assertEquals(UserCredentials.findByExternalIdentity("gitlab", "sub-alice"), None)

  test("findByExternalIdentity is exact, not case-insensitive, on the provider key"):
    assertEquals(UserCredentials.findByExternalIdentity("Google", "sub-alice"), None)

  test("findByExternalIdentity returns None against an empty projection"):
    assertEquals(
      UserCredentials.findByExternalIdentity("google", "sub-alice")(using emptyDb),
      None
    )

  test("findUserByExternalIdentity resolves the User the credential points at"):
    assertEquals(
      UserCredentials.findUserByExternalIdentity("google", "sub-bob"),
      Users.findByEmail(Email.unsafe("bob@example.com"))
    )

  test("findUserByExternalIdentity is None when the credential's user row is gone"):
    val orphaned = dbOf(
      users = Nil,
      credentials =
        List(credentialRow("c-x", "u-x", None, List(ExternalIdentity("google", "sub-x"))))
    )
    assertEquals(
      UserCredentials.findUserByExternalIdentity("google", "sub-x")(using orphaned),
      None
    )

  // user (the RefTo resolver the entity macro requires for `userId`)

  test("user resolves the User row the credential belongs to"):
    assertEquals(
      UserCredentials.find(alice).flatMap(_.user).map(_.email),
      Some(Email.unsafe("alice@example.com"))
    )

  test("user is None when the referenced User row is gone"):
    val orphaned = dbOf(users = Nil, credentials = List(credentialRow("c-x", "u-x", None)))
    assertEquals(
      UserCredentials.find(RefTo[User]("u-x"))(using orphaned).flatMap(_.user(using orphaned)),
      None
    )

  // upsertDraft

  test("upsertDraft on an existing row emits a field update carrying only the change"):
    UserCredentials.upsertDraft(carol)(_.copy(hashedPassword = Some("hash-rotated"))) match
      case EventDraft.FieldUpdated(entity, ref, data, _) =>
        assertEquals(entity, MarcelEntity.of[UserCredential].name)
        assertEquals(ref, Ref("c-carol"))
        assertEquals(data, Map("hashedPassword" -> Json.fromString("hash-rotated")))
      case other => fail(s"expected a FieldUpdated on the credential row, got: $other")

  test("upsertDraft on an existing row keeps the fields the change does not touch"):
    val google = ExternalIdentity("google", "sub-carol")
    UserCredentials.upsertDraft(carol)(credential =>
      credential.copy(externalIdentities = credential.externalIdentities :+ google)
    ) match
      case EventDraft.FieldUpdated(_, _, data, _) =>
        assertEquals(data.keySet, Set("externalIdentities"))
      case other => fail(s"expected a FieldUpdated on the credential row, got: $other")

  test("upsertDraft on an existing row never touches the owner"):
    UserCredentials.upsertDraft(carol)(secrets =>
      secrets.copy(hashedPassword = None, externalIdentities = Nil)
    ) match
      case EventDraft.FieldUpdated(_, ref, data, _) =>
        assertEquals(ref, Ref("c-carol"))
        assert(!data.contains("userId"))
      case other => fail(s"expected a FieldUpdated on the credential row, got: $other")

  test("upsertDraft for a user with no row creates the row from an empty credential"):
    UserCredentials.upsertDraft(dave)(_.copy(hashedPassword = Some("hash-dave"))) match
      case EventDraft.EntityCreated(entity, data, _) =>
        assertEquals(entity, MarcelEntity.of[UserCredential].name)
        assertEquals(data.get("userId").flatMap(_.asString), Some("u-dave"))
        assertEquals(data.get("hashedPassword").flatMap(_.asString), Some("hash-dave"))
        assertEquals(data.get("externalIdentities").flatMap(_.asArray), Some(Vector.empty))
      case other => fail(s"expected an EntityCreated for the credential row, got: $other")
