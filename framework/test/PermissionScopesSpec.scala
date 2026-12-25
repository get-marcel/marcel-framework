package marcel.test

import java.time.Instant

import io.circe.Json
import io.circe.syntax.*
import marcel.core.*
import marcel.entity.*
import marcel.i18n.Messages
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.write.*
import app.ScopeFixtures.{TestScope, ViewOnly}
import munit.FunSuite

/** Covers the permission-scope value types, the sealed scope catalog (`MarcelScope` /
  * `ScopeRegistry`), and the writer path for scope mutations: the old `"scopes"`-only
  * `FieldUpdated` carve-out is gone — every User field is framework-only via `FieldUpdated`, and
  * grants/revokes ride the native `UserScopesGranted/Revoked` events, validated against the
  * registry and the declared grant rule.
  */
class PermissionScopesSpec extends FunSuite:

  private val view = PermissionScope("projects:view")
  private val manage = PermissionScope("projects:manage")
  private val users = PermissionScope("users:manage")

  test("PermissionScopes has / hasAny / hasAll"):
    val s = PermissionScopes(Set(view, manage))
    assert(s.has(view))
    assert(!s.has(users))
    assert(s.hasAny(users, view))
    assert(!s.hasAny(users))
    assert(s.hasAll(view, manage))
    assert(!s.hasAll(view, users))

  test("grant unions and revoke diffs (both idempotent)"):
    val s = PermissionScopes(Set(view))
    assertEquals(s.grant(List(manage, users)).values, Set(view, manage, users))
    assertEquals(s.grant(List(view)).values, Set(view)) // granting a held scope is a no-op
    assertEquals(
      PermissionScopes(Set(view, manage, users)).revoke(List(manage)).values,
      Set(view, users)
    )
    assertEquals(s.revoke(List(users)).values, Set(view)) // revoking an absent scope is a no-op

  private val userDef =
    Runtime.systemEntities.find(_.name == EntityName("user")).get
  private val ref = Ref("u-1")
  private val state: RawDb = Map(EntityName("user") -> Map(ref -> Map.empty[String, Json]))

  private def fieldUpdate(data: Map[String, Json]): Event =
    Event.FieldUpdated(
      EventEnvelope(EventId("e"), Instant.EPOCH, TxnId("t")),
      EntityName("user"),
      ref,
      data,
      Version(1)
    )

  private def gate(data: Map[String, Json]): Either[WriterError, Unit] =
    Writer.validateBatch(
      Map(userDef.name -> userDef),
      TypedDb.detached(state),
      List(fieldUpdate(data)),
      allowSystemEntities = false
    )

  test("every User FieldUpdated from a non-system handler is rejected — carve-out is gone"):
    // The pre-registry behavior let a scopes-only FieldUpdated through; grants are now native
    // events, so the shape check has no exception left.
    gate(Map("scopes" -> PermissionScopes(Set(view)).asJson)) match
      case Left(_: WriterError.SystemEntityNotWritable) => ()
      case other => fail(s"expected SystemEntityNotWritable for scopes, got $other")

    gate(Map("email" -> "x@y.com".asJson)) match
      case Left(_: WriterError.SystemEntityNotWritable) => ()
      case other => fail(s"expected SystemEntityNotWritable for email, got $other")

  private def grantEvent(scopes: Set[PermissionScope]): Event =
    Event.UserScopesGranted(
      EventEnvelope(EventId("g"), Instant.EPOCH, TxnId("t")),
      RefTo[User](ref.value),
      scopes
    )

  test("UserScopesGranted requires registry membership (UNKNOWN_SCOPE otherwise)"):
    val registry = summon[ScopeRegistry[ViewOnly]].erased
    Writer.validateBatch(
      Map(userDef.name -> userDef),
      TypedDb.detached(state),
      List(grantEvent(Set(manage))),
      registry = registry
    ) match
      case Left(WriterError.UnknownScope(scope)) => assertEquals(scope, manage)
      case other => fail(s"expected UnknownScope, got $other")

    // In-registry scope on the fully-trusted system gate passes.
    assertEquals(
      Writer.validateBatch(
        Map(userDef.name -> userDef),
        TypedDb.detached(state),
        List(grantEvent(Set(view))),
        registry = registry
      ),
      Right(())
    )

  test("the framework-reserved marcel:admin scope is always in the registry"):
    assert(ScopeRegistry.empty.contains(PermissionScope.MarcelAdmin))

  test("MarcelScope enum: wire value is the case name; derived registry enumerates all cases"):
    val registry = summon[ScopeRegistry[TestScope]]
    assertEquals(TestScope.ManageProjects.permission.value, "ManageProjects")
    assert(registry.contains(TestScope.ViewProjects.permission))
    assert(registry.contains(TestScope.ManageProjects.permission))
    assertEquals(registry.appScopes.size, 2)
    // has/requireScope accept the enum case directly.
    assert(PermissionScopes(Set(TestScope.ViewProjects.permission)).has(TestScope.ViewProjects))

  test("the derived registry labels app scopes in declaration order, never framework ones"):
    val registry = summon[ScopeRegistry[TestScope]]
    assertEquals(
      registry.labels(Messages.source).map(role => role.scope -> (role.label: String)),
      List(
        TestScope.ViewProjects.permission -> "View projects",
        TestScope.ManageProjects.permission -> "Manage projects"
      )
    )

  test("deriving a registry without the enum's EnumCopy fails to compile and names the fix"):
    val errors = compileErrors("""
      object Unlabeled:
        enum Role extends MarcelScope derives ScopeRegistry:
          case Owner
    """)
    assert(errors.contains("Role derives ScopeRegistry, which needs its EnumCopy"), errors)
    assert(errors.contains("import app.Copy.given"), errors)

  test("deriving a registry from an EnumCopy declared outside app.Copy fails to compile"):
    val errors = compileErrors("""
      object CompanionLabeled:
        enum Role extends MarcelScope derives ScopeRegistry:
          case Owner
        object Role:
          given marcel.i18n.EnumCopy[Role] = marcel.i18n.enumCopy[Role]
    """)
    assert(
      errors.contains("derives ScopeRegistry needs the EnumCopy[Role] given declared in app.Copy"),
      errors
    )
    assert(errors.contains("declared in marcel.test.PermissionScopesSpec"), errors)
