package marcel.cli.inspection.inventory

import cats.data.{NonEmptyList, NonEmptySet}
import io.circe.Json
import io.circe.syntax.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import munit.FunSuite

class ActualAccessSpec extends FunSuite:

  private val staff = ActualAccess.Scoped(NonEmptySet.of("staff", "admin"), ScopeMode.Any)

  test("scoped access is equal for the same scopes in any order and the same mode") {
    assertEquals(staff, ActualAccess.Scoped(NonEmptySet.of("admin", "staff"), ScopeMode.Any))
    assertNotEquals(staff, ActualAccess.Scoped(NonEmptySet.of("staff", "admin"), ScopeMode.All))
    assertNotEquals(staff, ActualAccess.Scoped(NonEmptySet.of("staff"), ScopeMode.Any))
  }

  test("one scope is all-of under either mode; several keep their mode") {
    val oneScopeAnyOf = ActualAccess.Scoped(NonEmptySet.of("staff"), ScopeMode.Any)
    assertEquals(oneScopeAnyOf, ActualAccess.Scoped(NonEmptySet.of("staff"), ScopeMode.All))
    assertEquals(oneScopeAnyOf.mode, ScopeMode.All)
    assertEquals(staff.mode, ScopeMode.Any)
  }

  test("scoped access is only built through its normalising factory") {
    val constructorErrors =
      compileErrors("new ActualAccess.Scoped(NonEmptySet.of(\"staff\"), ScopeMode.Any)")
    assert(constructorErrors.contains("constructor Scoped"), constructorErrors)
    val copyErrors = compileErrors("staff.copy(mode = ScopeMode.All)")
    assert(copyErrors.contains("copy"), copyErrors)
  }

  test("contract access maps roles to their scopes") {
    def staffScopes(scoped: Access.Scoped): NonEmptyList[String] = scoped.roles.map(_ => "Staff")
    assertEquals(
      ActualAccess.expectedFor(Access.Scoped(NonEmptyList.of("staff", "lead")), staffScopes),
      ActualAccess.Scoped(NonEmptySet.of("Staff"), ScopeMode.All)
    )
    assertEquals(
      ActualAccess.expectedFor(
        Access.Scoped(NonEmptyList.of("staff", "lead"), ScopeMode.Any),
        staffScopes
      ),
      ActualAccess.Scoped(NonEmptySet.of("Staff"), ScopeMode.All)
    )
    assertEquals(
      ActualAccess.expectedFor(Access.Owner("bookingId", "booking"), staffScopes),
      ActualAccess.Custom
    )
    assertEquals(ActualAccess.expectedFor(Access.Custom("rule"), staffScopes), ActualAccess.Custom)
    assertEquals(ActualAccess.expectedFor(Access.Public, staffScopes), ActualAccess.Public)
    assertEquals(
      ActualAccess.expectedFor(Access.Authenticated, staffScopes),
      ActualAccess.Authenticated
    )
  }

  test("each access variant answers its kind") {
    assertEquals(
      List(
        ActualAccess.Public,
        ActualAccess.Authenticated,
        staff,
        ActualAccess.UnreadableScope,
        ActualAccess.Custom
      ).map(_.kind),
      List(
        ActualAccess.Kind.Public,
        ActualAccess.Kind.Authenticated,
        ActualAccess.Kind.Scoped,
        ActualAccess.Kind.Scoped,
        ActualAccess.Kind.Custom
      )
    )
  }

  test("access is written with the contract's access kinds and only the facts each one carries") {
    def written(access: ActualAccess): Json = access.asJson
    assertEquals(written(ActualAccess.Authenticated), Json.obj("kind" -> "authenticated".asJson))
    assertEquals(
      written(staff),
      Json.obj(
        "kind" -> "scoped".asJson,
        "scopes" -> List("admin", "staff").asJson,
        "mode" -> "any".asJson
      )
    )
    assertEquals(
      written(ActualAccess.UnreadableScope),
      Json.obj("kind" -> "scoped".asJson, "readable" -> false.asJson)
    )
    val accesses = List(
      ActualAccess.Public,
      ActualAccess.Authenticated,
      ActualAccess.Custom,
      staff,
      ActualAccess.UnreadableScope
    )
    accesses.foreach(access => assertEquals(access.asJson.as[ActualAccess], Right(access)))
    assertEquals(
      Json.obj("kind" -> "owner".asJson).as[ActualAccess].left.map(_.message),
      Left("expected one of public, authenticated, scoped, custom, got 'owner'")
    )
  }

  test("a spec without an access member is written as null and read back as uninspectable") {
    assertEquals((SpecAccess.Uninspectable: SpecAccess).asJson, Json.Null)
    assertEquals(Json.Null.as[SpecAccess], Right(SpecAccess.Uninspectable))
    val declared: SpecAccess = SpecAccess.Declared(staff)
    assertEquals(declared.asJson.as[SpecAccess], Right(declared))
  }

  test("an operation written without an access key reads back as uninspectable") {
    val source = SourceLocation("shared/Commands.scala", 3)
    val operation = ActualOperation(
      "BookCommand",
      OperationKind.Command,
      Nil,
      None,
      SpecAccess.Declared(staff),
      None,
      source,
      source
    )
    val withoutAccess = operation.asJson.mapObject(_.remove("access"))
    assertEquals(
      withoutAccess.as[ActualOperation],
      Right(operation.copy(access = SpecAccess.Uninspectable))
    )
  }

  test("one scope written under any-of reads back as all-of") {
    val written = Json.obj(
      "kind" -> "scoped".asJson,
      "scopes" -> List("staff").asJson,
      "mode" -> "any".asJson
    )
    assertEquals(
      written.as[ActualAccess],
      Right(ActualAccess.Scoped(NonEmptySet.of("staff"), ScopeMode.All))
    )
  }
