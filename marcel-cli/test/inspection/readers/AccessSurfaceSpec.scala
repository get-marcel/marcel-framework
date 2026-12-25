package marcel.cli.inspection.readers

import cats.data.{NonEmptyList, NonEmptySet}
import io.circe.Json
import io.circe.syntax.*
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.drift.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import munit.FunSuite

/** Covers symbol-based access classification and handler linking. */
class AccessSurfaceSpec extends FunSuite:

  private val frameworkStub =
    """package marcel

package core {
trait Entity[A]
trait CommandSpec[S, AuthContext, A, P]
}

package read {
trait QuerySpec[S, AuthContext, A, P, R]
}

package policy {
final case class PermissionScope private[marcel] (value: String)

object PermissionScope:
  val MarcelAdmin: PermissionScope = PermissionScope("marcel:admin")

trait MarcelScope

final class AccessRule[-S, -AuthContext, -Target, +P]:
  def and[S1 <: S, A1 <: AuthContext, T1 <: Target](
      other: AccessRule[S1, A1, T1, Any]
  ): AccessRule[S1, A1, T1, P] = new AccessRule[S1, A1, T1, P]
  def or[S1 <: S, A1 <: AuthContext, T1 <: Target, P2](
      other: AccessRule[S1, A1, T1, P2]
  ): AccessRule[S1, A1, T1, P | P2] = new AccessRule[S1, A1, T1, P | P2]

object AccessRule:
  def public[S, Target]: AccessRule[S, Any, Target, Unit] = new AccessRule
  def publicWithOptionalActor[S, Target]: AccessRule[S, Any, Target, Option[String]] =
    new AccessRule
  def authenticated[S, Target]: AccessRule[S, Any, Target, String] = new AccessRule
  def sameUser[S, Target](userOf: Target => String): AccessRule[S, Any, Target, String] =
    new AccessRule
  def when[S, AuthContext, Target](
      predicate: Target => Boolean
  ): AccessRule[S, AuthContext, Target, Unit] = new AccessRule
  def requireScope[S, Target](scope: PermissionScope): AccessRule[S, Any, Target, String] =
    new AccessRule
  def requireScope[S, Target](scope: MarcelScope): AccessRule[S, Any, Target, String] =
    new AccessRule
  def requireAnyScope[S, Target](scopes: PermissionScope*): AccessRule[S, Any, Target, String] =
    new AccessRule
  @scala.annotation.targetName("requireAnyMarcelScope")
  def requireAnyScope[S, Target](scopes: MarcelScope*): AccessRule[S, Any, Target, String] =
    new AccessRule
  def requireAllScopes[S, Target](scopes: PermissionScope*): AccessRule[S, Any, Target, String] =
    new AccessRule
  @scala.annotation.targetName("requireAllMarcelScopes")
  def requireAllScopes[S, Target](scopes: MarcelScope*): AccessRule[S, Any, Target, String] =
    new AccessRule
}
"""

  private val jvmFrameworkStub =
    """package marcel

package handlers {
trait CommandHandler[S, AuthContext, Ports, A, P]
}
"""

  private val appSource =
    """package app

import java.time.Instant
import marcel.core.*
import marcel.policy.*

enum AppScope extends MarcelScope:
  case ManageOrders, ViewOrders, ShipOrders

case class Order(id: String, createdAt: Instant, updatedAt: Instant, number: String)
    extends Entity[Order]

case class Schema(orders: Order)

object AccessFlags:
  def isPublicEnabled: Boolean = true

object AccessHelpers:
  transparent inline def eitherOrShip[C](
      first: AccessRule[Schema, Any, C, String],
      second: AccessRule[Schema, Any, C, String]
  ): AccessRule[Schema, Any, C, String] =
    first.or(second).or(AccessRule.requireScope[Schema, C](AppScope.ShipOrders))

  transparent inline def logged[C](
      rule: AccessRule[Schema, Any, C, String]
  ): AccessRule[Schema, Any, C, String] =
    println("access checked")
    rule

  transparent inline def managed[C](
      @scala.annotation.unused ignored: Unit
  ): AccessRule[Schema, Any, C, String] =
    AccessRule.requireScope[Schema, C](AppScope.ManageOrders)

  transparent inline def scopedTo[C](
      @scala.annotation.unused ignored: Unit,
      scope: AppScope
  ): AccessRule[Schema, Any, C, String] =
    AccessRule.requireScope[Schema, C](scope)
"""

  // Same-user selectors contribute their selected field to the access surface.
  private val commandSource =
    """package app

import marcel.core.*
import marcel.policy.*

case class PublicCommand(note: String)
object PublicCommand extends CommandSpec[Schema, Any, PublicCommand, Any]:
  val access = AccessRule.public[Schema, PublicCommand]

case class OptionalActorCommand(note: String)
object OptionalActorCommand extends CommandSpec[Schema, Any, OptionalActorCommand, Any]:
  val access = AccessRule.publicWithOptionalActor[Schema, OptionalActorCommand]

case class AuthenticatedCommand(note: String)
object AuthenticatedCommand extends CommandSpec[Schema, Any, AuthenticatedCommand, Any]:
  def access = AccessRule.authenticated[Schema, AuthenticatedCommand]

case class CommentedCommand(note: String)
object CommentedCommand extends CommandSpec[Schema, Any, CommentedCommand, Any]:
  // AccessRule.public is named here on purpose: a comment must never classify a spec.
  val label = "AccessRule.public"
  val access = AccessRule.authenticated[Schema, CommentedCommand]

case class AndComposedCommand(note: String)
object AndComposedCommand extends CommandSpec[Schema, Any, AndComposedCommand, Any]:
  val access = AccessRule
    .authenticated[Schema, AndComposedCommand]
    .and(AccessRule.requireScope[Schema, AndComposedCommand](AppScope.ManageOrders))

case class ScopeOrAuthenticatedCommand(note: String)
object ScopeOrAuthenticatedCommand
    extends CommandSpec[Schema, Any, ScopeOrAuthenticatedCommand, Any]:
  val access = AccessRule
    .requireScope[Schema, ScopeOrAuthenticatedCommand](AppScope.ManageOrders)
    .or(AccessRule.authenticated[Schema, ScopeOrAuthenticatedCommand])

case class ReversedComposedCommand(note: String)
object ReversedComposedCommand extends CommandSpec[Schema, Any, ReversedComposedCommand, Any]:
  val access = AccessRule
    .sameUser[Schema, ReversedComposedCommand](_.note)
    .or(AccessRule.requireScope[Schema, ReversedComposedCommand](AppScope.ManageOrders))
    .or(AccessRule.authenticated[Schema, ReversedComposedCommand])
    .or(AccessRule.publicWithOptionalActor[Schema, ReversedComposedCommand])

case class PublicAndScopeCommand(note: String)
object PublicAndScopeCommand extends CommandSpec[Schema, Any, PublicAndScopeCommand, Any]:
  val access = AccessRule
    .public[Schema, PublicAndScopeCommand]
    .and(AccessRule.requireScope[Schema, PublicAndScopeCommand](AppScope.ManageOrders))

case class AnyScopeAndScopeCommand(note: String)
object AnyScopeAndScopeCommand extends CommandSpec[Schema, Any, AnyScopeAndScopeCommand, Any]:
  val access = AccessRule
    .requireAnyScope[Schema, AnyScopeAndScopeCommand](AppScope.ManageOrders, AppScope.ViewOrders)
    .and(AccessRule.requireScope[Schema, AnyScopeAndScopeCommand](AppScope.ShipOrders))

case class AuthenticatedOrPredicateCommand(note: String)
object AuthenticatedOrPredicateCommand
    extends CommandSpec[Schema, Any, AuthenticatedOrPredicateCommand, Any]:
  val access = AccessRule
    .authenticated[Schema, AuthenticatedOrPredicateCommand]
    .or(AccessRule.when[Schema, Any, AuthenticatedOrPredicateCommand](_.note.nonEmpty))

case class AllScopesOrScopeCommand(note: String)
object AllScopesOrScopeCommand extends CommandSpec[Schema, Any, AllScopesOrScopeCommand, Any]:
  val access = AccessRule
    .requireAllScopes[Schema, AllScopesOrScopeCommand](AppScope.ManageOrders, AppScope.ViewOrders)
    .or(AccessRule.requireScope[Schema, AllScopesOrScopeCommand](AppScope.ShipOrders))

case class AnyScopeOrScopeCommand(note: String)
object AnyScopeOrScopeCommand extends CommandSpec[Schema, Any, AnyScopeOrScopeCommand, Any]:
  val access = AccessRule
    .requireAnyScope[Schema, AnyScopeOrScopeCommand](AppScope.ManageOrders, AppScope.ViewOrders)
    .or(AccessRule.requireScope[Schema, AnyScopeOrScopeCommand](AppScope.ShipOrders))

case class ScopeOrComputedScopeCommand(note: String)
object ScopeOrComputedScopeCommand
    extends CommandSpec[Schema, Any, ScopeOrComputedScopeCommand, Any]:
  private val chosenScope: AppScope = AppScope.ViewOrders
  val access = AccessRule
    .requireScope[Schema, ScopeOrComputedScopeCommand](AppScope.ManageOrders)
    .or(AccessRule.requireScope[Schema, ScopeOrComputedScopeCommand](chosenScope))

case class RightNestedOrCommand(note: String)
object RightNestedOrCommand extends CommandSpec[Schema, Any, RightNestedOrCommand, Any]:
  val access = AccessRule
    .requireScope[Schema, RightNestedOrCommand](AppScope.ManageOrders)
    .or(
      AccessRule
        .requireScope[Schema, RightNestedOrCommand](AppScope.ViewOrders)
        .or(AccessRule.requireScope[Schema, RightNestedOrCommand](AppScope.ShipOrders))
    )

case class ScopeOrAndCommand(note: String)
object ScopeOrAndCommand extends CommandSpec[Schema, Any, ScopeOrAndCommand, Any]:
  val access = AccessRule
    .requireScope[Schema, ScopeOrAndCommand](AppScope.ManageOrders)
    .or(
      AccessRule
        .requireScope[Schema, ScopeOrAndCommand](AppScope.ViewOrders)
        .and(AccessRule.when[Schema, Any, ScopeOrAndCommand](_.note.nonEmpty))
    )

case class ScopeOrReferenceCommand(note: String)
object ScopeOrReferenceCommand extends CommandSpec[Schema, Any, ScopeOrReferenceCommand, Any]:
  private val viewRule = AccessRule.requireScope[Schema, ScopeOrReferenceCommand](AppScope.ViewOrders)
  val access = AccessRule
    .requireScope[Schema, ScopeOrReferenceCommand](AppScope.ManageOrders)
    .or(viewRule)

case class ComputedScopeOrAuthenticatedCommand(note: String)
object ComputedScopeOrAuthenticatedCommand
    extends CommandSpec[Schema, Any, ComputedScopeOrAuthenticatedCommand, Any]:
  private val chosenScope: AppScope = AppScope.ViewOrders
  val access = AccessRule
    .requireScope[Schema, ComputedScopeOrAuthenticatedCommand](chosenScope)
    .or(AccessRule.authenticated[Schema, ComputedScopeOrAuthenticatedCommand])

case class AnyScopedCommand(note: String)
object AnyScopedCommand extends CommandSpec[Schema, Any, AnyScopedCommand, Any]:
  val access =
    AccessRule.requireAnyScope[Schema, AnyScopedCommand](AppScope.ManageOrders, AppScope.ViewOrders)

case class AllScopedCommand(note: String)
object AllScopedCommand extends CommandSpec[Schema, Any, AllScopedCommand, Any]:
  val access =
    AccessRule.requireAllScopes[Schema, AllScopedCommand](AppScope.ManageOrders, AppScope.ViewOrders)

case class OneScopeCommand(note: String)
object OneScopeCommand extends CommandSpec[Schema, Any, OneScopeCommand, Any]:
  val access = AccessRule.requireScope[Schema, OneScopeCommand](AppScope.ManageOrders)

case class EitherScopeCommand(note: String)
object EitherScopeCommand extends CommandSpec[Schema, Any, EitherScopeCommand, Any]:
  val access = AccessRule
    .requireScope[Schema, EitherScopeCommand](AppScope.ManageOrders)
    .or(AccessRule.requireScope[Schema, EitherScopeCommand](AppScope.ViewOrders))

case class FrameworkScopeCommand(note: String)
object FrameworkScopeCommand extends CommandSpec[Schema, Any, FrameworkScopeCommand, Any]:
  val access = AccessRule.requireScope[Schema, FrameworkScopeCommand](PermissionScope.MarcelAdmin)

case class ComputedScopeCommand(note: String)
object ComputedScopeCommand extends CommandSpec[Schema, Any, ComputedScopeCommand, Any]:
  private val chosenScope: AppScope = AppScope.ManageOrders
  val access = AccessRule.requireScope[Schema, ComputedScopeCommand](chosenScope)

case class MixedScopeCommand(note: String)
object MixedScopeCommand extends CommandSpec[Schema, Any, MixedScopeCommand, Any]:
  private val chosenScope: AppScope = AppScope.ViewOrders
  val access =
    AccessRule.requireAnyScope[Schema, MixedScopeCommand](AppScope.ManageOrders, chosenScope)

case class SpreadAnyScopeCommand(note: String)
object SpreadAnyScopeCommand extends CommandSpec[Schema, Any, SpreadAnyScopeCommand, Any]:
  private val chosenScopes: List[AppScope] = Nil
  val access = AccessRule.requireAnyScope[Schema, SpreadAnyScopeCommand](chosenScopes*)

case class SpreadAllScopesCommand(note: String)
object SpreadAllScopesCommand extends CommandSpec[Schema, Any, SpreadAllScopesCommand, Any]:
  private val chosenScopes: List[PermissionScope] = List(PermissionScope.MarcelAdmin)
  val access = AccessRule.requireAllScopes[Schema, SpreadAllScopesCommand](chosenScopes*)

case class ScopeOrSameUserCommand(userId: String)
object ScopeOrSameUserCommand extends CommandSpec[Schema, Any, ScopeOrSameUserCommand, Any]:
  val access = AccessRule
    .requireScope[Schema, ScopeOrSameUserCommand](AppScope.ManageOrders)
    .or(AccessRule.sameUser[Schema, ScopeOrSameUserCommand](_.userId))

case class ScopeAndPredicateCommand(note: String)
object ScopeAndPredicateCommand extends CommandSpec[Schema, Any, ScopeAndPredicateCommand, Any]:
  val access = AccessRule
    .requireScope[Schema, ScopeAndPredicateCommand](AppScope.ManageOrders)
    .and(AccessRule.when[Schema, Any, ScopeAndPredicateCommand](_ => AppScope.ViewOrders.ordinal > 0))

case class ImportedScopeCommand(note: String)
object ImportedScopeCommand extends CommandSpec[Schema, Any, ImportedScopeCommand, Any]:
  def access =
    import AppScope.ManageOrders
    AccessRule.requireScope[Schema, ImportedScopeCommand](ManageOrders)

case class ImportedAuthenticatedCommand(note: String)
object ImportedAuthenticatedCommand
    extends CommandSpec[Schema, Any, ImportedAuthenticatedCommand, Any]:
  def access = {
    import AccessRule.authenticated
    authenticated[Schema, ImportedAuthenticatedCommand]
  }

case class BracedScopeCommand(note: String)
object BracedScopeCommand extends CommandSpec[Schema, Any, BracedScopeCommand, Any]:
  val access = { AccessRule.requireScope[Schema, BracedScopeCommand](AppScope.ManageOrders) }

case class EarlyReturnCommand(note: String)
object EarlyReturnCommand extends CommandSpec[Schema, Any, EarlyReturnCommand, Any]:
  def access: AccessRule[Schema, Any, EarlyReturnCommand, Any] =
    if AccessFlags.isPublicEnabled then return AccessRule.public[Schema, EarlyReturnCommand]
    AccessRule.requireScope[Schema, EarlyReturnCommand](AppScope.ManageOrders)

case class InlineHelperOrCommand(note: String)
object InlineHelperOrCommand extends CommandSpec[Schema, Any, InlineHelperOrCommand, Any]:
  def access = AccessHelpers.eitherOrShip(
    AccessRule.requireScope[Schema, InlineHelperOrCommand](AppScope.ManageOrders),
    AccessRule.requireScope[Schema, InlineHelperOrCommand](AppScope.ViewOrders)
  )

case class ScopeOrInlineHelperCommand(note: String)
object ScopeOrInlineHelperCommand
    extends CommandSpec[Schema, Any, ScopeOrInlineHelperCommand, Any]:
  def access = AccessRule
    .requireScope[Schema, ScopeOrInlineHelperCommand](AppScope.ShipOrders)
    .or(
      AccessHelpers.eitherOrShip(
        AccessRule.requireScope[Schema, ScopeOrInlineHelperCommand](AppScope.ManageOrders),
        AccessRule.requireScope[Schema, ScopeOrInlineHelperCommand](AppScope.ViewOrders)
      )
    )

case class InlineArgumentReturnCommand(note: String)
object InlineArgumentReturnCommand
    extends CommandSpec[Schema, Any, InlineArgumentReturnCommand, Any]:
  def access: AccessRule[Schema, Any, InlineArgumentReturnCommand, Any] =
    AccessHelpers.managed[InlineArgumentReturnCommand](
      if AccessFlags.isPublicEnabled then
        return AccessRule.public[Schema, InlineArgumentReturnCommand]
      else ()
    )

case class ReorderedArgumentReturnCommand(note: String)
object ReorderedArgumentReturnCommand
    extends CommandSpec[Schema, Any, ReorderedArgumentReturnCommand, Any]:
  def access: AccessRule[Schema, Any, ReorderedArgumentReturnCommand, Any] =
    AccessHelpers.scopedTo[ReorderedArgumentReturnCommand](
      scope = AppScope.ManageOrders,
      ignored =
        if AccessFlags.isPublicEnabled then
          return AccessRule.public[Schema, ReorderedArgumentReturnCommand]
        else ()
    )

case class OrOperandReturnCommand(note: String)
object OrOperandReturnCommand extends CommandSpec[Schema, Any, OrOperandReturnCommand, Any]:
  def access: AccessRule[Schema, Any, OrOperandReturnCommand, Any] =
    AccessRule
      .requireScope[Schema, OrOperandReturnCommand](AppScope.ViewOrders)
      .or(
        AccessHelpers.managed[OrOperandReturnCommand](
          if AccessFlags.isPublicEnabled then
            return AccessRule.public[Schema, OrOperandReturnCommand]
          else ()
        )
      )

case class ReceiverReturnCommand(note: String)
object ReceiverReturnCommand extends CommandSpec[Schema, Any, ReceiverReturnCommand, Any]:
  def access: AccessRule[Schema, Any, ReceiverReturnCommand, Any] =
    AccessHelpers
      .managed[ReceiverReturnCommand](
        if AccessFlags.isPublicEnabled then
          return AccessRule.public[Schema, ReceiverReturnCommand]
        else ()
      )
      .or(AccessRule.requireScope[Schema, ReceiverReturnCommand](AppScope.ViewOrders))

case class NestedInlineHelperCommand(note: String)
object NestedInlineHelperCommand
    extends CommandSpec[Schema, Any, NestedInlineHelperCommand, Any]:
  def access = AccessHelpers.eitherOrShip(
    AccessHelpers.eitherOrShip(
      AccessRule.requireScope[Schema, NestedInlineHelperCommand](AppScope.ManageOrders),
      AccessRule.requireScope[Schema, NestedInlineHelperCommand](AppScope.ManageOrders)
    ),
    AccessRule.requireScope[Schema, NestedInlineHelperCommand](AppScope.ViewOrders)
  )

case class InlineStatementCommand(note: String)
object InlineStatementCommand extends CommandSpec[Schema, Any, InlineStatementCommand, Any]:
  def access =
    AccessHelpers.logged(
      AccessRule.requireScope[Schema, InlineStatementCommand](AppScope.ManageOrders)
    )

case class SameUserCommand(userId: String)
object SameUserCommand extends CommandSpec[Schema, Any, SameUserCommand, Any]:
  val access = AccessRule.sameUser[Schema, SameUserCommand](_.userId)

case class UnsupportedBuilderCommand(note: String)
object UnsupportedBuilderCommand extends CommandSpec[Schema, Any, UnsupportedBuilderCommand, Any]:
  val access = AccessRule.when[Schema, Any, UnsupportedBuilderCommand](_.note.nonEmpty)

case class NoAccessCommand(note: String)
object NoAccessCommand extends CommandSpec[Schema, Any, NoAccessCommand, Any]

case class NamedHandlerCommand(note: String)
object NamedHandlerCommand extends CommandSpec[Schema, Any, NamedHandlerCommand, Any]:
  val access = AccessRule.authenticated[Schema, NamedHandlerCommand]

/** A spec declared inside an enclosing object: TASTy spells the module class of the spec
  * `app.Nested$.NestedCommand$` and every reference to it `app.Nested$.NestedCommand`, so linking
  * has to see through the module suffix at the END of the name only.
  */
object Nested:
  case class NestedCommand(note: String)
  object NestedCommand extends CommandSpec[Schema, Any, NestedCommand, Any]:
    val access = AccessRule.requireScope[Schema, NestedCommand](AppScope.ViewOrders)
"""

  private val appMainSource =
    """package app

import marcel.core.*
import marcel.handlers.*

abstract class Handler[A](spec: CommandSpec[Schema, Any, A, Any], label: String)
    extends CommandHandler[Schema, Any, Any, A, Any]

/** Values whose NAMES collide with declarations of the app, and whose symbols are plain strings.
  * The name-intersection pass this replaced could not tell them apart from the real declarations.
  */
object Labels:
  val AuthenticatedCommand: String = "authenticated-command"
  val AuthenticatedHandler: String = "authenticated-handler"

object PublicHandler extends Handler(PublicCommand, Labels.AuthenticatedCommand)

object AuthenticatedHandler extends Handler(AuthenticatedCommand, "")

/** A named parent argument wraps the spec reference in a `NamedArg` node. */
object NamedHandler extends Handler(spec = NamedHandlerCommand, label = "")

object Handlers:
  object NestedHandler extends Handler(Nested.NestedCommand, "")

object AppMain:
  val handlers =
    (PublicHandler, Labels.AuthenticatedHandler, Handlers.NestedHandler, NamedHandler)
"""

  private lazy val actual: AppContractSnapshot =
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-access-surface"))
    def write(relative: String, value: String): Unit =
      val path = root.resolve(relative)
      Files.createDirectories(path.getParent)
      Files.writeString(path, value, StandardCharsets.UTF_8)
    write("project.scala", "//> using scala 3.9.0\n//> using jvm 25\n")
    write("shared/Marcel.scala", frameworkStub)
    write("shared/App.scala", appSource)
    write("shared/Commands.scala", commandSource)
    write("jvm/MarcelJvm.scala", jvmFrameworkStub)
    write("jvm/AppMain.scala", appMainSource)
    AppWorkspace.inspectedJvmAt(root).contract

  private def declared(access: ActualAccess): SpecAccess = SpecAccess.Declared(access)

  private def access(ref: String): SpecAccess =
    actual.operations.find(_.ref == ref).getOrElse(fail(s"operation $ref missing")).access

  private def lineOf(source: String, declaration: String): Int =
    val index = source.indexOf(declaration)
    assert(index >= 0, s"'$declaration' not found in the fixture")
    source.take(index).count(_ == '\n') + 1

  test("public and authenticated builders classify by symbol, never by surrounding text") {
    assertEquals(access("PublicCommand"), declared(ActualAccess.Public))
    assertEquals(access("OptionalActorCommand"), declared(ActualAccess.Public))
    assertEquals(access("AuthenticatedCommand"), declared(ActualAccess.Authenticated))
    // A comment or a string naming AccessRule.public never classifies a spec.
    assertEquals(access("CommentedCommand"), declared(ActualAccess.Authenticated))
  }

  test("an .and composition is custom, whichever builders it joins") {
    assertEquals(access("AndComposedCommand"), declared(ActualAccess.Custom))
    // The runtime denies anonymous users, so it is not public.
    assertEquals(access("PublicAndScopeCommand"), declared(ActualAccess.Custom))
    // The runtime always requires ship-orders: not any-of the three.
    assertEquals(access("AnyScopeAndScopeCommand"), declared(ActualAccess.Custom))
  }

  test("an .or mixing authenticated or public with another rule is custom") {
    assertEquals(access("ScopeOrAuthenticatedCommand"), declared(ActualAccess.Custom))
    assertEquals(access("AuthenticatedOrPredicateCommand"), declared(ActualAccess.Custom))
    assertEquals(access("ReversedComposedCommand"), declared(ActualAccess.Custom))
  }

  test("requireAllScopes or-ed with a scope rule is custom, not all-of every scope") {
    assertEquals(access("AllScopesOrScopeCommand"), declared(ActualAccess.Custom))
  }

  test("scope builders carry their scopes and composition mode") {
    val bothScopes = NonEmptySet.of("manage-orders", "view-orders")
    assertEquals(
      access("AnyScopedCommand"),
      declared(ActualAccess.Scoped(bothScopes, ScopeMode.Any))
    )
    assertEquals(
      access("AllScopedCommand"),
      declared(ActualAccess.Scoped(bothScopes, ScopeMode.All))
    )
    assertEquals(
      access("OneScopeCommand"),
      declared(ActualAccess.Scoped(NonEmptySet.of("manage-orders"), ScopeMode.All))
    )
    // A single requireScope chained with `.or` is an any-of composition.
    assertEquals(
      access("EitherScopeCommand"),
      declared(ActualAccess.Scoped(bothScopes, ScopeMode.Any))
    )
    assertEquals(
      access("AnyScopeOrScopeCommand"),
      declared(
        ActualAccess.Scoped(
          NonEmptySet.of("manage-orders", "ship-orders", "view-orders"),
          ScopeMode.Any
        )
      )
    )
    assertEquals(
      access("FrameworkScopeCommand"),
      declared(ActualAccess.Scoped(NonEmptySet.of("marcel:admin"), ScopeMode.All))
    )
  }

  test("an access member whose block imports names first classifies by its final builder") {
    val manageOrders = declared(ActualAccess.Scoped(NonEmptySet.of("manage-orders"), ScopeMode.All))
    assertEquals(access("ImportedScopeCommand"), manageOrders)
    assertEquals(access("ImportedAuthenticatedCommand"), declared(ActualAccess.Authenticated))
    assertEquals(access("BracedScopeCommand"), manageOrders)
  }

  test("an access rule after a statement other than an import is custom") {
    // Public whenever the flag is set, through the early return.
    assertEquals(access("EarlyReturnCommand"), declared(ActualAccess.Custom))
    assertEquals(access("InlineStatementCommand"), declared(ActualAccess.Custom))
  }

  test("a transparent inline helper's rule arguments are read through its bindings") {
    assertEquals(
      access("InlineHelperOrCommand"),
      declared(
        ActualAccess.Scoped(
          NonEmptySet.of("manage-orders", "ship-orders", "view-orders"),
          ScopeMode.Any
        )
      )
    )
  }

  test("an inline helper as the right operand of .or is read through its own bindings") {
    val threeRoles = NonEmptyList.of("manager", "viewer", "shipper")
    assertEquals(
      access("ScopeOrInlineHelperCommand"),
      declared(
        ActualAccess.Scoped(
          NonEmptySet.of("manage-orders", "ship-orders", "view-orders"),
          ScopeMode.Any
        )
      )
    )
    assertEquals(
      accessMismatches("ScopeOrInlineHelperCommand", Access.Scoped(threeRoles, ScopeMode.Any)),
      Nil
    )
  }

  test("an inline helper whose argument can return early is custom, never its scope") {
    assertEquals(access("InlineArgumentReturnCommand"), declared(ActualAccess.Custom))
    assertEquals(
      accessMismatches("InlineArgumentReturnCommand", Access.Scoped(NonEmptyList.of("manager")))
        .map(issue => (issue.path, issue.actual)),
      List(("domains[0].cases[0].access", Some(Json.obj("kind" -> "custom".asJson))))
    )
  }

  test("a returning argument the compiler lifts out of reordered named arguments is custom") {
    assertEquals(access("ReorderedArgumentReturnCommand"), declared(ActualAccess.Custom))
    assertEquals(
      accessMismatches("ReorderedArgumentReturnCommand", Access.Scoped(NonEmptyList.of("manager")))
        .map(issue => (issue.path, issue.actual)),
      List(("domains[0].cases[0].access", Some(Json.obj("kind" -> "custom".asJson))))
    )
  }

  private def assertReturningHelperIsCustom(commandRef: String): Unit =
    val managerOrViewer = Access.Scoped(NonEmptyList.of("manager", "viewer"), ScopeMode.Any)
    assertEquals(access(commandRef), declared(ActualAccess.Custom))
    assertEquals(
      accessMismatches(commandRef, managerOrViewer).map(issue => (issue.path, issue.actual)),
      List(("domains[0].cases[0].access", Some(Json.obj("kind" -> "custom".asJson))))
    )

  test("a returning inline helper as an .or operand is custom") {
    assertReturningHelperIsCustom("OrOperandReturnCommand")
  }

  test("a returning inline helper as an .or receiver is custom") {
    assertReturningHelperIsCustom("ReceiverReturnCommand")
  }

  test("a transparent inline helper nested in another one's argument is read exactly") {
    assertEquals(
      access("NestedInlineHelperCommand"),
      declared(
        ActualAccess.Scoped(
          NonEmptySet.of("manage-orders", "ship-orders", "view-orders"),
          ScopeMode.Any
        )
      )
    )
  }

  test("unsupported builders are custom, and a spec without an access member is uninspectable") {
    assertEquals(access("SameUserCommand"), declared(ActualAccess.Custom))
    assertEquals(access("UnsupportedBuilderCommand"), declared(ActualAccess.Custom))
    assertEquals(access("NoAccessCommand"), SpecAccess.Uninspectable)
  }

  test("a scope builder given a computed scope is scoped access with an unreadable scope") {
    assertEquals(access("ComputedScopeCommand"), declared(ActualAccess.UnreadableScope))
  }

  test("a scope builder given a spread sequence of scopes is unreadable, even when empty") {
    assertEquals(access("SpreadAnyScopeCommand"), declared(ActualAccess.UnreadableScope))
    assertEquals(access("SpreadAllScopesCommand"), declared(ActualAccess.UnreadableScope))
  }

  test("a scope builder with one readable and one computed scope is unreadable as a whole") {
    assertEquals(access("MixedScopeCommand"), declared(ActualAccess.UnreadableScope))
    assertEquals(access("ScopeOrComputedScopeCommand"), declared(ActualAccess.UnreadableScope))
  }

  test("a right-nested .or chain of scope rules is any-of over every scope") {
    assertEquals(
      access("RightNestedOrCommand"),
      declared(
        ActualAccess.Scoped(
          NonEmptySet.of("manage-orders", "ship-orders", "view-orders"),
          ScopeMode.Any
        )
      )
    )
  }

  test("a scope .or chain is custom when an operand is an .and or a reference") {
    assertEquals(access("ScopeOrAndCommand"), declared(ActualAccess.Custom))
    assertEquals(access("ScopeOrReferenceCommand"), declared(ActualAccess.Custom))
  }

  test("a custom composition is custom even when one of its scopes is unreadable") {
    assertEquals(access("ComputedScopeOrAuthenticatedCommand"), declared(ActualAccess.Custom))
  }

  private def accessMismatches(commandRef: String, contractAccess: Access): List[Diagnostic] =
    val rule = Rule(
      "can-run",
      "Quem executa",
      None,
      List("run"),
      RuleSeverity.Blocking,
      Enforcement.AccessRule("can-run", "CANNOT_RUN")
    )
    val command = UseCase.Command(
      "run",
      "Executar",
      commandRef,
      NonEmptyList.one(Effect.EmitEvent("Ran")),
      access = contractAccess
    )
    val document = ContractFixtures.initializedDocument.copy(
      model = ContractModel(roles =
        List(
          Role("manager", "Gerente", "manage-orders", "Gerencia pedidos."),
          Role("viewer", "Leitor", "view-orders", "Consulta pedidos."),
          Role("shipper", "Expedidor", "ship-orders", "Despacha pedidos.")
        )
      ),
      domains = List(Domain("orders", None, None, List(command), List(rule), Nil))
    )
    ContractDiff
      .compare(ContractFixtures.loadedContract(document), actual)
      .filter(_.code == DriftCode.AccessMismatch)

  test("an unreadable scope never matches a contract's custom access") {
    val mismatches = accessMismatches("ComputedScopeCommand", Access.Custom("can-run"))
    assertEquals(
      mismatches.map(issue => (issue.path, issue.expected, issue.actual)),
      List(
        (
          "domains[0].cases[0].access",
          Some(Json.obj("kind" -> "custom".asJson)),
          Some(Json.obj("kind" -> "scoped".asJson, "readable" -> false.asJson))
        )
      )
    )
    assertEquals(mismatches.map(_.hint), List(None))
  }

  test("a partly readable scope set never matches the readable part alone") {
    val managerOnly = Access.Scoped(NonEmptyList.of("manager"))
    assertEquals(accessMismatches("OneScopeCommand", managerOnly), Nil)
    assertEquals(
      accessMismatches("MixedScopeCommand", managerOnly).map(issue =>
        (issue.path, issue.hint.isDefined)
      ),
      List(("domains[0].cases[0].access", true))
    )
  }

  test("a scope rule or-ed with a non-scope rule is custom, never the scope alone") {
    assertEquals(access("ScopeOrSameUserCommand"), declared(ActualAccess.Custom))
    assertEquals(
      accessMismatches("ScopeOrSameUserCommand", Access.Scoped(NonEmptyList.of("manager")))
        .map(_.path),
      List("domains[0].cases[0].access")
    )
  }

  test("a scope rule and-ed with a predicate is custom, never the scope alone") {
    assertEquals(access("ScopeAndPredicateCommand"), declared(ActualAccess.Custom))
  }

  test("a custom composition mismatches the literal access it resembles, with the custom hint") {
    def customMismatch(
        commandRef: String,
        contractAccess: Access
    ): List[(String, Option[Json], Boolean)] =
      accessMismatches(commandRef, contractAccess).map(issue =>
        (
          issue.path,
          issue.actual,
          issue.hint.exists(_.contains("If the rule is intended as written, declare custom access"))
        )
      )
    val customFound =
      List(("domains[0].cases[0].access", Some(Json.obj("kind" -> "custom".asJson)), true))
    val threeRoles = NonEmptyList.of("manager", "viewer", "shipper")
    assertEquals(
      customMismatch("PublicAndScopeCommand", Access.Scoped(NonEmptyList.of("manager"))),
      customFound
    )
    assertEquals(
      customMismatch("AnyScopeAndScopeCommand", Access.Scoped(threeRoles, ScopeMode.Any)),
      customFound
    )
    assertEquals(
      customMismatch("AuthenticatedOrPredicateCommand", Access.Authenticated),
      customFound
    )
    assertEquals(
      customMismatch("AllScopesOrScopeCommand", Access.Scoped(threeRoles, ScopeMode.All)),
      customFound
    )
    assertEquals(customMismatch("SameUserCommand", Access.Authenticated), customFound)
    assertEquals(
      customMismatch("EarlyReturnCommand", Access.Scoped(NonEmptyList.of("manager"))),
      customFound
    )
    assertEquals(
      customMismatch(
        "ScopeOrReferenceCommand",
        Access.Scoped(NonEmptyList.of("manager", "viewer"), ScopeMode.Any)
      ),
      customFound
    )
    assertEquals(
      customMismatch("ScopeAndPredicateCommand", Access.Scoped(NonEmptyList.of("manager"))),
      customFound
    )
    assertEquals(accessMismatches("AllScopesOrScopeCommand", Access.Custom("can-run")), Nil)
  }

  test("an .or chain of any-of scope rules matches the any-of contract over their union") {
    val threeRoles = NonEmptyList.of("manager", "viewer", "shipper")
    assertEquals(
      accessMismatches("AnyScopeOrScopeCommand", Access.Scoped(threeRoles, ScopeMode.Any)),
      Nil
    )
  }

  test("two scopes under all-of mismatch a contract that admits any of them") {
    def bothRoles(mode: ScopeMode): Access =
      Access.Scoped(NonEmptyList.of("manager", "viewer"), mode)
    assertEquals(
      accessMismatches("AllScopedCommand", bothRoles(ScopeMode.Any)).map(_.path),
      List("domains[0].cases[0].access")
    )
    assertEquals(accessMismatches("AllScopedCommand", bothRoles(ScopeMode.All)), Nil)
  }

  test("handlers link to the spec their parent was applied to, not to same-named identifiers") {
    def handler(ref: String): Option[SourceLocation] =
      actual.operations.find(_.ref == ref).getOrElse(fail(s"operation $ref missing")).handler

    // `Labels.AuthenticatedCommand` is a String that merely spells a spec's name: it does not make
    // this handler ambiguous, and it does not link AuthenticatedCommand to PublicHandler.
    assertEquals(
      handler("PublicCommand"),
      Some(SourceLocation("jvm/AppMain.scala", lineOf(appMainSource, "object PublicHandler")))
    )
    assertEquals(
      handler("AuthenticatedCommand"),
      Some(
        SourceLocation("jvm/AppMain.scala", lineOf(appMainSource, "object AuthenticatedHandler"))
      )
    )
    // A spec and a handler declared inside enclosing objects: their symbols carry an inner module
    // suffix (`app.Nested$.NestedCommand`) that must not break the match.
    assertEquals(
      handler("NestedCommand"),
      Some(SourceLocation("jvm/AppMain.scala", lineOf(appMainSource, "object NestedHandler")))
    )
    assertEquals(
      access("NestedCommand"),
      declared(ActualAccess.Scoped(NonEmptySet.of("view-orders"), ScopeMode.All))
    )

    // A named parent argument (`Handler(spec = ...)`) wraps the spec reference in a NamedArg.
    assertEquals(
      handler("NamedHandlerCommand"),
      Some(SourceLocation("jvm/AppMain.scala", lineOf(appMainSource, "object NamedHandler")))
    )
  }

  test("registration matches the registered handler symbol, not an identifier of the same name") {
    // `Labels.AuthenticatedHandler` is a String listed next to real handlers; it registers nothing,
    // while the handler nested in an enclosing object and the one with a named parent argument do.
    assertEquals(
      actual.registrations.map(_.ref),
      List("NamedHandlerCommand", "NestedCommand", "PublicCommand")
    )
  }
