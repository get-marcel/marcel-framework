// Deliberately OUTSIDE the `marcel` package: this file simulates app code (generated apps live in
// `package app`), so `private[marcel]` members must be invisible here. Everything in this spec
// would compile fine from `marcel.test` — the point is that it must NOT from anywhere else.
package apptest

import io.circe.Codec
import marcel.core.{CommandName, CommandSpec}
import marcel.policy.AccessRule
import marcel.read.TypedDb
import marcel.effects.Clock
import munit.FunSuite

import scala.compiletime.testing.typeCheckErrors

object SealFixtures:
  case class Args(value: String) derives Codec.AsObject

  object Spec extends CommandSpec[Any, Unit, Args, Unit]:
    override val name: CommandName = CommandName("seal_fixture")
    def access: AccessRule[Any, Unit, Args, Unit] = AccessRule.public[Any, Args]
    def validate(args: Args, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: Args, db: TypedDb[Any]) = Nil

/** Negative compile checks for the `CommandHandler.system` seal. The flag is a `private[marcel]`
  * FINAL def keyed on the `private[marcel] trait SystemHandlerMarker` mixin: app-package code can
  * neither read it, nor override it (final — a qualified-private `def` alone was still overridable
  * from outside the qualifier, caught by an earlier version of this spec), nor reference the
  * marker. The runtime additionally rejects `system = true` handlers arriving through
  * `RuntimeOptions.handlers` at boot (provenance gate, covered in HandlerNameCollisionSpec) — that
  * one also catches code that spoofs `package marcel` to regain visibility.
  *
  * Snippets use brace syntax (not indentation) because `typeCheckErrors` requires a statically
  * known string and indentation-sensitive parsing inside a literal is brittle.
  */
class SystemFlagSealSpec extends FunSuite:

  // Control: the same handler shape WITHOUT touching `system` typechecks from app-package code.
  // Guards the negative tests below against failing for an unrelated reason (bad fixture path,
  // signature drift).
  test("control: a plain handler subclass typechecks from outside marcel"):
    val errors = typeCheckErrors(
      """new marcel.handlers.CommandHandler[Any, Unit, Any, apptest.SealFixtures.Args, Unit](apptest.SealFixtures.Spec) {
  def handle(args: apptest.SealFixtures.Args, proof: Unit, ports: Any)(using db: marcel.read.TypedDb[Any]) = Right(Nil)
}"""
    )
    assertEquals(errors.map(_.message), Nil)

  test("app code cannot override CommandHandler.system"):
    val errors = typeCheckErrors(
      """new marcel.handlers.CommandHandler[Any, Unit, Any, apptest.SealFixtures.Args, Unit](apptest.SealFixtures.Spec) {
  override def system: Boolean = true
  def handle(args: apptest.SealFixtures.Args, proof: Unit, ports: Any)(using db: marcel.read.TypedDb[Any]) = Right(Nil)
}"""
    )
    assert(
      errors.exists(_.message.contains("system")),
      s"overriding `system` from app-package code should fail naming the member, " +
        s"got: ${errors.map(_.message)}"
    )

  test("app code cannot read CommandHandler.system"):
    val errors = typeCheckErrors(
      "(h: marcel.handlers.CommandHandler[Any, Unit, Any, apptest.SealFixtures.Args, Unit]) => h.system"
    )
    assert(
      errors.exists(_.message.contains("system")),
      s"reading `system` from app-package code should fail naming the member, " +
        s"got: ${errors.map(_.message)}"
    )

  test("app code cannot mix in SystemHandlerMarker"):
    val errors = typeCheckErrors(
      """new marcel.handlers.CommandHandler[Any, Unit, Any, apptest.SealFixtures.Args, Unit](apptest.SealFixtures.Spec) with marcel.handlers.SystemHandlerMarker {
  def handle(args: apptest.SealFixtures.Args, proof: Unit, ports: Any)(using db: marcel.read.TypedDb[Any]) = Right(Nil)
}"""
    )
    assert(
      errors.exists(_.message.contains("SystemHandlerMarker")),
      s"referencing SystemHandlerMarker from app-package code should fail naming the marker, " +
        s"got: ${errors.map(_.message)}"
    )

  test("app code cannot override CommandHandler.asyncPrincipal"):
    val errors = typeCheckErrors(
      """new marcel.handlers.CommandHandler[Any, Unit, Any, apptest.SealFixtures.Args, Unit](apptest.SealFixtures.Spec) {
  override def asyncPrincipal(actor: Option[marcel.core.RefTo[marcel.entity.User]]): marcel.async.JobPrincipal = marcel.async.JobPrincipal.Actor(None)
  def handle(args: apptest.SealFixtures.Args, proof: Unit, ports: Any)(using db: marcel.read.TypedDb[Any]) = Right(Nil)
}"""
    )
    assert(
      errors.exists(_.message.contains("asyncPrincipal")),
      s"overriding `asyncPrincipal` from app-package code should fail naming the member, " +
        s"got: ${errors.map(_.message)}"
    )

  test("app code cannot read CommandHandler.asyncPrincipal"):
    val errors = typeCheckErrors(
      "(h: marcel.handlers.CommandHandler[Any, Unit, Any, apptest.SealFixtures.Args, Unit]) => h.asyncPrincipal(None)"
    )
    assert(
      errors.exists(_.message.contains("asyncPrincipal")),
      s"reading `asyncPrincipal` from app-package code should fail naming the member, " +
        s"got: ${errors.map(_.message)}"
    )
