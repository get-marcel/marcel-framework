package marcel.cli.scaffold

import marcel.cli.workspace.*

/** Test sources kept byte-identical to the framework skeleton copies. */
private[cli] object SkeletonTestSources:

  final case class SkeletonTestFile(
      path: String,
      source: String,
      requiredDeclarations: List[String]
  )

  private val scenarioDeclarations = List("Schema", "AppMain", "CommandPorts", "Ports")

  val files: List[SkeletonTestFile] = List(
    SkeletonTestFile(SourceRoot.Test.path("AppPorts.scala"), appPorts, scenarioDeclarations),
    SkeletonTestFile(SourceRoot.Test.path("AppScenario.scala"), appScenario, scenarioDeclarations),
    SkeletonTestFile(SourceRoot.Test.path("RuntimeUsers.scala"), runtimeUsers, Nil)
  )

  private def appPorts: String =
    """//> using target.platform jvm

package app

import marcel.effects.PortFakes

/** What stands in for this app's ports while a scenario runs — TEST scope, because a fake has no
  * business in the app's composition root.
  *
  * Add one `.withPort[MyPort](new FakeMyPort)` in the SAME edit that adds a port to `Ports` or
  * `CommandPorts`: a port with no fake refuses the run at boot rather than letting a real send go
  * out. The framework's own ports (`Clock`, `Random`, `EmailSender`, `FileStorage`) already have
  * shipped fakes, and `Clock` is the one port a test may not replace — the scenario drives time
  * through the very clock the app reads.
  *
  * NEVER annotate this value: the inferred type is what carries WHICH fake stands in for WHICH
  * port, and that is what makes `world.ports.emailSender.sent` typecheck inside an `.expect`.
  */
object AppPorts:

  val fakes = PortFakes.forApp(AppMain.ports)
"""

  private def appScenario: String =
    """//> using target.platform jvm

package app

import marcel.simulator.Scenario

/** One type parameter instead of five, for every reusable scenario fragment and helper in this app.
  * `AppPorts.fakes.Fakes` names the `(port, fake)` record the fakes value declared — which is the
  * whole reason it is left unannotated over in `test/AppPorts.scala`.
  *
  * A scenario that replaced a fake with `.withPort[P](other)` is no longer an `AppScenario`: pipe
  * the alias-typed fragments first and override the port after.
  */
type AppScenario[Values] = Scenario[Schema, CommandPorts, Ports, AppPorts.fakes.Fakes, Values]
"""

  private def runtimeUsers: String =
    """//> using target.platform jvm

package app

import cats.effect.IO
import marcel.core.*
import marcel.entity.*
import marcel.runtime.*
import marcel.values.*
import marcel.auth.{RegisterUserCommand, RegisterUserHandler}

import java.util.UUID

object RuntimeUsers:
  def register[Auth, CPorts, EPorts](
      runtime: Runtime[IO, Auth, CPorts, EPorts],
      email: String
  ): IO[RefTo[User]] =
    for
      events <- runtime.invoke(
        RegisterUserHandler,
        RegisterUserCommand(Email.unsafe(email), hashedPassword = "unused"),
        clientReqId = ClientReqId(UUID.randomUUID().toString)
      )
      userRef <- IO.fromOption(
        events.collectFirst:
          case created: Event.EntityCreated if created.entity == MarcelEntity.of[User].name =>
            RefTo[User](created.ref.value)
      )(IllegalStateException("RegisterUser persisted no user"))
    yield userRef
"""
