package marcel.cli.inspection.readers

import marcel.cli.compile.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import munit.FunSuite

/** Checks handler durability facts used by completeness. */
class PureHandlerSurfaceSpec extends FunSuite:

  private val handlerStub =
    """package marcel

package handlers {
import marcel.core.*

trait CommandHandler[S, AuthContext, Ports, A, P]

abstract class PureHandler[S, AuthContext, A](spec: CommandSpec[S, AuthContext, A, Any])
    extends CommandHandler[S, AuthContext, Any, A, Any]
}
"""

  private val appSource =
    """package app

import marcel.core.*
import marcel.handlers.*

case class Draft(name: String)

case class CreateItemCommand(name: String)
object CreateItemCommand extends CommandSpec[Any, Any, CreateItemCommand, Any]:
  def optimisticHint(args: CreateItemCommand): List[Draft] = Nil

case class RenameItemCommand(name: String)
object RenameItemCommand extends CommandSpec[Any, Any, RenameItemCommand, Any]:
  def optimisticHint(args: RenameItemCommand): List[Draft] = List.empty

case class ArchiveItemCommand(ref: String)
object ArchiveItemCommand extends CommandSpec[Any, Any, ArchiveItemCommand, Any]:
  def optimisticHint(args: ArchiveItemCommand): List[Draft] = ???

case class SendMailCommand(to: String)
object SendMailCommand extends CommandSpec[Any, Any, SendMailCommand, Any]:
  def optimisticHint(args: SendMailCommand): List[Draft] = List(Draft(args.to))

// An app-level alias, exactly like the skeleton's jvm/Handlers.scala — `pure` must be decided on
// the BASE CLASSES, not on the parent's spelling.
abstract class AppPureHandler[A](spec: CommandSpec[Any, Any, A, Any])
    extends PureHandler[Any, Any, A](spec)

abstract class AppHandler[A](spec: CommandSpec[Any, Any, A, Any])
    extends CommandHandler[Any, Any, Any, A, Any]

object CreateItemHandler extends AppPureHandler[CreateItemCommand](CreateItemCommand)
object RenameItemHandler extends AppPureHandler[RenameItemCommand](RenameItemCommand)
object ArchiveItemHandler extends AppPureHandler[ArchiveItemCommand](ArchiveItemCommand)
object SendMailHandler extends AppHandler[SendMailCommand](SendMailCommand)

object AppMain:
  val handlers = (CreateItemHandler, RenameItemHandler, ArchiveItemHandler, SendMailHandler)
"""

  private lazy val actual: AppContractSnapshot =
    AppWorkspace.inspect("marcel-pure-handler-surface", Platform.Jvm)(
      "shared/access.scala" -> AppWorkspace.accessStub,
      "shared/specs.scala" -> AppWorkspace.specStub,
      "jvm/handlersBase.scala" -> handlerStub,
      "jvm/App.scala" -> appSource
    )

  private def handler(ref: String): ActualHandler =
    actual.handlers.find(_.ref == ref).getOrElse(fail(s"handler $ref missing"))

  private def operation(ref: String): ActualOperation =
    actual.operations.find(_.ref == ref).getOrElse(fail(s"operation $ref missing"))

  test("a handler extending PureHandler through an app alias is pure") {
    assert(handler("CreateItemHandler").isPure)
    assert(handler("CreateItemHandler").registered)
  }

  test("a handler extending CommandHandler directly is not pure") {
    assert(!handler("SendMailHandler").isPure)
    assert(handler("SendMailHandler").registered)
  }

  test("Nil, List.empty and ??? optimisticHint bodies are literally empty") {
    assert(operation("CreateItemCommand").isOptimisticHintEmpty)
    assert(operation("RenameItemCommand").isOptimisticHintEmpty)
    assert(operation("ArchiveItemCommand").isOptimisticHintEmpty)
  }

  test("an optimisticHint that computes drafts is never 'empty'") {
    assert(!operation("SendMailCommand").isOptimisticHintEmpty)
  }
