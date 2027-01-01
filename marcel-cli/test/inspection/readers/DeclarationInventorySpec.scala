package marcel.cli.inspection.readers

import marcel.cli.contract.model.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import munit.FunSuite

class DeclarationInventorySpec extends FunSuite:

  private val extractionFrameworkStub =
    """package marcel

package core {
trait Entity[A]
trait CommandSpec[S, C, A, P]
}

package read {
trait QuerySpec[S, C, A, P, R]
}

package handlers {
trait CommandHandler[S, C, F, A, P]
trait ServerQueryHandler[S, C, F, A, P, R]
}

package policy {
trait MarcelScope
}
"""

  private val extractionAppSource =
    """package app

import java.time.Instant
import marcel.core.*
import marcel.read.*

enum LeadStatus:
  case New, Qualified

case class Lead(
    id: String,
    createdAt: Instant,
    updatedAt: Instant,
    name: String,
    status: LeadStatus
) extends Entity[Lead]

case class CreateLeadCommand(name: String)
object CreateLeadCommand extends CommandSpec[Any, Any, CreateLeadCommand, Any]

case class ListLeadsArgs(status: LeadStatus)
object ListLeadsQuery extends QuerySpec[Any, Any, ListLeadsArgs, Any, List[Lead]]

case class Schema(leads: Lead)

class LeadService(val repositoryName: String):
  def find(name: String): String = name

object LeadDefaults:
  val repositoryName = "leads"
"""

  private val extractionAppMainSource =
    """package app

import marcel.core.*
import marcel.handlers.*
import marcel.read.*

abstract class Handler[A](spec: CommandSpec[Any, Any, A, Any])
    extends CommandHandler[Any, Any, Any, A, Any]
abstract class ServerQuery[A, R](spec: QuerySpec[Any, Any, A, Any, R])
    extends ServerQueryHandler[Any, Any, Any, A, Any, R]

object CreateLeadHandler extends Handler(CreateLeadCommand)
object ListLeadsHandler extends ServerQuery({ require(true); ListLeadsQuery })

object AppMain:
  def handlers = List(CreateLeadHandler)
  def queries = List(ListLeadsHandler)
"""

  test("the inventory lists only members the source declares, never compiler-synthetic ones") {
    AppWorkspace.inspectedJvm("marcel-declaration-inventory-synthetic")(
      "shared/App.scala" ->
        """package app

case class Lead(id: String, name: String):
  override def toString: String = name
  def label: String = s"$id:$name"
"""
    ) { (_, inspected) =>
      val actual = inspected.contract
      val lead = actual.declarations
        .find(declaration =>
          declaration.ref == "Lead" && declaration.kind == DeclarationKind.CaseClass
        )
        .getOrElse(fail(s"Lead not inventoried: ${actual.declarations}"))

      assertEquals(lead.methods.toSet, Set("toString", "label"))
      assertEquals(lead.values.toSet, Set("id", "name"))
    }
  }

  test("an object named like a handler is a declaration but not a handler") {
    AppWorkspace.inspectedJvm("marcel-declaration-inventory-handlers")(
      "shared/App.scala" ->
        """package app

case class Lead(id: String, name: String)
""",
      "jvm/Handlers.scala" ->
        """package app

object CreateLeadHandler
"""
    ) { (_, inspected) =>
      val actual = inspected.contract
      assert(actual.products.map(_.ref).contains("Lead"), actual.products.map(_.ref).toString)
      assert(actual.declarations.exists(_.ref == "CreateLeadHandler"), actual.declarations.toString)
      assertEquals(actual.handlers.map(_.ref), Nil)
    }
  }

  test("a declaration extending PatchShape records the entity and fields it patches") {
    AppWorkspace.inspectedJvm("marcel-declaration-inventory-patch-shape")(
      "shared/Marcel.scala" ->
        """package marcel.entity

trait PatchShape[E]
""",
      "shared/App.scala" ->
        """package app

import marcel.entity.PatchShape

case class Task(id: String, title: String)
case class TaskDetails(title: String) extends PatchShape[Task]
object TaskName
"""
    ) { (_, inspected) =>
      assertEquals(
        inspected.contract.declarations
          .filter(declaration => Set("Task", "TaskDetails", "TaskName")(declaration.ref))
          .map(declaration => declaration.ref -> declaration.patchShape),
        List(
          "Task" -> None,
          "TaskDetails" -> Some(ActualPatchShape("TaskDetails", Some("Task"), List("title"))),
          "TaskName" -> None
        )
      )
    }
  }

  test("public inspection covers class decisions and def-based AppMain registrations") {
    AppWorkspace.inspectedJvm("marcel-class-inspection")(
      "shared/Marcel.scala" -> extractionFrameworkStub,
      "shared/App.scala" -> extractionAppSource,
      "jvm/AppMain.scala" -> extractionAppMainSource
    ) { (_, inspected) =>
      val actual = inspected.contract
      val declarationKinds =
        actual.declarations.map(declaration => declaration.ref -> declaration.kind).toSet

      assert(declarationKinds("LeadStatus" -> DeclarationKind.Enum), actual.declarations.toString)
      assert(declarationKinds("Lead" -> DeclarationKind.CaseClass), actual.declarations.toString)
      assert(declarationKinds("LeadService" -> DeclarationKind.Class), actual.declarations.toString)
      assert(
        declarationKinds("LeadDefaults" -> DeclarationKind.Object),
        actual.declarations.toString
      )
      assertEquals(
        actual.declarations.find(_.ref == "LeadService").map(_.methods.contains("find")),
        Some(true)
      )

      assertEquals(actual.entities.map(_.ref), List("Lead"))
      assertEquals(
        actual.enums.map(value => value.ref -> value.values),
        List("LeadStatus" -> List("New", "Qualified"))
      )
      assertEquals(actual.schemaEntities, List("Lead"))
      assertEquals(actual.schemaLabels, List(ActualSchemaLabel("Lead", "leads")))
      assertEquals(
        actual.products.map(_.ref),
        List("CreateLeadCommand", "Lead", "ListLeadsArgs", "Schema")
      )

      val operations = actual.operations.map(operation => operation.ref -> operation).toMap
      assertEquals(operations("CreateLeadCommand").kind, OperationKind.Command)
      assertEquals(operations("CreateLeadCommand").resultType, None)
      assertEquals(operations("CreateLeadCommand").arguments.map(_.name), List("name"))
      assertEquals(operations("ListLeadsQuery").kind, OperationKind.ExternalQuery)
      assertEquals(
        operations("ListLeadsQuery").resultType.map(_.contractSpelling),
        Some("List[Lead]")
      )
      assertEquals(operations("ListLeadsQuery").argumentRef, Some("ListLeadsArgs"))

      assertEquals(
        actual.handlers.map(handler => (handler.ref, handler.operationRefs, handler.registered)),
        List(
          ("CreateLeadHandler", List("CreateLeadCommand"), true),
          ("ListLeadsHandler", List("ListLeadsQuery"), true)
        )
      )
      assertEquals(
        actual.registrations.map(_.ref),
        List("CreateLeadCommand", "ListLeadsQuery")
      )
    }
  }
