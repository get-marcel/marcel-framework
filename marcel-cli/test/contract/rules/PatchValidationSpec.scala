package marcel.cli.contract.rules

import cats.data.NonEmptyList
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import munit.FunSuite

final class PatchValidationSpec extends FunSuite:

  private val task = Entity(
    "task",
    "Tarefa",
    "Task",
    "Uma tarefa.",
    List(
      Field("title", "Título", ValueShape.Text(minLength = Some(1))),
      Field("description", "Descrição", ValueShape.Text(), required = false),
      Field("lastViewedAt", "Vista em", ValueShape.DateTime, required = false)
    ),
    visibility = Visibility.Authenticated
  )

  private def patch(entity: String, shape: String, fields: String*): PatchArgument =
    PatchArgument(
      entity,
      "Edição",
      PatchOf(entity, shape, NonEmptyList.fromListUnsafe(fields.toList))
    )

  private def taskPatch(fields: String*): PatchArgument = patch("task", "TaskDetails", fields*)

  private def command(
      id: String,
      ref: String,
      args: List[Argument],
      effects: NonEmptyList[Effect] = NonEmptyList.of(Effect.Update("task")),
      access: Access = Access.Authenticated
  ): UseCase.Command =
    UseCase.Command(
      id,
      id,
      ref,
      effects,
      description = Some("Edita."),
      args = args,
      access = access
    )

  private def document(cases: List[UseCase], entities: List[Entity] = List(task)) =
    ContractFixtures.initializedDocument.copy(
      model = ContractModel(entities = entities),
      domains = List(Domain("main", None, None, cases, Nil, Nil))
    )

  private def edit(args: List[Argument], effects: NonEmptyList[Effect]): ContractDocument =
    document(List(command("edit-task", "EditTaskCommand", args, effects)))

  private def findings(document: ContractDocument, code: ContractCode): List[String] =
    ContractFixtures.findingsOf(document).collect { case (`code`, path) => path }

  private def messages(document: ContractDocument, code: ContractCode): List[String] =
    ContractFixtures.issuesOf(document).filter(_.code == code).map(_.message)

  private val updateTask = NonEmptyList.of(Effect.Update("task"))

  private val ownedTask = task.copy(
    fields = task.fields :+ Field("ownerId", "Dono", ValueShape.Reference(SystemEntity.User.id)),
    ownership = Some(Ownership("ownerId"))
  )

  test("PATCH_FIELD_NOT_EDITABLE: a patch never edits the owner or the lifecycle state") {
    val document = ContractFixtures.valid
    val appointment = document.model.entities.head
    val withOwner = appointment.copy(
      fields = appointment.fields :+ Field("ownerId", "Dono", ValueShape.Reference("user")),
      ownership = Some(Ownership("ownerId"))
    )
    val reschedule = command(
      "reschedule",
      "RescheduleCommand",
      List(patch("appointment", "Rescheduling", "status", "ownerId")),
      NonEmptyList.of(Effect.Update("appointment"))
    )
    val contract = document.copy(
      model = document.model.copy(entities = withOwner :: document.model.entities.tail),
      domains = document.domains :+ Domain("edits", None, None, List(reschedule), Nil, Nil)
    )
    val path = s"domains[${document.domains.length}].cases[0].args[0].type"
    assertEquals(
      findings(contract, ContractCode.PatchFieldNotEditable),
      List(s"$path.fields[0]", s"$path.fields[1]")
    )
  }

  test("PATCH_WITHOUT_UPDATE: a patch needs a single-row update of its entity") {
    val logEntry = Entity(
      "log-entry",
      "Registro",
      "LogEntry",
      "Um registro.",
      List(Field("text", "Texto", ValueShape.Text())),
      visibility = Visibility.Authenticated,
      recordKind = RecordKind.ImmutableRecord
    )
    def amend(effect: Effect): ContractDocument =
      document(
        List(
          command(
            "amend-entry",
            "AmendEntryCommand",
            List(patch("log-entry", "EntryText", "text").copy(name = "entry")),
            NonEmptyList.of(effect)
          )
        ),
        List(logEntry)
      )
    val created = ContractFixtures.findingsOf(amend(Effect.Create("log-entry")))
    val updated = ContractFixtures.findingsOf(amend(Effect.Update("log-entry")))
    assert(created.contains(ContractCode.PatchWithoutUpdate -> "domains[0].cases[0].args[0].type"))
    assert(!updated.exists(_._1 == ContractCode.PatchWithoutUpdate), updated)
    assert(
      updated.contains(
        ContractCode.RecordUpdateForbidden -> "domains[0].cases[0].effects[0].entity"
      )
    )
    val manyRows = Effect.Update("task", cardinality = Cardinality(0, None))
    assertEquals(
      findings(
        edit(List(taskPatch("title")), NonEmptyList.of(manyRows)),
        ContractCode.PatchWithoutUpdate
      ),
      List("domains[0].cases[0].args[0].type")
    )
  }

  test("PATCH_FIELD_NOT_UPDATED: every patch field is among the fields the update lists") {
    val titleOnly = NonEmptyList.of(Effect.Update("task", fields = List("title")))
    assertEquals(
      List(
        findings(
          edit(List(taskPatch("title", "description")), titleOnly),
          ContractCode.PatchFieldNotUpdated
        ),
        findings(
          edit(List(taskPatch("title", "description")), updateTask),
          ContractCode.PatchFieldNotUpdated
        )
      ),
      List(List("domains[0].cases[0].args[0].type.fields[1]"), Nil)
    )
  }

  test("FILE_PLACEMENT_FORBIDDEN: a patch never selects a stored-file field") {
    val withScan = task.copy(fields = task.fields :+ Field("scan", "Arquivo", ValueShape.File))
    assertEquals(
      findings(
        document(
          List(command("edit-task", "EditTaskCommand", List(taskPatch("title", "scan")))),
          List(withScan)
        ),
        ContractCode.FilePlacementForbidden
      ),
      List("domains[0].cases[0].args[0].type.fields[1]")
    )
  }

  test("PATCH_SHAPE_NAME_COLLISION: a shape name is free and names one entity and field list") {
    def named(shape: String): ContractDocument =
      edit(List(patch("task", shape, "title")), updateTask)
    val taken = List(
      "Task",
      "Patch",
      "PatchShape",
      "PatchSchema",
      "EditTaskHandler",
      "ContractAccess",
      "ContractPolicies",
      "RuleErrors"
    )
    assertEquals(
      (taken :+ "TaskDetails")
        .map(shape => findings(named(shape), ContractCode.PatchShapeNameCollision)),
      List.fill(taken.length)(List("domains[0].cases[0].args[0].type.shape")) :+ Nil
    )
    val project = task.copy(id = "project", title = "Projeto", ref = "Project")
    def alongside(other: PatchArgument, entities: List[Entity] = List(task)): List[String] =
      val first = command("edit-task", "EditTaskCommand", List(taskPatch("title", "description")))
      val second = command(
        "retitle",
        "RetitleCommand",
        List(other),
        NonEmptyList.of(Effect.Update(other.name))
      )
      messages(document(List(first, second), entities), ContractCode.PatchShapeNameCollision)
    val firstPath = "domains[0].cases[0].args[0].type.shape"
    assertEquals(
      List(
        alongside(taskPatch("title")),
        alongside(taskPatch("description", "title")),
        alongside(patch("project", "TaskDetails", "title", "description"), List(task, project)),
        alongside(taskPatch("title", "description"))
      ),
      List(
        List(s"patch shape 'TaskDetails' edits other fields than the patch at '$firstPath'"),
        List(
          s"patch shape 'TaskDetails' lists its fields in another order than the patch at '$firstPath'"
        ),
        List(s"patch shape 'TaskDetails' patches another entity than the patch at '$firstPath'"),
        Nil
      )
    )
  }

  test("PATCH_SHAPE_NAME_COLLISION: a transition no command drives reserves its handler name") {
    val document = ContractFixtures.valid
    def voiding(shape: String): ContractDocument =
      document.copy(domains =
        document.domains :+ Domain(
          "edits",
          None,
          None,
          List(
            command(
              "edit-invoice",
              "EditInvoiceCommand",
              List(patch("invoice", shape, "status")),
              NonEmptyList.of(Effect.Update("invoice"))
            )
          ),
          Nil,
          Nil
        )
      )
    assertEquals(
      List("InvoiceVoidHandler", "InvoiceSettleHandler").map(shape =>
        messages(voiding(shape), ContractCode.PatchShapeNameCollision)
      ),
      List(
        List(
          "patch shape 'InvoiceVoidHandler' already belongs to the handler of transition " +
            "invoice.void"
        ),
        Nil
      )
    )
  }

  test("a handler name reserves no object shape name outside a patch") {
    val ticket = Entity(
      "ticket",
      "Chamado",
      "Ticket",
      "Um chamado.",
      List(
        Field(
          "handler",
          "Responsável",
          ValueShape.ObjectOf(List(Field("name", "Nome", ValueShape.Text())))
        )
      ),
      visibility = Visibility.Authenticated
    )
    val open = command(
      "open-ticket",
      "TicketCommand",
      List(ticket.fields.head),
      NonEmptyList.of(Effect.Create("ticket"))
    )
    assertEquals(
      findings(document(List(open), List(ticket)), ContractCode.DerivedDtoNameCollision),
      Nil
    )
  }

  test("owner access accepts a patch of the owner entity and refuses one of another entity") {
    val ownedProject = ownedTask.copy(id = "project", title = "Projeto", ref = "Project")
    def ownedEdit(ownerEntity: String): List[String] =
      findings(
        document(
          List(
            command(
              "edit-task",
              "EditTaskCommand",
              List(taskPatch("title")),
              access = Access.Owner("task", ownerEntity)
            )
          ),
          List(ownedTask, ownedProject)
        ),
        ContractCode.OwnerArgumentTypeMismatch
      )
    assertEquals(
      List(ownedEdit("task"), ownedEdit("project")),
      List(Nil, List("domains[0].cases[0].access.argument"))
    )
  }
