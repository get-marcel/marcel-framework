package marcel.cli.scaffold

import cats.data.NonEmptyList
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.drift.ContractDiff
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import munit.FunSuite

import java.nio.file.{Files, Path}

class ActiveSourceScaffolderSpec extends FunSuite:
  private def matchEntity(visibility: Visibility): Entity =
    Entity("match", "Match", "Match", "A match.", visibility = visibility)

  private val participantsRule = Rule(
    "match-participants",
    "Participants only",
    Some("Only the two players of a match can read it;\n  nobody else sees the row."),
    List("list-matches"),
    RuleSeverity.Blocking,
    Enforcement.AccessRule("match-participants", "MATCH_PARTICIPANTS_ONLY")
  )

  private val noCustomRule: Visibility.Custom => Rule =
    custom => fail(s"a preset visibility read custom rule '${custom.rule}'")

  test("renderReadRule spells a preset visibility as its ReadRule") {
    assertEquals(
      ActiveSourceScaffolder.renderReadRule(matchEntity(Visibility.Public), noCustomRule),
      Some("ReadRuleEntry.of[Schema, AuthContext, Match](ReadRule.public)")
    )
    assertEquals(
      ActiveSourceScaffolder.renderReadRule(matchEntity(Visibility.Owner), noCustomRule),
      None
    )
  }

  test("renderReadRule spells owner visibility as sameUser over the owner field") {
    val owned = matchEntity(Visibility.Owner).copy(ownership = Some(Ownership("creatorId")))
    assertEquals(
      ActiveSourceScaffolder.renderReadRule(owned, noCustomRule),
      Some(
        "ReadRuleEntry.of[Schema, AuthContext, Match](ReadRule.sameUser[Schema, AuthContext, Match](_.creatorId))"
      )
    )
  }

  private val note = Entity(
    "note",
    "Note",
    "Note",
    "A private note.",
    List(
      Field("authorId", "Author", ValueShape.Reference(SystemEntity.User.id)),
      Field("body", "Body", ValueShape.Text(minLength = Some(1)))
    ),
    ownership = Some(Ownership("authorId")),
    visibility = Visibility.Owner
  )
  private val noteId = Field("noteId", "Note", ValueShape.Reference("note"))
  private val body = Field("body", "Body", ValueShape.Text(minLength = Some(1)))
  private val notePatch =
    PatchArgument("note", "Note", PatchOf("note", "NoteBody", NonEmptyList.one("body")))

  private def noteCommand(
      id: String,
      ref: String,
      args: List[Argument],
      effect: Effect
  ): UseCase.Command =
    UseCase.Command(id, ref, ref, args = args, effects = NonEmptyList.of(effect))

  private def scaffoldOwned(commands: List[UseCase]): WorkspaceLayout =
    scaffoldNotes(ContractModel(entities = List(note)), commands)

  test("an owned entity is scaffolded active with owner rules and authed CRUD") {
    val root = scaffoldOwned(
      List(
        noteCommand("create-note", "CreateNoteCommand", List(body), Effect.Create("note")),
        noteCommand("delete-note", "DeleteNoteCommand", List(noteId), Effect.Delete("note"))
      )
    )
    val entities = Files.readString(root.resolve("shared/Entities.scala"))
    assert(entities.contains("case class Schema(notes: Note)"), entities)
    assert(entities.contains("@ownedBy(\"authorId\")\ncase class Note("), entities)
    assert(entities.contains("case class NewNote(\n    body: NonEmptyString\n)"), entities)
    val access = Files.readString(root.resolve("shared/Access.scala"))
    assert(
      access.contains("ReadRule.sameUser[Schema, AuthContext, Note](_.authorId)"),
      access
    )
    assert(access.contains("WriteRule.ownedBy[Note]"), access)
    val commands = Files.readString(root.resolve("shared/Commands.scala"))
    List("CreateNoteCommand", "DeleteNoteCommand").foreach { ref =>
      assert(commands.contains(s"object $ref extends Authed[$ref]:"), commands)
    }
    assert(
      commands.contains("NewNote(\n            body = args.body\n          )"),
      commands
    )
    assert(!commands.contains("authorId"), commands)
    val handlers = Files.readString(root.resolve("jvm/Handlers.scala"))
    assert(handlers.contains("object CreateNoteHandler extends PureHandler(CreateNoteCommand)"))
    val pending = pendingRefs(root)
    assert(!pending("Note") && !pending("CreateNoteCommand"), pending)
  }

  private val memoStillOpen = Rule(
    "memo-still-open",
    "Open memos only",
    None,
    List("edit-memo"),
    RuleSeverity.Blocking,
    Enforcement.Validation("MEMO_CLOSED")
  )

  test("a delete hint reads the label the Schema gives the entity") {
    val source = SourceLocation("shared/Entities.scala", 5)
    val root = scaffoldNotes(
      ContractModel(entities = List(note)),
      List(noteCommand("delete-note", "DeleteNoteCommand", List(noteId), Effect.Delete("note"))),
      AppContractSnapshot(
        entities = List(ActualEntity("Note", Nil, source)),
        schemaLabels = List(ActualSchemaLabel("Note", "memos")),
        declarations = List(
          ActualDeclaration(
            "Note",
            "app.Note",
            DeclarationKind.CaseClass,
            source,
            isTopLevel = true
          )
        )
      )
    )
    val commands = Files.readString(root.resolve("shared/Commands.scala"))
    assert(commands.contains("db.memos.find(args.noteId).map(_.delete).toList"), commands)
  }

  private def notesContract(model: ContractModel, commands: List[UseCase]): Contract =
    val rules = commands.collect {
      case command: UseCase.Command if command.rules.nonEmpty => memoStillOpen
    }
    ContractFixtures.loadedContract(
      ContractFixtures.initializedDocument.copy(
        model = model,
        domains = List(Domain("main", None, None, commands, rules, Nil))
      )
    )

  private def scaffoldNotes(
      model: ContractModel,
      commands: List[UseCase],
      snapshot: AppContractSnapshot = AppContractSnapshot()
  ): WorkspaceLayout =
    val root = ContractFixtures.skeletonWorkspace("marcel-owned-scaffold-test")
    val outcome = SourceScaffolder.addMissing(root, notesContract(model, commands), snapshot)
    assert(outcome.changes.nonEmpty)
    assertEquals(outcome.issues, Nil)
    root

  private def pendingRefs(root: WorkspaceLayout): Set[String] =
    SourceScaffolder
      .pending(WorkspaceSourceSnapshot.read(root))
      .map(_.split("marcel-pending: ").last)
      .toSet

  private def scaffoldWithAppMain(appMain: String): (WorkspaceLayout, ScaffoldOutcome) =
    val root = ContractFixtures.skeletonWorkspace("marcel-owned-scaffold-test")
    Files.writeString(root.resolve("jvm/AppMain.scala"), appMain)
    val outcome = SourceScaffolder.addMissing(
      root,
      notesContract(
        ContractModel(entities = List(note)),
        List(noteCommand("create-note", "CreateNoteCommand", List(body), Effect.Create("note")))
      ),
      AppContractSnapshot()
    )
    (root, outcome)

  test("an AppMain whose handler tuple is an alias skips every active edit with a warning") {
    val skeletonEntities = Files.readString(Path.of("framework/.skeleton/shared/Entities.scala"))
    val (root, outcome) = scaffoldWithAppMain(
      "package app\n\nobject AppMain extends MarcelApp[Schema, AuthContext, CommandPorts, " +
        "Ports, AppHandlers]:\n  val handlers: AppHandlers = AppHandlers.all\n"
    )
    assertEquals(outcome.issues.map(_.code), List(DriftCode.ScaffoldEditUnsupported))
    val issue = outcome.issues.head
    assertEquals(issue.path, "jvm/AppMain.scala")
    assertEquals(issue.severity, Severity.Warning)
    assert(issue.message.contains("`AppHandlers`"), issue.message)
    assert(issue.message.contains("will not boot until those stubs are registered"), issue.message)
    assert(issue.hint.exists(_.contains("delete those marcel-pending stubs")), issue.hint)
    assertEquals(Files.readString(root.resolve("shared/Entities.scala")), skeletonEntities)
    val pending = pendingRefs(root)
    assert(pending("Note") && pending("CreateNoteCommand"), pending)
  }

  test("an AppMain that does not parse becomes a diagnostic, not a crash") {
    val (root, outcome) = scaffoldWithAppMain("package app\n\nobject AppMain extends (\n")
    assertEquals(outcome.issues.map(_.code), List(DriftCode.ScaffoldEditUnsupported))
    assert(outcome.issues.head.message.contains("does not parse at line"), outcome.issues.head)
    assert(pendingRefs(root)("Note"))
  }

  test("an AppMain without MarcelApp names the declaration it could not find") {
    val (_, outcome) = scaffoldWithAppMain("package app\n\nobject AppMain:\n  val x = 1\n")
    assert(outcome.issues.head.message.contains("no handler tuple type"), outcome.issues.head)
  }

  test("the warning names what it skipped, not every file it may touch") {
    val (_, outcome) = scaffoldWithAppMain("package app\n\nobject AppMain:\n  val x = 1\n")
    val message = outcome.issues.head.message
    assert(
      message.contains(
        "It skipped its edits to the Schema, the command specs, the handler objects, " +
          "the AppMain handler tuple, ReadRules/WriteRules, Invariants and"
      ),
      message
    )
    assert(!message.contains("Copy catalog"), message)
    val hint = outcome.issues.head.hint.getOrElse("")
    assert(hint.contains("by hand in Schema (shared/Entities.scala), AppMain"), hint)
    assert(hint.contains("Invariants (shared/Invariants.scala)"), hint)
  }

  test("a Copy catalog it cannot edit is named where the enum copy must be registered") {
    val root = ContractFixtures.skeletonWorkspace("marcel-owned-scaffold-test")
    Files.writeString(
      root.resolve("shared/Copy.scala"),
      "package app\n\nobject Copy:\n  val definitions = CopyCatalog.complete(a)\n" +
        "  val more = CopyCatalog.complete(b)\n"
    )
    val status = ContractEnum(
      "status",
      "Status",
      "Status",
      "A status.",
      NonEmptyList.of(EnumValue("open", "Open", "Open", "Open."))
    )
    val outcome = SourceScaffolder.addMissing(
      root,
      notesContract(ContractModel(entities = List(note), enums = List(status)), Nil),
      AppContractSnapshot()
    )
    assertEquals(outcome.issues.map(_.path), List("shared/Copy.scala"))
    val hint = outcome.issues.head.hint.getOrElse("")
    assert(hint.contains("the Copy catalog (shared/Copy.scala)"), hint)
    assert(hint.contains("marcel-pending declarations"), hint)
  }

  test("an Entities.scala that does not parse is reported at the line the user wrote") {
    val root = ContractFixtures.skeletonWorkspace("marcel-owned-scaffold-test")
    val entities = "package app\n\ncase class Schema()\n\nobject Broken:\n  val x = (\n"
    Files.writeString(root.resolve("shared/Entities.scala"), entities)
    val outcome = SourceScaffolder.addMissing(
      root,
      notesContract(ContractModel(entities = List(note)), Nil),
      AppContractSnapshot()
    )
    val expectedLine = SourceEdit.checkParses(entities) match
      case Left(ScaffoldEditFailure.Unparseable(line, _)) => line
      case other => fail(s"the fixture should not parse: $other")
    assertEquals(outcome.issues.map(_.path), List("shared/Entities.scala"))
    assert(
      outcome.issues.head.message.contains(s"does not parse at line $expectedLine:"),
      outcome.issues.head.message
    )
  }

  private val authorId = Field("authorId", "Author", ValueShape.Reference(SystemEntity.User.id))

  test("an owner-field update keeps its command pending while the owned entity stays active") {
    val root = scaffoldOwned(
      List(
        noteCommand(
          "reassign-note",
          "ReassignNoteCommand",
          List(noteId, authorId),
          Effect.Update("note")
        ),
        noteCommand(
          "rewrite-note",
          "RewriteNoteCommand",
          List(notePatch, authorId),
          Effect.Update("note", fields = List("authorId", "body"))
        )
      )
    )
    val entities = Files.readString(root.resolve("shared/Entities.scala"))
    assert(entities.contains("case class Schema(notes: Note)"), entities)
    val commands = Files.readString(root.resolve("shared/Commands.scala"))
    assert(!commands.contains("object ReassignNoteCommand"), commands)
    assert(!commands.contains("object RewriteNoteCommand"), commands)
    val pending = pendingRefs(root)
    assert(pending("ReassignNoteCommand") && pending("RewriteNoteCommand"), pending)
  }

  test("a public command writing an owned entity keeps the entity pending") {
    val root = scaffoldOwned(
      List(
        noteCommand("create-note", "CreateNoteCommand", List(body), Effect.Create("note"))
          .copy(access = Access.Public)
      )
    )
    val entities = Files.readString(root.resolve("shared/Entities.scala"))
    assert(!entities.contains("case class Note("), entities)
    val pending = pendingRefs(root)
    assert(pending("Note") && pending("CreateNoteCommand"), pending)
  }

  test("a scoped create keeps its command pending while the owned entity stays active") {
    val createNote =
      noteCommand("create-note", "CreateNoteCommand", List(body), Effect.Create("note"))
        .copy(access = Access.Scoped(NonEmptyList.of("moderator")))
    val root = scaffoldNotes(
      ContractModel(
        entities = List(note),
        roles = List(Role("moderator", "Moderator", "moderate", "Moderates notes."))
      ),
      List(createNote)
    )
    val entities = Files.readString(root.resolve("shared/Entities.scala"))
    assert(entities.contains("case class Schema(notes: Note)"), entities)
    val pending = pendingRefs(root)
    assert(!pending("Note") && pending("CreateNoteCommand"), pending)
  }

  private val noteStatus = ContractEnum(
    "note-status",
    "Note status",
    "NoteStatus",
    "Where a note is in its life.",
    NonEmptyList.of(
      EnumValue("active", "Active", "Active", "Being edited."),
      EnumValue("archived", "Archived", "Archived", "Put away.")
    )
  )

  private def noteWithArchive(access: Access): ContractModel =
    val archive =
      Transition("archive", NonEmptyList.of("active"), "archived", "NoteArchiveCommand", access)
    val authorId = Field(
      "authorId",
      "Author",
      ValueShape.Reference(SystemEntity.User.id),
      referenceSemantics = Some(ReferenceSemantics.Identity())
    )
    ContractModel(
      entities = List(
        note.copy(
          fields =
            List(authorId, body, Field("status", "Status", ValueShape.EnumRef("note-status"))),
          lifecycle = Some(Lifecycle("status", "note-status", "active", List(archive))),
          recordKind = RecordKind.LifecycleRecord
        )
      ),
      enums = List(noteStatus),
      roles = List(Role("moderator", "Moderator", "moderate", "Moderates notes."))
    )

  test("an owned entity with a scoped transition no command drives stays pending") {
    val root = scaffoldNotes(noteWithArchive(Access.Scoped(NonEmptyList.of("moderator"))), Nil)
    val entities = Files.readString(root.resolve("shared/Entities.scala"))
    assert(!entities.contains("case class Note("), entities)
    assert(pendingRefs(root)("Note"), pendingRefs(root))
  }

  test("an owned entity whose transitions are all authenticated is scaffolded active") {
    val root = scaffoldNotes(noteWithArchive(Access.Authenticated), Nil)
    val entities = Files.readString(root.resolve("shared/Entities.scala"))
    assert(entities.contains("case class Schema(notes: Note)"), entities)
    assert(entities.contains("val archive = transition[Note, NoteStatus]("), entities)
  }

  test("a scoped command driving a transition of an owned entity keeps the entity pending") {
    val archiveCommand =
      noteCommand(
        "archive-note",
        "ArchiveNoteCommand",
        List(noteId),
        Effect.Transition("note", "archive")
      )
        .copy(access = Access.Scoped(NonEmptyList.of("moderator")))
    val root = scaffoldNotes(noteWithArchive(Access.Authenticated), List(archiveCommand))
    assert(pendingRefs(root)("Note"), pendingRefs(root))
  }

  test("owner access admits an owned entity only when it names that same entity") {
    val notebookId = Field("notebookId", "Notebook", ValueShape.Reference("notebook"))
    def isNoteActive(ownerAccess: Access.Owner, args: List[Argument]): Boolean =
      val editCommand =
        noteCommand("edit-note", "EditNoteCommand", args, Effect.Update("note"))
          .copy(access = ownerAccess)
      val root = scaffoldNotes(ContractModel(entities = List(note, notebook)), List(editCommand))
      !pendingRefs(root)("Note")
    assert(isNoteActive(Access.Owner("note", "note"), List(notePatch)))
    assert(!isNoteActive(Access.Owner("notebookId", "notebook"), List(notePatch, notebookId)))
  }

  private val memo = Entity(
    "memo",
    "Memo",
    "Memo",
    "A shared memo.",
    List(
      Field("title", "Title", ValueShape.Text(minLength = Some(1))),
      Field("body", "Body", ValueShape.Text(minLength = Some(1)))
    ),
    visibility = Visibility.Authenticated
  )

  private val memoPatch =
    PatchArgument("memo", "Memo", PatchOf("memo", "MemoBody", NonEmptyList.one("body")))

  test("a patch edit stays pending, because only the coder can say what a conflict does") {
    val root = scaffoldNotes(
      ContractModel(entities = List(memo)),
      List(noteCommand("edit-memo", "EditMemoCommand", List(memoPatch), Effect.Update("memo")))
    )
    assertEquals(
      pendingRefs(root),
      Set("MemoBody", "EditMemoCommand", "EditMemoHandler", "test:edit-memo")
    )
    val pending = Files.readString(root.resolve("shared/MarcelContractPending.scala"))
    val decision = "  override def whenDataChangedSinceSeen(conflict: Conflict[EditMemoCommand])" +
      ": ConflictDecision = ???"
    assert(pending.contains(decision), pending)
  }

  test("a public edit opens the update verb of its entity's write rule, though it stays pending") {
    def accessWith(access: Access): String =
      val edit = noteCommand("edit-memo", "EditMemoCommand", List(memoPatch), Effect.Update("memo"))
      val root =
        scaffoldNotes(ContractModel(entities = List(memo)), List(edit.copy(access = access)))
      Files.readString(root.resolve("shared/Access.scala"))
    val publicEdit = accessWith(Access.Public)
    assert(publicEdit.contains("update = AccessRule.public"), publicEdit)
    assert(publicEdit.contains("create = AccessRule.authenticated"), publicEdit)
    assert(publicEdit.contains("delete = AccessRule.authenticated"), publicEdit)
    val signedInEdit = accessWith(Access.Authenticated)
    assert(signedInEdit.contains("WriteRule.authenticated[Memo]"), signedInEdit)
  }

  test("a public update that is no plain edit of one row leaves the write rule authenticated") {
    val memoId = Field("memoId", "Memo", ValueShape.Reference("memo"))
    val update = Effect.Update("memo")
    val edit = noteCommand("edit-memo", "EditMemoCommand", List(memoPatch), update)
      .copy(access = Access.Public)
    val updates = List(
      edit.copy(rules = List(memoStillOpen.id)),
      edit.copy(args = List(memoId)),
      edit.copy(
        args = List(memoId),
        effects = NonEmptyList.of(update.copy(cardinality = Cardinality(0, None)))
      ),
      edit.copy(effects = NonEmptyList.of(update, Effect.Create("memo")))
    )
    updates.foreach { command =>
      val root = scaffoldNotes(ContractModel(entities = List(memo)), List(command))
      val access = Files.readString(root.resolve("shared/Access.scala"))
      assert(access.contains("WriteRule.authenticated[Memo]"), access)
    }
  }

  test("a patch shape name another declaration holds scaffolds no shape and no command") {
    val memoEdit =
      noteCommand("edit-memo", "EditMemoCommand", List(memoPatch), Effect.Update("memo"))
    def declaration(patchShape: Option[ActualPatchShape]): ActualDeclaration =
      ActualDeclaration(
        "MemoBody",
        "app.MemoBody",
        if patchShape.isEmpty then DeclarationKind.Object else DeclarationKind.CaseClass,
        SourceLocation("shared/Helpers.scala", 1),
        isTopLevel = true,
        patchShape = patchShape
      )
    def scaffolded(holder: ActualDeclaration): (String, Set[String]) =
      val root = scaffoldNotes(
        ContractModel(entities = List(memo)),
        List(memoEdit),
        AppContractSnapshot(declarations = List(holder))
      )
      val declarations = List("shared/Commands.scala", "shared/MarcelContractPending.scala")
        .map(root.resolve)
        .filter(Files.isRegularFile(_))
        .map(Files.readString)
        .mkString("\n")
      (declarations, pendingRefs(root))
    val (helperSource, helperPending) = scaffolded(declaration(None))
    assert(!helperSource.contains("EditMemoCommand"), helperSource)
    assert(!helperSource.contains("case class MemoBody"), helperSource)
    assert(!helperPending("EditMemoCommand"), helperPending)
    val (shapeSource, shapePending) = scaffolded(
      declaration(Some(ActualPatchShape("MemoBody", Some("Memo"), List("body"))))
    )
    assert(shapeSource.contains("object EditMemoCommand extends Authed[EditMemoCommand]:"))
    assert(!shapeSource.contains("case class MemoBody"), shapeSource)
    assert(shapePending("EditMemoCommand"), shapePending)
    def collisions(holder: ActualDeclaration): List[(String, String)] =
      ContractDiff
        .compare(
          notesContract(ContractModel(entities = List(memo)), List(memoEdit)),
          AppContractSnapshot(declarations = List(holder))
        )
        .filter(_.code == ContractCode.PatchShapeNameCollision)
        .map(issue => issue.path -> issue.message)
    assertEquals(
      collisions(declaration(None)),
      List(
        "domains[0].cases[0].args[0].type.shape" ->
          ("patch shape 'MemoBody' is the app's object declaration, not a " +
            "PatchShape[Memo] of (body)")
      )
    )
    assertEquals(
      collisions(declaration(Some(ActualPatchShape("MemoBody", Some("Memo"), List("body"))))),
      Nil
    )
  }

  test("a patch shape repeats the compiled entity's field types") {
    val counter = Entity(
      "counter",
      "Counter",
      "Counter",
      "Counts.",
      List(
        Field("count", "Count", ValueShape.Integer()),
        Field("tint", "Tint", ValueShape.Text(format = TextFormatKind.HexColor), required = false),
        Field("label", "Label", ValueShape.Text())
      ),
      visibility = Visibility.Authenticated
    )
    val contract = notesContract(ContractModel(entities = List(counter)), Nil)
    val patch = PatchOf("counter", "CounterLook", NonEmptyList.of("count", "tint", "label"))
    def declared(snapshot: AppContractSnapshot): String =
      ScaffoldRendering.patchShapeDeclaration(patch, counter, ScaffoldContext(contract, snapshot))
    val compiled = ActualEntity(
      "Counter",
      List(
        ActualField("count", "Int", "Int"),
        ActualField("tint", "Option[marcel.HexColor]", "Option[marcel.values.HexColor]")
      ),
      SourceLocation("shared/Entities.scala", 1)
    )
    assertEquals(
      declared(AppContractSnapshot(entities = List(compiled))),
      """case class CounterLook(
    count: Int,
    tint: Option[marcel.values.HexColor],
    label: String
) extends PatchShape[Counter] derives PatchSchema"""
    )
    assertEquals(
      declared(AppContractSnapshot()),
      """case class CounterLook(
    count: Long,
    tint: Option[marcel.values.HexColor],
    label: String
) extends PatchShape[Counter] derives PatchSchema"""
    )
  }

  private val notebook = Entity(
    "notebook",
    "Notebook",
    "Notebook",
    "Groups notes.",
    List(Field("title", "Title", ValueShape.Text(minLength = Some(1)))),
    visibility = Visibility.Authenticated
  )

  private def noteInNotebook(onDelete: ContractOnDelete): Entity =
    val notebookId = Field(
      "notebookId",
      "Notebook",
      ValueShape.Reference("notebook"),
      referenceSemantics = Some(ReferenceSemantics.Identity(onDelete))
    )
    note.copy(fields = note.fields :+ notebookId)

  test("a notebook delete that cascades or nullifies into an owned note keeps the note pending") {
    val notebookId = Field("notebookId", "Notebook", ValueShape.Reference("notebook"))
    List(ContractOnDelete.Cascade, ContractOnDelete.Nullify).foreach { onDelete =>
      List(Access.Authenticated, Access.Scoped(NonEmptyList.of("moderator"))).foreach {
        deleteAccess =>
          val deleteNotebook =
            noteCommand(
              "delete-notebook",
              "DeleteNotebookCommand",
              List(notebookId),
              Effect.Delete("notebook")
            )
              .copy(access = deleteAccess)
          val root = scaffoldNotes(
            ContractModel(
              entities = List(notebook, noteInNotebook(onDelete)),
              roles = List(Role("moderator", "Moderator", "moderate", "Moderates notes."))
            ),
            List(deleteNotebook)
          )
          val pending = pendingRefs(root)
          assert(pending("Note") && !pending("Notebook"), s"$onDelete $deleteAccess: $pending")
      }
    }
    val restricted = scaffoldNotes(
      ContractModel(entities = List(notebook, noteInNotebook(ContractOnDelete.Restrict))),
      List(
        noteCommand(
          "delete-notebook",
          "DeleteNotebookCommand",
          List(notebookId),
          Effect.Delete("notebook")
        )
      )
    )
    assert(!pendingRefs(restricted)("Note"), pendingRefs(restricted))
  }

  test("a delete that cascades through a parent into an owned note keeps the note pending") {
    val shelf = notebook.copy(id = "shelf", title = "Shelf", ref = "Shelf")
    val shelfId = Field(
      "shelfId",
      "Shelf",
      ValueShape.Reference("shelf"),
      referenceSemantics = Some(ReferenceSemantics.Identity(ContractOnDelete.Cascade))
    )
    val root = scaffoldNotes(
      ContractModel(entities =
        List(
          shelf,
          notebook.copy(fields = notebook.fields :+ shelfId),
          noteInNotebook(ContractOnDelete.Cascade)
        )
      ),
      List(
        noteCommand(
          "delete-shelf",
          "DeleteShelfCommand",
          List(shelfId.copy(referenceSemantics = None)),
          Effect.Delete("shelf")
        )
      )
    )
    val pending = pendingRefs(root)
    assert(pending("Note") && !pending("Notebook"), pending)
  }

  test("renderReadRule scaffolds a custom visibility as a hidden placeholder under its intent") {
    val custom = matchEntity(Visibility.Custom("match-participants"))
    assertEquals(
      ActiveSourceScaffolder.renderReadRule(custom, _ => participantsRule),
      Some(
        "// TODO visibility rule match-participants: Only the two players of a match can read it; " +
          "nobody else sees the row.\n" +
          "ReadRuleEntry.of[Schema, AuthContext, Match](ReadRule.hidden)"
      )
    )
    assertEquals(
      ActiveSourceScaffolder
        .renderReadRule(custom, _ => participantsRule.copy(description = None)),
      Some(
        "// TODO visibility rule match-participants\n" +
          "ReadRuleEntry.of[Schema, AuthContext, Match](ReadRule.hidden)"
      )
    )
  }

  test("pendingEntities holds owned entities a non-owner writes and their referrers") {
    val service =
      Entity("service", "Service", "Service", "A service.", visibility = Visibility.Public)
    val booking = Entity(
      "booking",
      "Booking",
      "Booking",
      "A booking.",
      fields = List(
        Field("serviceId", "Service", ValueShape.Reference("service")),
        Field("customerId", "Customer", ValueShape.Reference("user"))
      ),
      ownership = Some(Ownership("customerId")),
      visibility = Visibility.Owner
    )
    val review = Entity(
      "review",
      "Review",
      "Review",
      "A review.",
      fields = List(Field("bookingId", "Booking", ValueShape.Reference("booking"))),
      visibility = Visibility.Authenticated
    )
    val model = ContractModel(entities = List(service, booking, review))
    val publicCreate = UseCase.Command(
      "create-booking",
      "Create a booking",
      "CreateBookingCommand",
      description = Some("Books a service."),
      effects = NonEmptyList.of(Effect.Create("booking")),
      access = Access.Public
    )
    val contract = ContractFixtures.initializedDocument.copy(
      model = model,
      domains = List(Domain("main", None, None, List(publicCreate), Nil, Nil))
    )
    assertEquals(
      ActiveSourceScaffolder.pendingEntities(ContractFixtures.loadedContract(contract)),
      List(booking, review)
    )
    assertEquals(
      ActiveSourceScaffolder.pendingEntities(
        ContractFixtures.loadedContract(ContractFixtures.initializedDocument.copy(model = model))
      ),
      Nil
    )
    assertEquals(ActiveSourceScaffolder.pendingEntities(ContractFixtures.emptyContract), Nil)
  }
