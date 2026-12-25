package marcel.cli.scaffold

import cats.data.NonEmptyList
import marcel.forms.IntervalEndpoint
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.workspace.*
import munit.FunSuite

import java.nio.file.{Files, Path}

/** Scaffold files need one platform directive and only used imports. */
final class ScaffoldedFileHeaderSpec extends FunSuite:

  private def field(name: String, shape: ValueShape): Field =
    Field(name, name.capitalize, shape)

  private val note = Entity(
    "note",
    "Note",
    "Note",
    "A note somebody wrote.",
    List(field("body", ValueShape.Text()), field("writtenAt", ValueShape.DateTime)),
    visibility = Visibility.Public
  )

  private val writeNote = UseCase.Command(
    "write-note",
    "Write a note",
    "WriteNoteCommand",
    args = List(field("body", ValueShape.Text())),
    access = Access.Authenticated,
    effects = NonEmptyList.one(Effect.EmitEvent("Happened"))
  )

  private val readNotes = UseCase.ExternalQuery(
    "read-notes",
    "Read every note",
    "ReadNotesQuery",
    access = Access.Public,
    result = ValueShape.ListOf(ValueShape.Reference("note"))
  )

  private val notesPage = UseCase.Navigation(
    "notes-page",
    "The notes page",
    "NotesPage",
    access = Access.Public,
    route = "/notes"
  )

  private val reviewState = ContractEnum(
    "review-state",
    "Review state",
    "ReviewState",
    "Where a note stands in review.",
    NonEmptyList.of(
      EnumValue("draft", "Draft", "Draft", "Not submitted yet."),
      EnumValue("archived", "Archived", "Archived", "Put away.")
    )
  )

  private val reviewedNote = Entity(
    "reviewed-note",
    "Reviewed note",
    "ReviewedNote",
    "A note that goes through review.",
    List(
      field("state", ValueShape.EnumRef("review-state")),
      field("writtenAt", ValueShape.DateTime)
    ),
    visibility = Visibility.Authenticated,
    lifecycle = Some(
      Lifecycle(
        "state",
        "review-state",
        "draft",
        List(
          Transition(
            "archive",
            NonEmptyList.of("draft"),
            "archived",
            "ReviewedNoteArchiveCommand",
            Access.Custom("can-archive-note")
          )
        )
      )
    ),
    recordKind = RecordKind.LifecycleRecord
  )

  private val archiveReminder = ContractTemporalRule(
    "archive-reminder",
    "Remind before archiving",
    "A day before a draft is archived, its author hears about it.",
    NonEmptyList.of("remind-archive"),
    "reviewed-note",
    "archive-reminder",
    TemporalAnchor("writtenAt"),
    AlreadyPast.Skip,
    action = TemporalAction.Emit(NonEmptyList.of(TemporalEmission("ArchiveReminderRequested")))
  )

  private val archiveNote = UseCase.Command(
    "archive-note",
    "Archive a note",
    "ArchiveNoteCommand",
    args = List(field("noteId", ValueShape.Reference("reviewed-note"))),
    access = Access.Authenticated,
    effects = NonEmptyList.one(Effect.Transition("reviewed-note", "archive"))
  )

  private val remindArchive = UseCase.Command(
    "remind-archive",
    "Remind before archiving",
    "RemindArchiveCommand",
    access = Access.Authenticated,
    effects = NonEmptyList.one(Effect.EmitEvent("ArchiveReminderRequested")),
    schedule = Some(ScheduleMechanism.TemporalRule)
  )

  private def documentWith(owningCommands: List[UseCase]): ContractDocument =
    ContractFixtures.initializedDocument.copy(
      model = ContractModel(List(note, reviewedNote), List(reviewState)),
      domains = List(
        Domain(
          "notes",
          None,
          None,
          List(writeNote, readNotes, notesPage, remindArchive) ++ owningCommands,
          List(
            Rule(
              "can-archive-note",
              "Only reviewers archive",
              None,
              List("notes-page"),
              RuleSeverity.Warning,
              Enforcement.Advisory
            )
          ),
          Nil
        )
      ),
      temporalRules = List(archiveReminder)
    )

  private lazy val ownedArchiveContract: Contract =
    ContractFixtures.loadedContract(documentWith(List(archiveNote)))

  // TRANSITION_WITHOUT_OWNER rejects it; nothing loaded reaches this.
  private lazy val unownedArchiveContract: Contract =
    ContractFixtures.resolvedOnlyContract(documentWith(Nil))

  private def scaffolded(scaffoldedContract: Contract = ownedArchiveContract): Map[String, String] =
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-scaffold-header"))
    val changes = ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(root, scaffoldedContract, AppContractSnapshot())
    )
    changes.map(change => change.path -> Files.readString(root.resolve(change.path))).toMap

  private def sourceOf(files: Map[String, String], path: String): String =
    files.getOrElse(path, fail(s"$path was not scaffolded; got ${files.keys.toList.sorted}"))

  private def importsOf(source: String): List[String] =
    source.linesIterator.filter(_.startsWith("import ")).toList

  test("a scaffolded file carries the platform directive its skeleton directory uses") {
    val files = scaffolded()
    assert(
      sourceOf(files, "js/pages/MarcelContractPendingPages.scala")
        .startsWith("//> using target.platform scala-js\n\npackage app\n"),
      files("js/pages/MarcelContractPendingPages.scala")
    )
    assert(
      sourceOf(files, "jvm/MarcelContractPendingHandlers.scala")
        .startsWith("//> using target.platform jvm\n\npackage app\n"),
      files("jvm/MarcelContractPendingHandlers.scala")
    )
    assert(
      sourceOf(files, "test/MarcelContractPendingSpec.scala")
        .startsWith("//> using target.platform jvm\n\npackage app\n"),
      files("test/MarcelContractPendingSpec.scala")
    )
  }

  test("a cross-compiled scaffolded file names no platform") {
    val shared = sourceOf(scaffolded(), "shared/MarcelContractPending.scala")
    assert(shared.startsWith("package app\n"), shared)
    assert(!shared.contains("//> using target.platform"), shared)
  }

  test("a new pending file has only imports between its package clause and its first block") {
    val files = scaffolded() ++ scaffolded(unownedArchiveContract)
    val pending = files.filter((path, _) => path.contains("MarcelContractPending"))
    assertEquals(
      pending.keySet,
      Set(
        "shared/MarcelContractPending.scala",
        "jvm/MarcelContractPendingHandlers.scala",
        "js/pages/MarcelContractPendingPages.scala",
        "shared/MarcelContractPendingLifecycle.scala",
        "test/MarcelContractPendingSpec.scala",
        "shared/MarcelContractPendingTemporalRules.scala"
      )
    )
    pending.foreach { (path, source) =>
      val afterPackage = source.linesIterator.dropWhile(_ != "package app").drop(1).toList
      val (_, blocks) = afterPackage.span(line => line.isEmpty || line.startsWith("import "))
      val firstMarker = blocks.headOption.flatMap(ObligationMarker.parse)
      assertEquals(
        firstMarker.map(_.kind),
        Some(ObligationMarker.Kind.Pending),
        clues(path, source)
      )
      assertEquals(importsOf(blocks.mkString("\n")), Nil, clues(path, source))
    }
  }

  test("re-syncing an existing scaffolded file leaves its header alone") {
    val root = WorkspaceLayout(Files.createTempDirectory("marcel-scaffold-header-resync"))
    ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(root, ownedArchiveContract, AppContractSnapshot())
    ): Unit
    val pages: Path = root.resolve("js/pages/MarcelContractPendingPages.scala")
    val before = Files.readString(pages)
    ScaffoldFixtures.cleanScaffold(
      SourceScaffolder.addMissing(root, ownedArchiveContract, AppContractSnapshot())
    ): Unit
    assertEquals(Files.readString(pages), before)
  }

  test("a temporal rule anchored on an interval counts from the endpoint it names") {
    val windowed = reviewedNote.copy(fields =
      reviewedNote.fields ++ List(
        field("reviewWindow", ValueShape.DateTimeInterval),
        field("extension", ValueShape.DateTimeInterval).copy(required = false)
      )
    )
    val document = documentWith(List(archiveNote))
    val anchoredRules = List(
      archiveReminder.copy(
        id = "window-opens",
        key = "window-opens",
        anchor = TemporalAnchor("reviewWindow", Some(IntervalEndpoint.Start))
      ),
      archiveReminder.copy(
        id = "extension-ends",
        key = "extension-ends",
        anchor = TemporalAnchor("extension", Some(IntervalEndpoint.End))
      )
    )
    val contract = ContractFixtures.loadedContract(
      document.copy(
        model = document.model.copy(entities = List(note, windowed)),
        temporalRules = anchoredRules
      )
    )
    val temporal = sourceOf(scaffolded(contract), "shared/MarcelContractPendingTemporalRules.scala")
    assertEquals(
      temporal.linesIterator.map(_.trim).filter(_.startsWith(".at[")).toList,
      List(
        """.at[ReviewedNote](_.reviewWindow.start, key = "window-opens")""",
        """.at[ReviewedNote](_.extension.map(_.end), key = "extension-ends")"""
      )
    )
  }
