package marcel.test

import java.time.{Instant, LocalDate}

import io.circe.Json
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.i18n.{Locale, Messages, TestMessages}
import marcel.read.{SliceOne, TypedDb}
import marcel.schema.*
import marcel.testkit.{TestDb, row}
import marcel.values.{DateInterval, NonEmptyString}
import munit.FunSuite

class PatchFormHandleSpec extends FunSuite:
  import PatchFormHandleSpec.*

  private val start = FormPath.within[EditTaskCommand](_.task)(_.start)

  test("within names a shape field after its argument"):
    assertEquals(start, FormPath[EditTaskCommand, Option[LocalDate]]("task/start"))

  test("a Patch argument's fields join the form, a field named start as its own date field"):
    val form = FormSchema[EditTaskCommand]
    assertEquals(
      form.fields.map(_.name),
      List("task/description", "task/start", "task/stay", "task/title")
    )
    assertEquals(form.fieldsByName(start.name).inputKind, FormInputKind.Date)
    assertEquals(form.fieldsByName("task/stay").inputKind, FormInputKind.DateInterval)

  test("parse throws for a type with a Patch argument"):
    val schema = summon[FormSchema[EditTaskCommand]]
    val failure =
      intercept[IllegalStateException](schema.parse(Map("task/title" -> "T1"), Locale.En))
    assertEquals(failure.getMessage, "Give the Patch argument task a row with editing")

  private val schema = summon[FormSchema[EditTaskCommand]]
  private val patchArg = schema.patchArgs.head
  private val stay =
    DateInterval.Inclusive.of(LocalDate.of(2026, 6, 1), LocalDate.of(2026, 6, 3)).toOption

  private def dbWith(tasks: Task*): TypedDb[Any] = TestDb.of[(tasks: Task)](tasks.map(row(_))*)

  private def task(title: String): Task =
    Task(taskId, Instant.EPOCH, Instant.EPOCH, NonEmptyString.unsafe(title), None, stay, None)

  private def patchFields(args: EditTaskCommand): Option[Json] =
    args.asJson.hcursor.downField("task").downField("fields").focus

  test("binding shows the previewed row and keeps the confirmed row's values"):
    val stored = dbWith(task("A"))
    val previewed = stored.previewing(dbWith(task("B")).rawDb)
    val bound = patchArg.bind(previewed, taskId.toRef, Locale.En).toOption.get
    assertEquals(bound.drafts.get("task/title"), Some("B"))
    assertEquals(bound.drafts.get("task/stay.last"), Some("2026-06-03"))
    assertEquals(bound.confirmed.get("task/title"), Some("A".asJson))
    assertEquals(previewed.confirmed.rawDb, stored.rawDb)
    assertEquals(stored.confirmed, stored)

  test("a row only in a preview binds with no confirmed values; a missing row is Absent"):
    val previewed = dbWith().previewing(dbWith(task("B")).rawDb)
    val bound = patchArg.bind(previewed, taskId.toRef, Locale.En).toOption.get
    assertEquals(bound.confirmed, Map.empty[String, Json])
    assertEquals(patchArg.bind(dbWith(), taskId.toRef, Locale.En), SliceOne.Absent)

  test("a bound parse carries only the edited fields, an interval end with its other end"):
    val drafts = Map(
      "task/title" -> "T0",
      "task/description" -> "new",
      "task/stay.start" -> "2026-06-01",
      "task/stay.last" -> "2026-06-05"
    )
    val edited = Set("task/description", "task/stay.last")
    val parsed =
      schema.parseBound(drafts, edited, Map("task" -> EditedRow(taskId.toRef)), Locale.En)
    val expected = Json.obj(
      "description" -> "new".asJson,
      "stay" -> DateInterval.Inclusive
        .of(LocalDate.of(2026, 6, 1), LocalDate.of(2026, 6, 5))
        .toOption
        .asJson
    )
    assertEquals(parsed.map(patchFields), Right(Some(expected)))
    assertEquals(parsed.map(_.task.ref), Right(taskId))

  test("a bound parse reports an emptied required field at its form name"):
    val rows = Map("task" -> EditedRow(taskId.toRef))
    assertEquals(
      schema.parseBound(Map("task/title" -> ""), Set("task/title"), rows, Locale.En),
      Left(List(ValidationError.Field("task/title", ValidationCode.RequiredFieldMissing)))
    )

  private type Form = FormHandle[EditTaskCommand]

  private def shownOver(form: Form, title: String): Form =
    val bound = patchArg.bind(dbWith(task(title)), taskId.toRef, Locale.En).toOption.get
    form.withBoundRow("task", bound, Messages.source)

  private val opened: Form = shownOver(
    FormHandle[EditTaskCommand](Locale.En)
      .copy(editedRows = Map("task" -> EditedRow(taskId.toRef))),
    "A"
  )

  private def refusedOver(form: Form, title: String): Form =
    val conflict = ValidationError.Field(
      "task/title",
      ValidationCode.fromServer(FrameworkErrors.EditConflict),
      TestMessages.text("Someone else changed this task.")
    )
    form.copy(editConflicts = Map("task/title" -> OpenConflict(Some(title.asJson), conflict)))

  private def seenTitle(form: Form): Option[Json] =
    schema
      .parseBound(form.drafts, form.edits.keySet, form.editedRows, Locale.En)
      .toOption
      .flatMap(_.asJson.hcursor.downField("task").downField("seen").downField("title").focus)

  private def titleMessages(form: Form): List[String] =
    form.errorsOf("task/title").map(error => Messages.source(error.message))

  test("an edited field keeps the value it was edited from while its row changes"):
    val typed = shownOver(opened.setDraft("task/title", "mine"), "B")
    assertEquals(typed.valueOf("task/title"), "mine")
    assertEquals(seenTitle(typed), Some("A".asJson))
    assertEquals(shownOver(opened, "B").valueOf("task/title"), "B")

  test("an edit made before its row first arrived rests on what the row showed then"):
    val early: Form = FormHandle[EditTaskCommand](Locale.En)
      .copy(editedRows = Map("task" -> EditedRow(taskId.toRef)))
      .setDraft("task/title", "mine")
    assertEquals(seenTitle(shownOver(shownOver(early, "A"), "B")), Some("A".asJson))

  test("a provisional ref the person saw gives way to the confirmed one"):
    val provisional = "local:00000000-0000-0000-0000-00000000000a:0"
    val edited = shownOver(opened, provisional).setDraft("task/title", "mine")
    assertEquals(seenTitle(shownOver(edited, provisional)), Some(provisional.asJson))
    assertEquals(seenTitle(shownOver(edited, "t-9")), Some("t-9".asJson))

  test("new or cleared errors leave an open conflict, an edit or a reset closes it"):
    val conflicted = shownOver(refusedOver(opened.setDraft("task/title", "mine"), "A"), "B")
    val invalid = conflicted.withErrors(
      List(ValidationError.Field("task/title", ValidationCode.fromServer("TOO_LONG")))
    )
    assertEquals(
      invalid.errorsOf("task/title").map(_.code.value),
      List("EDIT_CONFLICT", "TOO_LONG")
    )
    assertEquals(titleMessages(invalid.clearErrors), List("Current value: B"))
    assertEquals(conflicted.setDraft("task/title", "ours").hasEditConflict, false)
    assertEquals(conflicted.reset.hasEditConflict, false)

  test("a field in conflict rests on the newer value once it arrives, and says it"):
    val refused = refusedOver(opened.setDraft("task/title", "mine"), "A")
    assert(refused.hasEditConflict)
    val waiting = shownOver(refused, "A")
    assertEquals(titleMessages(waiting), List("This value changed while you were editing."))
    val arrived = shownOver(refused, "B")
    assertEquals(titleMessages(arrived), List("Current value: B"))
    assertEquals(seenTitle(arrived), Some("B".asJson))

  test("typing back what was seen drops the edit, and accepting the newer value its conflict"):
    val restored = shownOver(opened.setDraft("task/title", "mine"), "B").setDraft("task/title", "A")
    assertEquals(restored.settled("task/title").edits, Map.empty[String, String])
    val saving: Form = restored.copy(submitting = true)
    assertEquals(saving.settled("task/title").edits, Map("task/title" -> "A"))
    val arrived = shownOver(refusedOver(opened.setDraft("task/title", "mine"), "A"), "B")
    val retyped: Form = arrived.copy(edits = Map("task/title" -> "B"))
    val accepted = retyped.settledAll
    assertEquals(accepted.edits, Map.empty[String, String])
    assert(!accepted.hasEditConflict)

object PatchFormHandleSpec:
  val taskId: RefTo[Task] = RefTo[Task]("t-1")

  final case class Task(
      id: RefTo[Task],
      createdAt: Instant,
      updatedAt: Instant,
      title: NonEmptyString,
      description: Option[String],
      stay: Option[DateInterval.Inclusive],
      start: Option[LocalDate]
  ) extends Entity[Task] derives MarcelCodec, MarcelEntity

  final case class TaskDetails(
      title: NonEmptyString,
      description: Option[String],
      stay: Option[DateInterval.Inclusive],
      start: Option[LocalDate]
  ) extends PatchShape[Task] derives PatchSchema

  final case class EditTaskCommand(task: Patch[TaskDetails]) derives MarcelCodec
