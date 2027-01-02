package marcel.test

import cats.data.NonEmptyList
import java.time.{Instant, LocalDate, LocalTime}

import io.circe.Json
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.Clock
import marcel.entity.*
import marcel.forms.*
import marcel.i18n.{I18n, Locale, Messages}
import marcel.page.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.FormHandle
import marcel.testkit.{TestDb, row}
import marcel.ui.{
  DateInput,
  FormUi,
  Input,
  NumberInput,
  Select,
  SelectError,
  SelectOption,
  SliderRangeEvaluator,
  SliderRules,
  TimeInput
}
import marcel.values.{DateInterval, NonEmptyString}
import munit.FunSuite
import scala.scalajs.js
import snabbdom.VNode
import tyrian.{Event as HtmlEvent, *}
import tyrian.Html.onBlur
import tyrian.runtime.Rendering

class PatchFormSpec extends FunSuite:
  import PatchFormSpec.*

  override def beforeEach(context: BeforeEach): Unit = I18n.install(Messages.source)

  private type Form = CommandFormHandle[Any, Unit, EditTaskCommand]

  private val title = FormPath.within[EditTaskCommand](_.task)(_.title)
  private val description = FormPath.within[EditTaskCommand](_.task)(_.description)
  private val estimate = FormPath.within[EditTaskCommand](_.task)(_.estimate)
  private val due = FormPath.within[EditTaskCommand](_.task)(_.due)
  private val starts = FormPath.within[EditTaskCommand](_.task)(_.starts)
  private val rating = FormPath.within[EditTaskCommand](_.task)(_.rating)

  private val form: Form =
    CommandFormHandle.from[Any, Unit, EditTaskCommand, Unit](EditTask).editing(_.task, taskId)

  private def dbWith(tasks: Task*): TypedDb[Any] =
    TestDb.of[(tasks: Task, comments: Comment)](tasks.map(row(_))*)

  private def open(form: Form, db: TypedDb[Any]): Form =
    form.bind(db) match
      case SliceOne.Found(bound) => bound
      case other => fail(s"Expected an open form, got $other")

  private def typed(form: Form, field: String, raw: String): Form =
    form.setInput(field, Input.Observation(raw))

  private def handlerOf[M](html: Html[M], eventName: String): Option[M] =
    def find(element: Elem[M]): Option[M] = element match
      case tag: Tag[M] =>
        tag.attributes
          .collectFirst {
            case event: HtmlEvent[Tyrian.Event, M] @unchecked if event.name == eventName =>
              event.msg(js.Dynamic.literal().asInstanceOf[Tyrian.Event])
          }
          .orElse(tag.children.iterator.flatMap(find).nextOption())
      case _ => None
    find(html)

  private def blurred(form: Form, field: FormPath[EditTaskCommand, NonEmptyString]): Form =
    val observation = handlerOf(FormUi.inputPath(form, field, onInput = identity), "focusout")
    form.setInput(field.name, observation.getOrElse(fail("Expected a focusout handler")))

  private def confirmed(form: Form): (Form, EditTaskCommand) =
    form.submit match
      case (sent, PageEffect.Command(_, args: EditTaskCommand, Some(reqId))) =>
        (sent.confirm(reqId), args)
      case (rejected, other) => fail(s"Expected a command, got $other with ${rejected.errors}")

  private def unchecked(form: Form): Form = form.setValue(_.notifyAssignee, false)

  private def submitted(form: Form): EditTaskCommand =
    commandOf(form.submit)

  private def commandOf(result: (Form, PageEffect[Nothing, Any, Unit])): EditTaskCommand =
    result match
      case (_, PageEffect.Command(_, args: EditTaskCommand, _)) => args
      case (rejected, other) => fail(s"Expected a command, got $other with ${rejected.errors}")

  private def patchFields(args: EditTaskCommand): Option[Json] =
    args.asJson.hcursor.downField("task").downField("fields").focus

  private def rendered[M](html: Html[M]): VNode =
    Rendering.toVNode(html.map(_ => ()), (_: Unit) => (), _ => ())

  private def elements(node: VNode, sel: String): List[VNode.Element] = node match
    case element: VNode.Element =>
      val own = if element.sel == sel then List(element) else Nil
      own ++ element.children.toList.flatMap(elements(_, sel))
    case _ => Nil

  private def titleInput(form: Form): VNode.Element =
    elements(rendered(FormUi.inputPath(form, title, onInput = identity)), "input").headOption
      .getOrElse(fail("Expected the native input"))

  private def number(form: Form, raw: String): Form =
    form.setNumberInput(estimate, NumberInput.Event.Edited(NumberDraft.Raw(raw)))

  private def numberBlurred(form: Form, raw: String): Form =
    form.setNumberInput(estimate, NumberInput.Event.Validated(NumberDraft.Raw(raw)))

  private def date(form: Form, day: LocalDate): Form =
    form.setDateInput(due, DateInput.Event.Edited(DateDraft.fromValue(Some(day))))

  private def dateBlurred(form: Form, day: LocalDate): Form =
    form.setDateInput(due, DateInput.Event.Validated(DateDraft.fromValue(Some(day))))

  private def timeBlurred(form: Form, raw: String): Form =
    val revision = form.handle.inputRevisions.current(starts.name)
    val observation =
      TimeInput.Observation(raw, false, TimeControlKind.Native, TimeRules(), revision)
    form.setTimeInput(starts, TimeInput.Event.Validated(observation))

  private val choices = NonEmptyList.one(otherTitle)

  test("a Patch argument appears as one form field per shape field"):
    assertEquals(title, FormPath[EditTaskCommand, NonEmptyString]("task/title"))
    assertEquals(
      FormSchema[EditTaskCommand].fields.map(_.name),
      List(
        "notifyAssignee",
        "task/description",
        "task/due",
        "task/estimate",
        "task/rating",
        "task/starts",
        "task/stay",
        "task/title"
      )
    )

  test("editing and within accept only the declared Patch field"):
    assert(compileErrors("form.editing(_.alias, taskId)").nonEmpty)
    assert(compileErrors("FormPath.within[EditTaskCommand](_.alias)(_.title)").nonEmpty)

  test("a form with a Patch argument and no row from editing throws at bind and submit"):
    val unbound = CommandFormHandle.from[Any, Unit, EditTaskCommand, Unit](EditTask)
    val bindFailure = intercept[IllegalStateException](unbound.bind(dbWith(task("T0"))))
    val submitFailure = intercept[IllegalStateException](typed(unbound, title.name, "T1").submit)
    assertEquals(submitFailure.getMessage, bindFailure.getMessage)

  test("an untouched field follows its row; an edited field keeps the person's text"):
    val edited = typed(open(form, dbWith(task("T0"))), description.name, "written offline")
    val rebased = open(edited, dbWith(task("T1")))
    assertEquals(rebased.valueOf(title.name), "T1")
    assertEquals(rebased.valueOf(description.name), "written offline")
    assertEquals(titleInput(rebased).data.props.get("value"), Some[Any]("T1"))

  test("the first edit of an untouched field keeps the input's key"):
    val bound = open(form, dbWith(task("T0")))
    assertEquals(titleInput(typed(bound, title.name, "T0x")).data.key, titleInput(bound).data.key)

  test("an edited input keeps its key when its row changes elsewhere"):
    val edited = typed(open(form, dbWith(task("T0"))), title.name, "mine")
    val rebased = titleInput(open(edited, dbWith(task("T1"))))
    assertEquals(rebased.data.key, titleInput(edited).data.key)
    assertEquals(rebased.data.props.get("value"), Some[Any]("mine"))

  test("submit sends only the edited field of the row"):
    val edited = typed(open(form, dbWith(task("T0"))), description.name, "written offline")
    val args = submitted(unchecked(open(edited, dbWith(task("T1")))))
    assertEquals(args.task.ref, taskId)
    assertEquals(args.task.get(_.title), None)
    assertEquals(args.task.get(_.description), Some(Some("written offline")))
    assertEquals(patchFields(args), Some(Json.obj("description" -> "written offline".asJson)))
    assertEquals(args.notifyAssignee, false)

  test("typing a field back to its row value drops the edit on blur and at submit"):
    val bound = open(form, dbWith(task("T0")))
    val retyped = typed(typed(bound, title.name, "T9"), title.name, " T0 ")
    assertEquals(retyped.edits, Map(title.name -> " T0 "))
    assertEquals(blurred(retyped, title).edits, Map.empty[String, String])
    assertEquals(open(blurred(retyped, title), dbWith(task("T1"))).valueOf(title.name), "T1")
    assertEquals(retyped.submit._2, PageEffect.None)

  test("an app's own onBlur leaves the settling listener in place"):
    val retyped = typed(open(form, dbWith(task("T0"))), title.name, " T0 ")
    val appBlur = Input.Observation("app")
    val html = FormUi.inputPath(retyped, title, onInput = identity, attrs = List(onBlur(appBlur)))
    assertEquals(handlerOf(html, "blur"), Some(appBlur))
    val settling = handlerOf(html, "focusout").getOrElse(fail("Expected a focusout handler"))
    assertEquals(retyped.setInput(title.name, settling).edits, Map.empty[String, String])

  test("a draft equal to a pending preview stays an edit until the row is confirmed"):
    val stored = dbWith(task("A"))
    val typedOverStored = typed(open(unchecked(form), stored), title.name, "B")
    val previewed = open(typedOverStored, stored.previewing(dbWith(task("B")).rawDb))
    val drafted = blurred(previewed, title)
    assertEquals(drafted.edits, Map("notifyAssignee" -> "false", title.name -> "B"))
    val previewRejected = open(drafted, stored)
    assertEquals(previewRejected.valueOf(title.name), "B")
    assertEquals(patchFields(submitted(previewRejected)), Some(Json.obj("title" -> "B".asJson)))

  test("typing keeps the person's text even where it reads as the row value"):
    val bound = open(form, dbWith(task("abc", estimate = Some(10))))
    val typing = typed(typed(bound, title.name, "abc "), estimate.name, "10.")
    assertEquals(typing.edits, Map(title.name -> "abc ", estimate.name -> "10."))
    assertEquals(titleInput(typing).data.props.get("value"), Some[Any]("abc "))
    assertEquals(typing.valueOf(estimate.name), "10.")

  test("emptying an optional field clears it"):
    val bound = open(form, dbWith(task("T0", Some("old"))))
    val args = submitted(unchecked(typed(bound, description.name, "")))
    assertEquals(args.task.get(_.description), Some(None))
    assertEquals(patchFields(args), Some(Json.obj("description" -> Json.Null)))

  test("an emptied field whose row holds only whitespace stays a clear"):
    val cleared = typed(open(unchecked(form), dbWith(task("T0", Some("  ")))), description.name, "")
    assertEquals(cleared.hasEdits, true)
    assertEquals(patchFields(submitted(cleared)), Some(Json.obj("description" -> Json.Null)))

  test("an unbound field never reads as its row, so emptying it stays a clear"):
    val cleared = typed(unchecked(form), description.name, "")
    assertEquals(cleared.hasEdits, true)
    assertEquals(patchFields(submitted(cleared)), Some(Json.obj("description" -> Json.Null)))

  test("emptying a required field is an error and emits no command"):
    val bound = open(form, dbWith(task("T0")))
    val (rejected, effect) = typed(bound, title.name, "").submit
    assertEquals(effect, PageEffect.None)
    assertEquals(rejected.errorsOf(title).map(_.code), List(ValidationCode.RequiredFieldMissing))

  test("an edit form with no edit emits no command and reports no edits"):
    val bound = open(form, dbWith(task("T0")))
    val retyped = typed(bound, title.name, " T0 ")
    assertEquals(retyped.hasEdits, false)
    assertEquals(typed(bound, title.name, "T1").hasEdits, true)
    val (unchanged, effect) = retyped.submit
    assertEquals(effect, PageEffect.None)
    assertEquals(unchanged.edits, Map.empty[String, String])
    assertEquals(unchanged.errors, Map.empty[String, List[ValidationError]])
    assertEquals(unchanged.submitting, false)

  test("a confirmed save drops every edit it sent, so its fields follow the row again"):
    val (saved, args) = confirmed(typed(open(unchecked(form), dbWith(task("T0"))), title.name, "B"))
    assertEquals(args.task.get(_.title), Some(NonEmptyString.unsafe("B")))
    assertEquals(args.notifyAssignee, false)
    assertEquals(saved.edits, Map.empty[String, String])
    assertEquals(saved.hasEdits, false)
    assertEquals(saved.confirmed, true)
    assertEquals(open(saved, dbWith(task("C"))).valueOf(title.name), "C")

  test("two submits with a change saved elsewhere between send only the second edit"):
    val (saved, _) = confirmed(typed(open(unchecked(form), dbWith(task("T0"))), title.name, "B"))
    val second = unchecked(typed(open(saved, dbWith(task("C"))), description.name, "d"))
    assertEquals(patchFields(submitted(second)), Some(Json.obj("description" -> "d".asJson)))

  test("an edit made while the save is in flight survives its confirm"):
    val (inFlight, reqId) =
      typed(open(unchecked(form), dbWith(task("T0"))), title.name, "B").submit match
        case (sent, PageEffect.Command(_, _, Some(reqId))) => (sent, reqId)
        case (_, other) => fail(s"Expected a command, got $other")
    val changed = typed(inFlight, title.name, "B2").setValue(_.notifyAssignee, true)
    assertEquals(changed.confirm(reqId).edits, Map("notifyAssignee" -> "true", title.name -> "B2"))

  test("editing another row resets the form; naming the same row keeps its edits"):
    val edited = typed(open(form, dbWith(task("T0"))), title.name, "mine")
    assertEquals(edited.editing(_.task, taskId).edits, Map(title.name -> "mine"))
    val other = edited.editing(_.task, RefTo[Task]("t-2"))
    assertEquals(other.edits, Map.empty[String, String])
    assertEquals(other.bind(dbWith(task("T0"))), SliceOne.Absent)
    val both = dbWith(task("T0"), task("Other").copy(id = RefTo[Task]("t-2")))
    val args = submitted(unchecked(typed(open(other, both), title.name, "X")))
    assertEquals(args.task.ref, RefTo[Task]("t-2"))

  test("a number edited back to its row value settles when it loses focus"):
    val bound = open(form, dbWith(task("T0", estimate = Some(10))))
    val reverted = numberBlurred(number(number(bound, "20"), "10"), "10")
    assertEquals(reverted.edits, Map.empty[String, String])
    val later = typed(open(reverted, dbWith(task("T0", estimate = Some(30)))), title.name, "T1")
    assertEquals(patchFields(submitted(unchecked(later))), Some(Json.obj("title" -> "T1".asJson)))

  test("a date edited back to its row value settles when it loses focus"):
    val first = LocalDate.of(2026, 6, 1)
    val bound = open(form, dbWith(task("T0", due = Some(first))))
    val moved = date(bound, LocalDate.of(2026, 6, 2))
    assertEquals(moved.edits, Map(due.name -> "2026-06-02"))
    assertEquals(dateBlurred(date(moved, first), first).edits, Map.empty[String, String])

  test("blurring an untouched time control after its row changed records no edit"):
    val focused = open(unchecked(form), dbWith(task("T0", starts = Some(LocalTime.of(9, 0)))))
    val changed = open(focused, dbWith(task("T0", starts = Some(LocalTime.of(10, 0)))))
    val left = timeBlurred(changed, "09:00")
    assertEquals(left.edits, Map("notifyAssignee" -> "false"))
    assertEquals(left.valueOf(starts.name), "10:00")
    val args = submitted(typed(left, description.name, "d"))
    assertEquals(patchFields(args), Some(Json.obj("description" -> "d".asJson)))

  test("a date bound before an untouched field's row value blocks only an edit of that field"):
    val bound = open(unchecked(form), dbWith(task("T0", due = Some(LocalDate.of(2026, 5, 1)))))
      .withDateBounds(due, DateBounds(min = Some(LocalDate.of(2026, 6, 1))))
    val args = submitted(typed(bound, description.name, "d"))
    assertEquals(patchFields(args), Some(Json.obj("description" -> "d".asJson)))
    val (moved, effect) = date(bound, LocalDate.of(2026, 5, 2)).submit
    assertEquals(effect, PageEffect.None)
    assertEquals(moved.errorsOf(due).map(_.code), List(ValidationCode.DateBeforeMinimum))

  test("a slider's rules block only an edit of the slider field"):
    val bound = open(unchecked(form), dbWith(task("T0", rating = 9)))
      .registerSlider(rating, SliderRules(1, 5, 1), exactRange)
    val args = submitted(typed(bound, description.name, "d"))
    assertEquals(patchFields(args), Some(Json.obj("description" -> "d".asJson)))
    val (moved, effect) = bound.setDraft(rating.name, "7").submit
    assertEquals(effect, PageEffect.None)
    assertEquals(moved.errorsOf(rating).nonEmpty, true)

  test("a plain form keeps an edit that reads as its default and has no blur listener"):
    val plain = CommandFormHandle(
      Rate,
      FormHandle[RateCommand](locale = Locale.En, defaultDrafts = rateDefaults)
    )
    val rated = plain.setInput("rating", Input.Observation("2.50"))
    val rating = FormPath[RateCommand, Double]("rating")
    assertEquals(handlerOf(FormUi.inputPath(rated, rating, onInput = identity), "focusout"), None)
    rated.submit match
      case (sent, PageEffect.Command(_, rate: RateCommand, _)) =>
        assertEquals(rate, RateCommand(2.5))
        assertEquals(sent.edits, Map("rating" -> "2.50"))
      case (rejected, other) => fail(s"Expected a command, got $other with ${rejected.errors}")

  test("an untouched select value outside its choices shows as the current value"):
    val bound = unchecked(typed(open(form, dbWith(task("T0"))), description.name, "d"))
    val select = rendered(FormUi.selectPath(bound, title, choices, onInput = _ => ()))
    val values = elements(select, "option").flatMap(_.data.props.get("value"))
    assertEquals(values.contains("T0"), true)
    val args = commandOf(bound.submit(NonEmptyList.one(bound.choicesFor(title, choices))))
    assertEquals(patchFields(args), Some(Json.obj("description" -> "d".asJson)))

  test("a choice saved elsewhere and then withdrawn does not block another edit"):
    val chosen =
      open(unchecked(form), dbWith(task("T0")))
        .setSelectInput(title, Select.Observation(Right(Some("Bob"))))
    val savedElsewhere = typed(open(chosen, dbWith(task("Bob"))), description.name, "d")
    val offered = NonEmptyList.one(savedElsewhere.choicesFor(title, choices))
    val args = commandOf(savedElsewhere.submit(offered))
    assertEquals(patchFields(args), Some(Json.obj("description" -> "d".asJson)))

  test("a rejected select choice keeps blocking submit"):
    val rejected = open(form, dbWith(task("T0")))
      .setSelectInput(title, Select.Observation(Left(SelectError.InvalidSelection)))
    val (blocked, effect) = typed(rejected, description.name, "d").submit
    assertEquals(effect, PageEffect.None)
    assertEquals(blocked.errorsOf(title).map(_.code), List(ValidationCode.InvalidSelectValue))

  test("an undecodable row reads as Absent"):
    val broken = TypedDb.detached[(tasks: Task, comments: Comment)](
      Map(MarcelEntity.of[Task].name -> Map(taskId.toRef -> Map("id" -> Json.fromString("t-1"))))
    )
    assertEquals(form.bind(broken), SliceOne.Absent)

  test("an edit of a plain argument alone emits the command with an empty patch"):
    val args = submitted(open(form, dbWith(task("T0"))).setValue(_.notifyAssignee, true))
    assertEquals(args.notifyAssignee, true)
    assertEquals(args.task.isEmpty, true)
    assertEquals(patchFields(args), Some(Json.obj()))

  test("a removed row reads as Absent"):
    val edited = typed(open(form, dbWith(task("T0"))), description.name, "written offline")
    assertEquals(edited.bind(dbWith()), SliceOne.Absent)

  test("a row not yet on this client reads as Pending"):
    val comment = CommandFormHandle
      .from[Any, Unit, EditCommentCommand, Unit](EditComment)
      .editing(_.comment, RefTo[Comment]("c-1"))
    assertEquals(comment.bind(dbWith(task("T0"))), SliceOne.Pending)

  test("submit with a db binds to the latest row before it parses"):
    val retyped = typed(open(unchecked(form), dbWith(task("T0"))), title.name, "T1")
    val atLatest = commandOf(retyped.submit(None, dbWith(task("T1")), ()))
    assertEquals(patchFields(atLatest), Some(Json.obj()))
    val args = commandOf(retyped.submit(None, dbWith(task("T2")), ()))
    assertEquals(patchFields(args), Some(Json.obj("title" -> "T1".asJson)))

  test("submit with a db emits nothing while the row is pending or gone"):
    val edited = typed(open(form, dbWith(task("T0"))), title.name, "T1")
    assertEquals(edited.submit(None, dbWith(), ())._2, PageEffect.None)
    val comment = CommandFormHandle
      .from[Any, Unit, EditCommentCommand, Unit](EditComment)
      .editing(_.comment, RefTo[Comment]("c-1"))
      .setInput("comment/body", Input.Observation("hi"))
    assertEquals(comment.submit(None, dbWith(), ())._2, PageEffect.None)

  test("submit with a db runs the spec's client authorization"):
    val signed = CommandFormHandle
      .from[Any, Unit, EditTaskCommand, User](SignedEditTask)
      .editing(_.task, taskId)
    val edited = typed(open(unchecked(signed), dbWith(task("T0"))), title.name, "T1")
    val (refused, effect) = edited.submit(None, dbWith(task("T0")), ())
    assertEquals(effect, PageEffect.None)
    assertEquals(refused.formErrors.map(_.code.value), List("REQUIRES_LOGIN"))
    assertEquals(refused.submitting, false)

  test("a second submit while the save is in flight emits nothing"):
    val edited = typed(open(unchecked(form), dbWith(task("T0"))), title.name, "T1")
    val (inFlight, _) = edited.submit(None, dbWith(task("T0")), ())
    assertEquals(inFlight.submitting, true)
    assertEquals(inFlight.submit(None, dbWith(task("T0")), ())._2, PageEffect.None)

  test("an edit form that clears on confirm stays bound to its row"):
    val edited = typed(open(unchecked(form.clearOnConfirm), dbWith(task("T0"))), title.name, "B")
    val (saved, _) = confirmed(edited)
    assertEquals(saved.edits, Map.empty[String, String])
    assertEquals(open(saved, dbWith(task("B"))).valueOf(title.name), "B")

  test("an interval field edits one end and keeps the row's other end"):
    val stay = DateInterval.Inclusive.of(LocalDate.of(2026, 6, 1), LocalDate.of(2026, 6, 3))
    val bound = open(form, dbWith(task("T0", stay = stay.toOption)))
    assertEquals(bound.valueOf("task/stay.start"), "2026-06-01")
    assertEquals(bound.valueOf("task/stay.last"), "2026-06-03")
    val longer = unchecked(bound).setDraft("task/stay.last", "2026-06-05")
    assertEquals(
      submitted(longer).task.get(_.stay),
      Some(DateInterval.Inclusive.of(LocalDate.of(2026, 6, 1), LocalDate.of(2026, 6, 5)).toOption)
    )
    assertEquals(
      patchFields(submitted(longer)).flatMap(_.asObject).map(_.keys.toList),
      Some(List("stay"))
    )
    val retyped =
      bound.setDraft("task/stay.last", "2026-06-05").setDraft("task/stay.last", "2026-06-03")
    assertEquals(retyped.submit._2, PageEffect.None)

object PatchFormSpec:
  val taskId: RefTo[Task] = RefTo[Task]("t-1")

  final case class Task(
      id: RefTo[Task],
      createdAt: Instant,
      updatedAt: Instant,
      title: NonEmptyString,
      description: Option[String],
      estimate: Option[Double],
      stay: Option[DateInterval.Inclusive],
      due: Option[LocalDate],
      starts: Option[LocalTime],
      rating: Double
  ) extends Entity[Task] derives MarcelCodec, MarcelEntity

  def task(
      title: String,
      description: Option[String] = None,
      estimate: Option[Double] = None,
      stay: Option[DateInterval.Inclusive] = None,
      due: Option[LocalDate] = None,
      starts: Option[LocalTime] = None,
      rating: Double = 3
  ): Task =
    Task(
      taskId,
      Instant.EPOCH,
      Instant.EPOCH,
      NonEmptyString.unsafe(title),
      description,
      estimate,
      stay,
      due,
      starts,
      rating
    )

  final case class TaskDetails(
      title: NonEmptyString,
      description: Option[String],
      estimate: Option[Double],
      stay: Option[DateInterval.Inclusive],
      due: Option[LocalDate],
      starts: Option[LocalTime],
      rating: Double
  ) extends PatchShape[Task] derives PatchSchema

  val otherTitle: SelectOption[NonEmptyString] =
    SelectOption(NonEmptyString.unsafe("Other"), "Other")

  val exactRange: SliderRangeEvaluator = new SliderRangeEvaluator:
    def nativeDefault(rules: SliderRules): Double = rules.min
    def normalized(value: Double, rules: SliderRules): Double = value

  final case class RateCommand(rating: Double) derives MarcelCodec

  val rateDefaults: Map[String, String] = Map("rating" -> "2.5")

  object Rate extends CommandSpec[Any, Unit, RateCommand, Unit]:
    def access = AccessRule.public[Any, RateCommand]
    def validate(args: RateCommand, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: RateCommand, db: TypedDb[Any]) = Nil

  final case class EditTaskCommand(task: Patch[TaskDetails], notifyAssignee: Boolean)
      derives MarcelCodec:
    def alias: Patch[TaskDetails] = task

  object EditTask extends CommandSpec[Any, Unit, EditTaskCommand, Unit]:
    def access = AccessRule.public[Any, EditTaskCommand]
    override def whenDataChangedSinceSeen(conflict: Conflict[EditTaskCommand]) = Overwrite
    def validate(args: EditTaskCommand, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: EditTaskCommand, db: TypedDb[Any]) =
      List(EventDraft.updateEntity(args.task))

  object SignedEditTask extends CommandSpec[Any, Unit, EditTaskCommand, User]:
    def access: AccessRule[Any, Unit, EditTaskCommand, User] =
      AccessRule.authenticated[Any, EditTaskCommand]
    override def whenDataChangedSinceSeen(conflict: Conflict[EditTaskCommand]) = Overwrite
    def validate(args: EditTaskCommand, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: EditTaskCommand, db: TypedDb[Any]) =
      List(EventDraft.updateEntity(args.task))

  @unbounded
  final case class Comment(id: RefTo[Comment], createdAt: Instant, updatedAt: Instant, body: String)
      extends Entity[Comment] derives MarcelCodec, MarcelEntity

  final case class CommentBody(body: String) extends PatchShape[Comment] derives PatchSchema

  final case class EditCommentCommand(comment: Patch[CommentBody]) derives MarcelCodec

  object EditComment extends CommandSpec[Any, Unit, EditCommentCommand, Unit]:
    def access = AccessRule.public[Any, EditCommentCommand]
    override def whenDataChangedSinceSeen(conflict: Conflict[EditCommentCommand]) = Overwrite
    def validate(args: EditCommentCommand, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: EditCommentCommand, db: TypedDb[Any]) =
      List(EventDraft.updateEntity(args.comment))
