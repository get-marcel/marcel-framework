package marcel.cli.inspection.readers

import marcel.cli.compile.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import munit.FunSuite

class PageWiringSurfaceSpec extends FunSuite:

  private val appSource =
    """package app

import java.time.Instant
import marcel.core.*
import marcel.read.*
import marcel.values.*
import marcel.page.*

case class Service(id: RefTo[Service], createdAt: Instant, updatedAt: Instant, name: NonEmptyString)
    extends Entity[Service]
case class Booking(id: RefTo[Booking], createdAt: Instant, updatedAt: Instant) extends Entity[Booking]

// The realistic aliases every generated app carries. Booking is deliberately reachable ONLY
// through them: a page whose signatures mention `db: Db` (or a handle's Schema parameter) must
// not be credited with referencing every entity in the app.
type Schema = (services: Service, bookings: Booking)
type Db = TypedDb[Schema]

case class CreateServiceCommand(name: String)
object CreateServiceCommand extends CommandSpec[Any, Any, CreateServiceCommand, Any]

case class DeleteServiceCommand(ref: String)
object DeleteServiceCommand extends CommandSpec[Any, Any, DeleteServiceCommand, Any]

case class UpdateServiceCommand(ref: String)
object UpdateServiceCommand extends CommandSpec[Any, Any, UpdateServiceCommand, Any]

// The spec object and its args type are named DIFFERENTLY on purpose: the wiring must record
// both (the receiver of `.query` and the handle's type argument).
case class SlotArgs(day: String)
object ListSlotsQuery extends QuerySpec[Any, Any, SlotArgs, Any, List[String]]

object AdminServicesPage:
  case class Model(
      create: CommandFormHandle[Schema, Any, CreateServiceCommand] =
        CreateServiceCommand.form.clearOnConfirm,
      remove: ActionHandle[Schema, Any, DeleteServiceCommand] = DeleteServiceCommand.action,
      slots: QueryHandle[Schema, Any, SlotArgs, List[String]] = ListSlotsQuery.query,
      services: List[Service] = Nil
  )
  val init: Model = Model()

  // The realistic update shape: `db: Db` in the signature, like every generated page.
  def update(db: Db, model: Model): Model = if db.tag.isEmpty then model else model

  // A generic helper INSIDE the page: its type parameter names no command, so it must not wire
  // anything by itself.
  def handleLabel[A](handle: ActionHandle[Schema, Any, A]): Int = 0

  enum Msg:
    case SetName(value: String)
    case Submit

case class OpenSlotCountArgs(day: String)
object OpenSlotCountQuery extends LiveQuerySpec[Any, Any, OpenSlotCountArgs, Any, Int]
object WeekTotalQuery extends LiveQuerySpec[Any, Any, OpenSlotCountArgs, Any, Int]
object StaffCountQuery extends LiveQuerySpec[Any, Any, OpenSlotCountArgs, Any, Int]
object InitOnlyQuery extends LiveQuerySpec[Any, Any, OpenSlotCountArgs, Any, Int]
object RowQuery extends LiveQuerySpec[Any, Any, OpenSlotCountArgs, Any, Int]
object EventOnlyQuery extends LiveQuerySpec[Any, Any, OpenSlotCountArgs, Any, Int]
object UncalledQuery extends LiveQuerySpec[Any, Any, OpenSlotCountArgs, Any, Int]
object LocalDefQuery extends LiveQuerySpec[Any, Any, OpenSlotCountArgs, Any, Int]
object TypedValQuery extends LiveQuerySpec[Any, Any, OpenSlotCountArgs, Any, Int]
object CardQuery extends LiveQuerySpec[Any, Any, OpenSlotCountArgs, Any, Int]
object BoundedQuery extends LiveQuerySpec[Any, Any, OpenSlotCountArgs, Any, Int]
object ForwardedQuery extends LiveQuerySpec[Any, Any, OpenSlotCountArgs, Any, Int]
object CurriedQuery extends LiveQuerySpec[Any, Any, OpenSlotCountArgs, Any, Int]
object ConstructorQuery extends LiveQuerySpec[Any, Any, OpenSlotCountArgs, Any, Int]
object UpdateOnlyCardQuery extends LiveQuerySpec[Any, Any, OpenSlotCountArgs, Any, Int]
type CountQuery[A] = LiveQuerySpec[Any, Any, A, Any, Int]

object AgendaChrome:
  def header(day: String): Live[Int] = WeekTotalQuery.watch(OpenSlotCountArgs(day))

object CountCards:
  def card[A](spec: CountQuery[A], args: A): Live[Int] = spec.watch(args)
  def bounded[S <: CountQuery[OpenSlotCountArgs]](spec: S, day: String): Live[Int] =
    spec.watch(OpenSlotCountArgs(day))
  def forwarded[A](spec: CountQuery[A], args: A): Live[Int] = card(spec, args)
  def curried[A](spec: CountQuery[A])(args: A): Live[Int] = forwarded(spec, args)

class CountBadge():
  def this(spec: CountQuery[OpenSlotCountArgs], day: String) =
    this()
    val _ = spec.watch(OpenSlotCountArgs(day))

object Events:
  def onInput[M](handler: String => M): List[M] = Nil

trait Badge:
  def render(day: String): Live[Int]

object StaffBadge extends Badge:
  def render(day: String): Live[Int] = StaffCountQuery.watch(OpenSlotCountArgs(day))

object Tiles:
  val count: String => Live[Int] = day => StaffCountQuery.watch(OpenSlotCountArgs(day))

object AgendaPage:
  case class Model(day: String, initial: Live[Int] = InitOnlyQuery.watch(OpenSlotCountArgs("")))
  enum Msg:
    case NoOp
  def update(model: Model): Live[Int] = InitOnlyQuery.watch(OpenSlotCountArgs(model.day))
  private def summary(model: Model): List[Live[Int]] =
    val query = OpenSlotCountQuery
    List(query.watch(OpenSlotCountArgs(model.day)), AgendaChrome.header(model.day)) ++
      List(model.day).map(day => RowQuery.watch(OpenSlotCountArgs(day)))
  def view(model: Model): List[Live[Int]] = summary(model)

object EventPage:
  case class Model(day: String)
  enum Msg:
    case Counted(count: Live[Int])
  def view(model: Model): List[Live[Int]] =
    def uncalled: Live[Int] = UncalledQuery.watch(OpenSlotCountArgs(model.day))
    val handlers = Events.onInput(raw => Msg.Counted(EventOnlyQuery.watch(OpenSlotCountArgs(raw))))
    handlers.map(_ => Live.Pending)

object HelperPage:
  case class Model(day: String)
  enum Msg:
    case NoOp
  def update(model: Model): Live[Int] =
    CountCards.card(UpdateOnlyCardQuery, OpenSlotCountArgs(model.day))
  def view(model: Model): List[Live[Int]] =
    def counter: Live[Int] = LocalDefQuery.watch(OpenSlotCountArgs(model.day))
    val typed: CountQuery[OpenSlotCountArgs] = TypedValQuery
    val _ = new CountBadge(ConstructorQuery, model.day)
    List(
      counter,
      typed.watch(OpenSlotCountArgs(model.day)),
      CountCards.card(CardQuery, OpenSlotCountArgs(model.day)),
      CountCards.bounded(BoundedQuery, model.day),
      CountCards.forwarded(ForwardedQuery, OpenSlotCountArgs(model.day)),
      CountCards.curried(CurriedQuery)(OpenSlotCountArgs(model.day))
    )

object BadgePage:
  case class Model(day: String)
  enum Msg:
    case NoOp
  val badge: Badge = StaffBadge
  def view(model: Model): Live[Int] = badge.render(model.day)

object TilePage:
  case class Model(day: String)
  enum Msg:
    case NoOp
  def view(model: Model): Live[Int] = Tiles.count(model.day)

object ScaffoldPage:
  case class Model()
  val init: Model = Model()
  enum Msg:
    case NoOp

// A page that only MENTIONS commands in a comment and a string. Text can never wire an edge.
object CommentedPage:
  // CreateServiceCommand.action would wire it if this pass read source text
  val note: String = "UpdateServiceCommand.form"
  case class Model()
  val init: Model = Model()
  enum Msg:
    case NoOp

// Not a page (no `Page` suffix): contributes no wiring entry however many handles it names.
object HelperUi:
  def actionError[A](handle: ActionHandle[Any, Any, A]): Int = 1

// A reusable component OUTSIDE any page holding a real handle: invisible to per-page wiring,
// but the global surface must see it — it is the evidence behind the attribution-gap downgrade.
object ServiceFormSection:
  val update: ActionHandle[Schema, Any, UpdateServiceCommand] = UpdateServiceCommand.action
"""

  private lazy val actual: AppContractSnapshot =
    AppWorkspace.inspect("marcel-page-wiring", Platform.ScalaJs)(
      "shared/access.scala" -> AppWorkspace.accessStub,
      "shared/domainPrimitives.scala" -> AppWorkspace.primitivesStub,
      "shared/specs.scala" -> AppWorkspace.specStub,
      "js/ActionHandle.scala" -> AppWorkspace.actionHandleStub,
      "js/CommandFormHandle.scala" -> AppWorkspace.formHandleStub,
      "js/QueryHandle.scala" -> AppWorkspace.queryHandleStub,
      "js/Live.scala" -> AppWorkspace.liveStub,
      "js/pages/Pages.scala" -> appSource
    )

  private def wiring(ref: String): ActualPageWiring =
    actual.pageWirings.find(_.ref == ref).getOrElse(fail(s"wiring for $ref missing"))

  test("handle type applications and builder receivers wire the page's commands") {
    assertEquals(
      wiring("AdminServicesPage").commandHandleRefs,
      List("CreateServiceCommand", "DeleteServiceCommand")
    )
  }

  test("query consumption records both the spec object and the handle's args type") {
    assertEquals(wiring("AdminServicesPage").queryHandleRefs, List("ListSlotsQuery", "SlotArgs"))
  }

  test("a watch counts only on the view path, through a page helper, an alias or another object") {
    assertEquals(
      wiring("AgendaPage").watchedLiveQueryRefs,
      List("OpenSlotCountQuery", "RowQuery", "WeekTotalQuery")
    )
    assertEquals(wiring("AdminServicesPage").watchedLiveQueryRefs, Nil)
  }

  test("a watch in an event handler or an uncalled local def is not credited") {
    assertEquals(wiring("EventPage").watchedLiveQueryRefs, Nil)
  }

  test("a called local def, a typed val and a helper's parameter credit the spec view passes") {
    assertEquals(
      wiring("HelperPage").watchedLiveQueryRefs,
      List(
        "BoundedQuery",
        "CardQuery",
        "ConstructorQuery",
        "CurriedQuery",
        "ForwardedQuery",
        "LocalDefQuery",
        "TypedValQuery"
      )
    )
  }

  test("a watch reached through an abstract member or a function value is not credited") {
    assertEquals(wiring("BadgePage").watchedLiveQueryRefs, Nil)
    assertEquals(wiring("TilePage").watchedLiveQueryRefs, Nil)
  }

  test("referenced app types include rendered entities and exclude untouched ones") {
    val referenced = wiring("AdminServicesPage").referencedAppTypeRefs
    assert(referenced.contains("Service"), referenced)
    assert(!referenced.contains("Booking"), referenced)
  }

  test("Msg cases are collected per page, in declaration order") {
    assertEquals(wiring("AdminServicesPage").msgCases, List("SetName", "Submit"))
    assertEquals(wiring("ScaffoldPage").msgCases, List("NoOp"))
  }

  test("a scaffold page wires nothing") {
    assertEquals(wiring("ScaffoldPage").commandHandleRefs, Nil)
    assertEquals(wiring("ScaffoldPage").queryHandleRefs, Nil)
    assertEquals(wiring("ScaffoldPage").watchedLiveQueryRefs, Nil)
  }

  test("comments and strings never wire an edge") {
    assertEquals(wiring("CommentedPage").commandHandleRefs, Nil)
  }

  test("only *Page objects get a wiring entry") {
    assert(!actual.pageWirings.exists(_.ref == "HelperUi"))
    assertEquals(
      actual.pageWirings.map(_.ref),
      List(
        "AdminServicesPage",
        "AgendaPage",
        "BadgePage",
        "CommentedPage",
        "EventPage",
        "HelperPage",
        "ScaffoldPage",
        "TilePage"
      )
    )
  }

  test("wirings point at the page declaration in its file") {
    assertEquals(wiring("AdminServicesPage").source.file, "js/pages/Pages.scala")
  }

  test("the global surface sees every builder call, inside a page or not") {
    assert(!actual.pageWirings.exists(_.commandHandleRefs.contains("UpdateServiceCommand")))
    assertEquals(
      actual.builtCommandHandleRefs,
      List("CreateServiceCommand", "DeleteServiceCommand", "UpdateServiceCommand")
    )
  }

  private val editFormStub =
    """package marcel

package entity {
final class Patch[S](val fields: List[String])
trait PatchShape[E]
}

package forms {
import marcel.entity.Patch
final case class FormPath[-A, +B](name: String)
object FormPath:
  def within[A, S, B](patch: A => Patch[S], field: S => B): FormPath[A, B] = FormPath("")
}

package read {
enum SliceOne[+A]:
  case Pending
  case Found(value: A)
  case Absent
}

package page {
import marcel.core.*
import marcel.entity.Patch
import marcel.read.{SliceOne, TypedDb}

final case class CommandFormHandle[S, AuthContext, A](spec: CommandSpec[S, AuthContext, A, Any]):
  def editing[Shape, E](field: A => Patch[Shape], ref: RefTo[E]): CommandFormHandle[S, AuthContext, A] =
    this
  def bind(db: TypedDb[S]): SliceOne[CommandFormHandle[S, AuthContext, A]] =
    SliceOne.Found(this)

extension [S, AuthContext, A, P](spec: CommandSpec[S, AuthContext, A, P])
  def form: CommandFormHandle[S, AuthContext, A] =
    CommandFormHandle(spec.asInstanceOf[CommandSpec[S, AuthContext, A, Any]])
}
"""

  private val editPageSource =
    """package app

import java.time.Instant
import marcel.core.*
import marcel.entity.*
import marcel.forms.FormPath
import marcel.read.*
import marcel.values.*
import marcel.page.*

case class Task(id: RefTo[Task], createdAt: Instant, updatedAt: Instant, title: NonEmptyString)
    extends Entity[Task]
case class TaskDetails(title: NonEmptyString) extends PatchShape[Task]

type Schema = (tasks: Task)
type Db = TypedDb[Schema]

case class EditTaskCommand(task: Patch[TaskDetails], notifyAssignee: Boolean)
object EditTaskCommand extends CommandSpec[Schema, Any, EditTaskCommand, Any]

object EditTaskPage:
  case class Model(edit: CommandFormHandle[Schema, Any, EditTaskCommand])
  def init(task: RefTo[Task]): Model =
    Model(EditTaskCommand.form.editing(_.task, task))
  def view(db: Db, model: Model): String =
    model.edit.bind(db) match
      case SliceOne.Found(_) => FormPath.within[EditTaskCommand, TaskDetails, NonEmptyString](_.task, _.title).name
      case SliceOne.Pending => ""
      case SliceOne.Absent => ""
  enum Msg:
    case Submit
"""

  test("a page editing a row through editing, bind and FormPath.within wires its command") {
    val edited = AppWorkspace.inspect("marcel-page-edit-wiring", Platform.ScalaJs)(
      "shared/access.scala" -> AppWorkspace.accessStub,
      "shared/domainPrimitives.scala" -> AppWorkspace.primitivesStub,
      "shared/specs.scala" -> AppWorkspace.specStub,
      "js/CommandFormHandle.scala" -> editFormStub,
      "js/pages/EditTaskPage.scala" -> editPageSource
    )
    val page = edited.pageWirings.find(_.ref == "EditTaskPage").getOrElse(fail("no wiring"))
    assertEquals(page.commandHandleRefs, List("EditTaskCommand"))
    assert(page.referencedAppTypeRefs.contains("Task"), page.referencedAppTypeRefs)
    assertEquals(page.msgCases, List("Submit"))
    assertEquals(edited.builtCommandHandleRefs, List("EditTaskCommand"))
  }
