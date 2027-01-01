package app

import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.values.*
import marcel.appaccess.DeclaredAccess
import marcel.effects.{Clock, PortFailure, SystemClock}
import marcel.i18n.*

import java.nio.file.{Path, Paths}
import java.time.Instant

type Schema =
  (
      projects: Project,
      tasks: Task,
      comments: Comment,
      memberships: Membership,
      approvals: Approval,
      documents: Document,
      bookings: Booking,
      feedbackEntries: FeedbackEntry,
      importCheckpoints: ImportCheckpoint
  )
type Db = TypedDb[Schema]
type AuthContext = AppAccess.AuthContext
type Authed[A] = CommandSpec[Schema, AuthContext, A, User]
type Public[A] = CommandSpec[Schema, AuthContext, A, Unit]
type AuthedQuery[A, R] = QuerySpec[Schema, AuthContext, A, User, R]
type PublicQuery[A, R] = QuerySpec[Schema, AuthContext, A, Unit, R]

type AuthedLiveQuery[A, R] = LiveQuerySpec[Schema, AuthContext, A, User, R]
type PublicLiveQuery[A, R] = LiveQuerySpec[Schema, AuthContext, A, Unit, R]

case class Membership(
    id: RefTo[Membership],
    createdAt: Instant,
    updatedAt: Instant,
    orgId: String,
    userId: RefTo[User]
) extends Entity[Membership] derives MarcelCodec, MarcelEntity:
  def user(using db: Db): Option[User] = userId.resolve

case class Approval(
    id: RefTo[Approval],
    createdAt: Instant,
    updatedAt: Instant,
    note: String,
    approverId: RefTo[User]
) extends Entity[Approval] derives MarcelCodec, MarcelEntity:
  def approver(using db: Db): Option[User] = approverId.resolve

case class Document(
    id: RefTo[Document],
    createdAt: Instant,
    updatedAt: Instant,
    orgId: String,
    title: String
) extends Entity[Document] derives MarcelCodec, MarcelEntity

enum BookingStatus derives EnumCodec:
  case Confirmed, Cancelled

case class Booking(
    id: RefTo[Booking],
    createdAt: Instant,
    updatedAt: Instant,
    room: String,
    period: DateTimeInterval,
    guests: PositiveInt,
    highChairs: NonNegativeInt,
    status: BookingStatus
) extends Entity[Booking] derives MarcelCodec, MarcelEntity

object Booking extends MarcelEntityCompanion[Booking]

case class NewBooking(
    room: String,
    period: DateTimeInterval,
    guests: PositiveInt,
    highChairs: NonNegativeInt,
    status: BookingStatus
) derives MarcelCodec

case class FeedbackEntry(
    id: RefTo[FeedbackEntry],
    createdAt: Instant,
    updatedAt: Instant,
    text: String
) extends Entity[FeedbackEntry] derives MarcelCodec, MarcelEntity

case class ImportCheckpoint(
    id: RefTo[ImportCheckpoint],
    createdAt: Instant,
    updatedAt: Instant,
    position: String
) extends Entity[ImportCheckpoint] derives MarcelCodec, MarcelEntity

case class Post(id: RefTo[Post], createdAt: Instant, updatedAt: Instant, title: String)
    extends Entity[Post] derives MarcelCodec, MarcelEntity

case class Tag(id: RefTo[Tag], createdAt: Instant, updatedAt: Instant, name: String)
    extends Entity[Tag] derives MarcelCodec, MarcelEntity

object RuleErrors:
  inline val EmptyName = "EMPTY_NAME"

abstract class PureHandler[A](s: CommandSpec[Schema, AuthContext, A, Any])(using MarcelValidator[A])
    extends marcel.handlers.PureHandler[Schema, AuthContext, A](s)

object CreateBookingHandler extends PureHandler(CreateBookingCommand)

case class CommandPorts(clock: Clock = SystemClock)

case class Ports(clock: Clock = SystemClock)

given DeclaredAccess = DeclaredAccess.inviteOnly

type AppHandlers = CreateBookingHandler.type *: EmptyTuple

// Never booted: dbPath and ports are placeholders for the compile check.
object AppMain extends MarcelApp[Schema, AuthContext, CommandPorts, Ports, AppHandlers]:
  val name: String = "app-coder-guide"
  val dbPath: Path = Paths.get("app-coder-guide-unused.db")
  override def copy: CopyCatalog = Copy.definitions
  override def scopeRegistry = summon[ScopeRegistry[AppAccess.AppScope]]
  override val commandPorts: CommandPorts = CommandPorts()
  override val ports: Ports = Ports()
  val handlers: AppHandlers = CreateBookingHandler *: EmptyTuple
  override val readPolicy: ReadPolicy.Aux[Schema, AuthContext] = AppReadPolicy
  override val writePolicy: WriteRules[Schema, AuthContext] = AppWritePolicy
  override val invariants: InvariantSet = AppInvariants

object Copy:
  val moreHighChairsThanGuests = copy("A booking cannot need more high chairs than guests.")
  val emptyName = copy("Name cannot be empty.")
  val taskChanged = copy("Someone else changed this task. Check the current value and save again.")
  val limitChanged = copy("Someone else set this limit to {current}. Save again to replace it.")
  val limitRemoved = copy("Someone else removed this limit. Save again to create it.")
  val assistantCouldNotAnswer = copy("The assistant could not answer right now. Please try again.")
  val assistantNotConnected = copy(
    "The assistant isn't connected yet. Ask an admin to check its API key."
  )
  val assistantRefusedRequest = copy(
    "The assistant refused this request (code {code}). Contact support with this code."
  )
  val projectNotFound = copy("Project not found.")

  given bookingStatus: EnumCopy[BookingStatus] = enumCopy[BookingStatus]
  given appScope: EnumCopy[AppAccess.AppScope] = enumCopy[AppAccess.AppScope]

  val definitions = CopyCatalog.complete[Schema](
    moreHighChairsThanGuests,
    emptyName,
    taskChanged,
    limitChanged,
    limitRemoved,
    assistantCouldNotAnswer,
    assistantNotConnected,
    assistantRefusedRequest,
    projectNotFound,
    bookingStatus,
    appScope
  )

val AppInvariants: InvariantSet =
  Invariants.exhaustive[Schema](
    Invariant.none[Task],
    Invariant.none[Booking],
    Invariant.none[Project],
    Invariant.none[Comment],
    Invariant.none[Membership],
    Invariant.none[Approval],
    Invariant.none[Document],
    Invariant.none[FeedbackEntry],
    Invariant.none[ImportCheckpoint]
  )

def createOrUpdateBudget(args: SetBudgetCommand, db: Db): List[EventDraft] = Nil
