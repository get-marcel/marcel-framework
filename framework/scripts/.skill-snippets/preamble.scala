package app

import marcel.async.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.events.*
import marcel.forms.*
import marcel.handlers.*
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.values.*
import marcel.webhooks.*
import marcel.appaccess.DeclaredAccess
import marcel.effects.{
  NonIdempotentWriteEffect,
  Clock,
  EffectCtx,
  EmailError,
  EmailMessageId,
  EmailSender,
  FakeEmailSender,
  FileStorage,
  IdempotentWriteEffect,
  ReadEffect,
  PortFailure,
  Random,
  ReconciliationRequired,
  SecureRandomPort,
  SystemClock,
  TerminalFailure
}
import marcel.i18n.*
import marcel.llm.{LlmClient, LlmModel}
import io.circe.Json

import java.time.{Instant, YearMonth}

// --- Entities (chat domain — mirrors the running example in the skill docs) ---

case class ChatThread(
    id: RefTo[ChatThread],
    createdAt: Instant,
    updatedAt: Instant,
    title: String
) extends Entity[ChatThread] derives MarcelCodec, MarcelEntity

object ChatThread extends MarcelEntityCompanion[ChatThread]

case class NewChatThread(title: String) derives MarcelCodec

enum ChatRole derives EnumCodec:
  case User, Assistant

case class ChatMessage(
    id: RefTo[ChatMessage],
    createdAt: Instant,
    updatedAt: Instant,
    role: ChatRole,
    content: String,
    edited: Boolean
) extends Entity[ChatMessage] derives MarcelCodec, MarcelEntity

object ChatMessage extends MarcelEntityCompanion[ChatMessage]

case class NewChatMessage(
    role: ChatRole,
    content: String,
    edited: Boolean = false
) derives MarcelCodec

case class StudyTopic(id: RefTo[StudyTopic], createdAt: Instant, updatedAt: Instant, name: String)
    extends Entity[StudyTopic] derives MarcelCodec, MarcelEntity:
  def practiceExercises(using db: Db): List[PracticeExercise] =
    db.practiceExercises.referencing(_.topicId, this.id)

object StudyTopic extends MarcelEntityCompanion[StudyTopic]

case class PracticeExercise(
    id: RefTo[PracticeExercise],
    createdAt: Instant,
    updatedAt: Instant,
    statement: String,
    topicId: RefTo[StudyTopic]
) extends Entity[PracticeExercise] derives MarcelCodec, MarcelEntity:
  def topic(using db: Db): Option[StudyTopic] = topicId.resolve

object PracticeExercise extends MarcelEntityCompanion[PracticeExercise]

case class NewPracticeExercise(statement: String, topicId: RefTo[StudyTopic]) derives MarcelCodec

// --- Deadline-bearing entities + their events, consumed by the designated
//     temporal-rules snippet (a timer must anchor on a real `Instant` field, and
//     its declared write scope must name real AppEvent types) ---

enum TaskStatus derives EnumCodec:
  case Open, Done

case class Task(
    id: RefTo[Task],
    createdAt: Instant,
    updatedAt: Instant,
    dueAt: Instant,
    status: TaskStatus
) extends Entity[Task] derives MarcelCodec, MarcelEntity

object Task extends MarcelEntityCompanion[Task]

enum TicketStatus derives EnumCodec:
  case Open, Closed

case class Ticket(
    id: RefTo[Ticket],
    createdAt: Instant,
    updatedAt: Instant,
    slaDeadline: Instant,
    status: TicketStatus
) extends Entity[Ticket] derives MarcelCodec, MarcelEntity

object Ticket extends MarcelEntityCompanion[Ticket]

case class TaskDueSoon(taskId: RefTo[Task]) extends AppEvent derives MarcelCodec
given AppEventMeta[TaskDueSoon] = AppEvent.derived[TaskDueSoon]

case class SlaWarning(ticketId: RefTo[Ticket]) extends AppEvent derives MarcelCodec
given AppEventMeta[SlaWarning] = AppEvent.derived[SlaWarning]

case class SlaBreached(ticketId: RefTo[Ticket]) extends AppEvent derives MarcelCodec
given AppEventMeta[SlaBreached] = AppEvent.derived[SlaBreached]

case class SlaEscalated(ticketId: RefTo[Ticket]) extends AppEvent derives MarcelCodec
given AppEventMeta[SlaEscalated] = AppEvent.derived[SlaEscalated]

// --- Reservation-expiry entities, consumed by the designated scheduling snippet
//     (the "hand-rolled temporal rule" anti-pattern's declarative replacement) ---

enum AppointmentStatus derives EnumCodec:
  case Pending, Confirmed, Expired

case class Appointment(
    id: RefTo[Appointment],
    createdAt: Instant,
    updatedAt: Instant,
    startAt: Instant,
    confirmationDeadlineAt: Instant,
    status: AppointmentStatus
) extends Entity[Appointment] derives MarcelCodec, MarcelEntity

object Appointment extends MarcelEntityCompanion[Appointment]

case class AppointmentExpired(appointmentId: RefTo[Appointment]) extends AppEvent
    derives MarcelCodec
given AppEventMeta[AppointmentExpired] = AppEvent.derived[AppointmentExpired]

// --- Schema + aliases (mirror shared/Entities.scala) ---

type Schema =
  (
      chatThreads: ChatThread,
      chatMessages: ChatMessage,
      studyTopics: StudyTopic,
      practiceExercises: PracticeExercise,
      invoices: Invoice,
      tasks: Task,
      tickets: Ticket,
      appointments: Appointment,
      orders: Order,
      projects: Project,
      rows: Row,
      quotes: Quote,
      shops: Shop,
      payments: Payment,
      posts: Post,
      comments: Comment,
      demoOrders: DemoOrder,
      checklists: Checklist,
      checklistItems: ChecklistItem,
      channels: Channel,
      channelPosts: ChannelPost,
      presences: Presence,
      reports: Report,
      expenses: Expense,
      giveaways: Giveaway,
      userProfiles: UserProfile,
      articles: Article,
      billingInvoices: BillingInvoice,
      profiles: Profile,
      reservations: Reservation
  )
type Db = TypedDb[Schema]
type AuthContext = Unit
type Authed[A] = CommandSpec[Schema, AuthContext, A, User]
type Public[A] = CommandSpec[Schema, AuthContext, A, Unit]
type AuthedQuery[A, R] = QuerySpec[Schema, AuthContext, A, User, R]
type PublicQuery[A, R] = QuerySpec[Schema, AuthContext, A, Unit, R]

type AuthedLiveQuery[A, R] = LiveQuerySpec[Schema, AuthContext, A, User, R]
type PublicLiveQuery[A, R] = LiveQuerySpec[Schema, AuthContext, A, Unit, R]

// --- Command specs consumed by the designated Handler / scenario snippets ---

/** Carries a `RefTo` because the scenario snippets need a payload for `ref("thread")` to fill. The
  * handler itself is declared by the `external-effect` snippet, not here.
  */
case class SendChatMessageCommand(threadId: RefTo[ChatThread], content: String) derives MarcelCodec

object SendChatMessageCommand extends Authed[SendChatMessageCommand]:
  def access = AccessRule.authenticated[Schema, SendChatMessageCommand]
  def validate(args: SendChatMessageCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: SendChatMessageCommand, db: Db) =
    List(ChatMessage.create(NewChatMessage(role = ChatRole.User, content = args.content)).draft)

/** The thread-creating command a scenario binds with `creates = "thread".as[ChatThread]`. */
case class StartChatThreadCommand(title: String) derives MarcelCodec

object StartChatThreadCommand extends Authed[StartChatThreadCommand]:
  def access = AccessRule.authenticated[Schema, StartChatThreadCommand]
  def validate(args: StartChatThreadCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: StartChatThreadCommand, db: Db) =
    List(ChatThread.create(NewChatThread(args.title)).draft)

object StartChatThreadHandler extends Handler(StartChatThreadCommand):
  def handle(args: StartChatThreadCommand, actor: User, ports: CommandPorts)(using
      db: Db
  ): Either[OperationError, List[EventDraft]] =
    Right(List(ChatThread.create(NewChatThread(args.title)).draft))

case class ChatThreadTitle(title: String) extends PatchShape[ChatThread] derives PatchSchema

case class RenameChatThreadCommand(thread: Patch[ChatThreadTitle]) derives MarcelCodec

object RenameChatThreadCommand extends Authed[RenameChatThreadCommand]:
  def access = AccessRule.authenticated[Schema, RenameChatThreadCommand]
  override def whenDataChangedSinceSeen(conflict: Conflict[RenameChatThreadCommand]) = Reject(
    Copy.threadChanged
  )
  def validate(args: RenameChatThreadCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: RenameChatThreadCommand, db: Db) =
    List(EventDraft.updateEntity(args.thread))

// --- Invoice entity + command, consumed by the designated permissions-read-policy
//     snippet (a read rule asserted in both directions through `world.viewedBy`) ---

case class Invoice(
    id: RefTo[Invoice],
    createdAt: Instant,
    updatedAt: Instant,
    total: Int
) extends Entity[Invoice] derives MarcelCodec, MarcelEntity

object Invoice extends MarcelEntityCompanion[Invoice]

case class NewInvoice(total: Int) derives MarcelCodec

case class IssueInvoiceCommand(total: Int) derives MarcelCodec

object IssueInvoiceCommand extends Authed[IssueInvoiceCommand]:
  def access = AccessRule.authenticated[Schema, IssueInvoiceCommand]
  def validate(args: IssueInvoiceCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: IssueInvoiceCommand, db: Db) =
    List(Invoice.create(NewInvoice(args.total)).draft)

object IssueInvoiceHandler extends Handler(IssueInvoiceCommand):
  def handle(args: IssueInvoiceCommand, actor: User, ports: CommandPorts)(using
      db: Db
  ): Either[OperationError, List[EventDraft]] =
    Right(List(Invoice.create(NewInvoice(args.total)).draft))

case class Order(
    id: RefTo[Order],
    createdAt: Instant,
    updatedAt: Instant,
    orderNumber: NonEmptyString,
    customerName: NonEmptyString,
    email: Email
) extends Entity[Order] derives MarcelCodec, MarcelEntity

object Order extends MarcelEntityCompanion[Order]

case class NewOrder(orderNumber: NonEmptyString, customerName: NonEmptyString, email: Email)
    derives MarcelCodec

case class PlaceOrderCommand(
    orderNumber: NonEmptyString,
    customerName: NonEmptyString,
    email: Email
) derives MarcelCodec

object PlaceOrderCommand extends Authed[PlaceOrderCommand]:
  def access = AccessRule.authenticated[Schema, PlaceOrderCommand]
  def validate(args: PlaceOrderCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: PlaceOrderCommand, db: Db) =
    List(Order.create(NewOrder(args.orderNumber, args.customerName, args.email)).draft)

case class Project(
    id: RefTo[Project],
    createdAt: Instant,
    updatedAt: Instant,
    name: String
) extends Entity[Project] derives MarcelCodec, MarcelEntity

object Project extends MarcelEntityCompanion[Project]

case class NewProject(name: String) derives MarcelCodec

case class CreateProjectCommand(name: String) derives MarcelCodec

object CreateProjectCommand extends Public[CreateProjectCommand]:
  def access = AccessRule.public[Schema, CreateProjectCommand]
  def validate(args: CreateProjectCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: CreateProjectCommand, db: Db) =
    List(Project.create(NewProject(args.name)).draft)

object CreateProjectHandler extends Handler(CreateProjectCommand):
  def handle(args: CreateProjectCommand, actor: Unit, ports: CommandPorts)(using
      db: Db
  ): Either[OperationError, List[EventDraft]] =
    Right(List(Project.create(NewProject(args.name)).draft))

case class Row(
    id: RefTo[Row],
    createdAt: Instant,
    updatedAt: Instant,
    text: String
) extends Entity[Row] derives MarcelCodec, MarcelEntity

object Row extends MarcelEntityCompanion[Row]

case class NewRow(text: String) derives MarcelCodec

case class ImportFromFileCommand(path: String) derives MarcelCodec

object ImportFromFileCommand extends Authed[ImportFromFileCommand]:
  def access = AccessRule.authenticated[Schema, ImportFromFileCommand]
  def validate(args: ImportFromFileCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: ImportFromFileCommand, db: Db) = Nil

object ImportFromFileHandler extends Handler(ImportFromFileCommand):
  def handle(args: ImportFromFileCommand, actor: User, ports: CommandPorts)(using
      db: Db
  ): Either[OperationError, List[EventDraft]] =
    ports.files
      .readUtf8_!(args.path)
      .left
      .map(_ => Errors.fileUnreadable)
      .map(_.linesIterator.toList.map(line => Row.create(NewRow(line)).draft))

case class Quote(
    id: RefTo[Quote],
    createdAt: Instant,
    updatedAt: Instant,
    zip: String,
    priceCents: Int
) extends Entity[Quote] derives MarcelCodec, MarcelEntity

object Quote extends MarcelEntityCompanion[Quote]

case class NewQuote(zip: String, priceCents: Int) derives MarcelCodec

case class FetchShippingRateCommand(zip: String) derives MarcelCodec

object FetchShippingRateCommand extends Authed[FetchShippingRateCommand]:
  def access = AccessRule.authenticated[Schema, FetchShippingRateCommand]
  def validate(args: FetchShippingRateCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: FetchShippingRateCommand, db: Db) = Nil

case class AskAssistantCommand(question: String) derives MarcelCodec

object AskAssistantCommand extends Authed[AskAssistantCommand]:
  def access = AccessRule.authenticated[Schema, AskAssistantCommand]
  def validate(args: AskAssistantCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: AskAssistantCommand, db: Db) = Nil

// --- A server query, consumed by the `tests` skill's `.query` snippets ---

case class ThreadDigest(title: String, summary: String) derives MarcelCodec

case class ThreadDigestQuery(threadId: RefTo[ChatThread]) derives MarcelCodec

object ThreadDigestQuery extends AuthedQuery[ThreadDigestQuery, ThreadDigest]:
  def access = AccessRule.authenticated[Schema, ThreadDigestQuery]

object ThreadDigestHandler extends ServerQuery(ThreadDigestQuery):
  def run(args: ThreadDigestQuery, proof: User, ports: CommandPorts)(using
      db: Db
  ): Either[OperationError, ThreadDigest] =
    for
      thread <- db.chatThreads.findOrReject(args.threadId, "UNKNOWN_THREAD")
      summary <- ports.chatLlm
        .complete_!(Nil, s"Summarise the thread ${thread.title} in one line.")
        .left
        .map(failure => Errors.llmUnavailable(s"Thread digest failed: $failure"))
    yield ThreadDigest(thread.title, summary)

case class PendingAppointmentCountQuery(from: Instant) derives MarcelCodec

object PendingAppointmentCountQuery extends AuthedLiveQuery[PendingAppointmentCountQuery, Int]:
  def access = AccessRule.authenticated[Schema, PendingAppointmentCountQuery]

object PendingAppointmentCountHandler extends LiveQueryHandler(PendingAppointmentCountQuery):
  def run(args: PendingAppointmentCountQuery, actor: User)(using db: Db): Int =
    db.appointments.count(appointment =>
      appointment.status == AppointmentStatus.Pending && !appointment.startAt.isBefore(args.from)
    )

// --- App-specific sync effect port (mirror jvm/effects/ + jvm/CommandPorts.scala) ---

object AppSecrets extends AppSecretsBase:
  val bootstrapAdminPassword = Secret("BOOTSTRAP_ADMIN_PASSWORD", "Headless account password")
  val openAiKey = KnownSecrets.openAiKey
  val shippingApiKey = Secret("SHIPPING_API_KEY", "Shipping rates API key")
  val stripeWebhookSecret =
    Secret("STRIPE_WEBHOOK_SECRET", "Stripe webhook signing secret (whsec_...)")
  val whatsappAppSecret = Secret("WHATSAPP_APP_SECRET", "Meta app secret (signs deliveries)")
  val whatsappVerifyToken =
    Secret("WHATSAPP_VERIFY_TOKEN", "Verify token pasted into the Meta dashboard")
  val paymentsWebhookSecret =
    Secret("PAYMENTS_WEBHOOK_SECRET", "Payment provider webhook signing secret")

case class CommandPorts(
    chatLlm: ChatLlm = ChatLlmLive(LlmClient(LlmModel.OpenAi("gpt-6-luna"), AppSecrets.openAiKey)),
    exerciseWriter: ExerciseWriter = ExerciseWriterLive(
      LlmClient(LlmModel.OpenAi("gpt-6-luna"), AppSecrets.openAiKey)
    ),
    shippingApi: ShippingApi = ShippingApiLive,
    files: Files = FilesLive,
    catalog: ProductCatalog = ProductCatalogLive,
    fileStorage: FileStorage = FileStorage.fromEnv(),
    clock: Clock = SystemClock,
    random: Random = SecureRandomPort
)

// --- App full effect registry (async-only ports) ---

case class Ports(
    emailSender: EmailSender = new FakeEmailSender,
    clock: Clock = SystemClock,
    catalog: ProductCatalog = ProductCatalogLive
)

// --- A tracked effect the scenario snippets drive end to end ---

case class ChatDigestRequested(threadId: RefTo[ChatThread], to: Email)
    extends EffectRequested[EmailError] derives MarcelCodec

given EffectRequestedMeta[ChatDigestRequested] =
  EffectRequested.captured[ChatDigestRequested](EffectDeliveryMode.AtMostOnce)

/** Sends through a port and writes a row on success — the two halves a scenario asserts (the effect
  * EXECUTED, and what it wrote), and the message content a unit test asserts by calling `execute`
  * directly with a fake sender.
  */
object ChatDigestHandler
    extends CapturedAsyncHandler[ChatDigestRequested, EmailError, EmailMessageId]:

  val digestText: String = "Here is what happened in your chat."

  override def systemWriteScope: AsyncWriteScope =
    AsyncWriteScope.ofEntities(MarcelEntity.of[ChatMessage].name)

  def execute(req: ChatDigestRequested, ctx: EffectCtx, ports: Ports)(using
      cap: NonIdempotentWriteEffect
  ): Either[PortFailure[EmailError], EmailMessageId] =
    ports.emailSender
      .send_!(to = req.to, subject = "Your chat digest", html = digestHtml, text = digestText)

  def onSucceeded(req: ChatDigestRequested, ctx: EffectCtx, result: EmailMessageId)(using
      db: Db
  ): List[EventDraft] =
    List(ChatMessage.create(NewChatMessage(role = ChatRole.Assistant, content = digestText)).draft)

  def onSkipped(req: ChatDigestRequested, ctx: EffectCtx, reason: String)(using
      db: Db
  ): List[EventDraft] = Nil

  def onTerminalFailure(
      req: ChatDigestRequested,
      ctx: EffectCtx,
      failure: TerminalFailure[EmailError]
  )(using db: Db): List[EventDraft] = Nil

  def onNeedsManualReconciliation(
      req: ChatDigestRequested,
      ctx: EffectCtx,
      required: ReconciliationRequired
  )(using db: Db): List[EventDraft] = Nil

  /** Scoped import: `scalatags.Text.all.*` exports `title` and `content`, which would shadow this
    * file's own names at the top.
    */
  private def digestHtml: scalatags.Text.Frag =
    import scalatags.Text.all.*
    p(digestText)

// --- The app's composition root (mirror jvm/AppMain.scala) ---

// An app's generated shared/ContractAccess.scala supplies this given.
given DeclaredAccess = DeclaredAccess.inviteOnly

// Compiled, never run: the policies are terse stand-ins.
object AppMain
    extends MarcelApp[
      Schema,
      AuthContext,
      CommandPorts,
      Ports,
      (StartChatThreadHandler.type, IssueInvoiceHandler.type, PlaceOrderHandler.type)
    ]:

  val name: String = "skill-snippets"

  val dbPath: java.nio.file.Path = java.nio.file.Paths.get("skill-snippets-unused.db")

  override val commandPorts: CommandPorts = CommandPorts()

  override val ports: Ports = Ports()

  val handlers: (StartChatThreadHandler.type, IssueInvoiceHandler.type, PlaceOrderHandler.type) =
    (StartChatThreadHandler, IssueInvoiceHandler, PlaceOrderHandler)

  override def queries: List[ServerQueryHandler[?, AuthContext, CommandPorts, ?, ?, ?]] =
    List(ThreadDigestHandler)

  override def liveQueries: List[LiveQueryHandler[?, AuthContext, ?, ?, ?]] =
    List(PendingAppointmentCountHandler)

  override def effectHandlers: List[marcel.effects.EffectHandler[?, Ports, ?, ?]] =
    List(ChatDigestHandler, new OrderConfirmationEmailHandler)

  override val readPolicy: ReadPolicy.Aux[Schema, AuthContext] = SnippetReadPolicy

  override val writePolicy: WriteRules[Schema, AuthContext] =
    WriteRules.unguarded[Schema, AuthContext]

  override val invariants: InvariantSet = InvariantSet.empty

/** Fail-closed and empty: no snippet asserts on a read verdict, only that one typechecks. */
object SnippetReadPolicy extends ReadPolicy[Schema]:
  type AuthContext = Unit
  def buildAuthContext(actor: Option[User])(using db: TypedDb[Schema]): Unit = ()
  def rules: ReadRules[Schema, Unit] = ReadRules.unsafePartial[Schema, Unit]()

/** The app's fakes, in TEST scope (mirror `test/AppPorts.scala`). Unannotated on purpose: the
  * inferred type is what carries which fake stands in for which port.
  */
object AppPorts:
  val fakes = marcel.effects.PortFakes.forApp(AppMain.ports).withPort[ChatLlm](FakeChatLlm)

/** One type parameter instead of five, for reusable scenario fragments (mirror
  * `test/AppScenario.scala`).
  */
type AppScenario[Values] =
  marcel.simulator.Scenario[Schema, CommandPorts, Ports, AppPorts.fakes.Fakes, Values]

// --- Per-app Handler aliases (mirror jvm/Handlers.scala) ---

abstract class Handler[A, P](s: CommandSpec[Schema, AuthContext, A, P])(using MarcelValidator[A])
    extends CommandHandler[Schema, AuthContext, CommandPorts, A, P](s)

abstract class PureHandler[A](s: CommandSpec[Schema, AuthContext, A, Any])(using MarcelValidator[A])
    extends marcel.handlers.PureHandler[Schema, AuthContext, A](s)

abstract class ServerQuery[A, P, R](s: QuerySpec[Schema, AuthContext, A, P, R])(using
    MarcelValidator[A]
) extends marcel.handlers.ServerQueryHandler[Schema, AuthContext, CommandPorts, A, P, R](s)

// Keep `ResultShape[Result]` here: resolved while abstract, it loses `Unit`.
abstract class CapturedAsyncHandler[E <: EffectRequested[Err], Err, Result](using
    EffectRequestedMeta[E],
    ResultShape[Result]
) extends marcel.effects.CapturedEffectHandler[Schema, Ports, E, Err, Result]

abstract class MaterializedAsyncHandler[E <: EffectRequested[Err], Err, Prepared, Result](using
    EffectRequestedMeta[E],
    ResultShape[Result]
) extends marcel.effects.MaterializedEffectHandler[Schema, Ports, E, Err, Prepared, Result]

abstract class AppWebhook(webhookName: String)
    extends marcel.webhooks.WebhookHandler[Schema, CommandPorts](webhookName)

abstract class CapturedJobHandler[J <: JobRequested, Result](using JobRequestedMeta[J])
    extends marcel.jobs.CapturedJobHandler[Schema, Ports, J, Result]

abstract class MaterializedJobHandler[J <: JobRequested, Prepared, Result](using
    JobRequestedMeta[J]
) extends marcel.jobs.MaterializedJobHandler[Schema, Ports, J, Prepared, Result]

abstract class LatestJobHandler[J <: JobRequested, Prepared, Result](using JobRequestedMeta[J])
    extends marcel.jobs.LatestJobHandler[Schema, Ports, J, Prepared, Result]

abstract class DomainEventHandler[E <: AppEvent](key: String)(using AppEventMeta[E])
    extends marcel.events.EventHandler[Schema, Ports, E](key)

enum TemperatureComparison:
  case Above, Below

// --- App copy manifest (mirror shared/Copy.scala) ---

object Copy:
  val assistantCouldNotAnswer =
    copy("The assistant could not answer right now. Please try again.")

  val assistantNotConnected =
    copy("The assistant isn't connected yet. Ask an admin to check its API key.")

  val assistantRefusedRequest =
    copy("The assistant refused this request (code {code}). Contact support with this code.")

  val assistantDeclinedRequest =
    copy("The assistant declined this request. Try rephrasing it.")

  val assistantAnswerTooLong =
    copy("The assistant's answer was too long. Ask for less at once.")

  val taskChanged = copy("Someone else changed this task. Check it and save again.")
  val threadChanged = copy("Someone else changed this thread. Check it and save again.")

  val noStudyTopics = copy("Add a topic before generating exercises.")

  val orderConfirmed = copy("Order confirmed")

  val helloName = copy("Hello {name}")

  val orderConfirmedBody = copy("Your order {number} is confirmed.")

  val orderShipped = copy("Your order shipped")

  val orderIsOnItsWay = copy("Hi {name}, order {number} is on its way.")

  val shippingApiError = copy("The shipping rate service failed.")

  val unknownZip = copy("We don't ship to that ZIP code. Check it and try again.")

  val shippingNotConfigured =
    copy("Shipping rates aren't connected yet. Ask an admin to connect the shipping service.")

  val shippingRefused =
    copy("The shipping service refused this request (code {code}). Contact support with this code.")

  val fileUnreadable = copy("The file could not be read.")

  val temperatureAlertAboveLimit =
    copy("Temperature alert for {city}: {temperature}, above the limit of {limit}.")

  val temperatureAlertBelowLimit =
    copy("Temperature alert for {city}: {temperature}, below the limit of {limit}.")

  given chatRole: EnumCopy[ChatRole] = enumCopy[ChatRole]

  given taskStatus: EnumCopy[TaskStatus] = enumCopy[TaskStatus]

  given ticketStatus: EnumCopy[TicketStatus] = enumCopy[TicketStatus]

  given appointmentStatus: EnumCopy[AppointmentStatus] = enumCopy[AppointmentStatus]

  given paymentStatus: EnumCopy[PaymentStatus] = enumCopy[PaymentStatus]

  val couldNotFindChecklist = copy("We could not find that checklist.")

  val expenseRepeated = copy("This expense is already saved.")
  val checklistAlreadyCompleted = copy("This checklist is already completed.")

  val tooManyVouchers = copy(
    "Too many unexpired vouchers. The limit is {limit} per person, and this would make {count}."
  )

  val tableIsFull = copy("This table seats {capacity} and would have {guests} confirmed guests.")

  val sprintAlreadyActive = copy("This project already has an active sprint.")

  val notEnoughStock = copy("Only {stock} in stock, and {needed} would be needed.")

  val roomAlreadyBooked = copy("This room is already booked for that time.")

  val partyDoesNotFitRoom = copy("The party does not fit in this room.")

  given presenceStatus: EnumCopy[PresenceStatus] = enumCopy[PresenceStatus]

  val appointmentNotOver = copy("The appointment has not ended yet.")

  val canOnlyEditOwnArticles = copy("You can only edit your own articles.")

  val couldNotFindPerson = copy("We could not find that person.")

  given expenseStatus: EnumCopy[ExpenseStatus] = enumCopy[ExpenseStatus]

  val profileNotFound = copy("Your profile could not be found.")

  val searchUnavailable = copy("Search is unavailable right now. Try again in a moment.")

  val slotTaken = copy("That time is already taken.")

  val slotTakenAt = copy("{time} is already taken.")

  val shopClosed = copy("The shop is closed.")

  val projectNameRequired = copy("Give the project a name.")

  // Mirrors the i18n skill's manifest.
  val bookingCount = plural(one = "{n} booking", other = "{n} bookings")

  val openAction = copy("Open", context = "verb")

  given reservationStatus: EnumCopy[ReservationStatus] = enumCopy[ReservationStatus]

  given appScope: EnumCopy[AppAccess.AppScope] = enumCopy[AppAccess.AppScope]

  val reviewMonth =
    copy("Review: {period}", "period" -> param[YearMonth](DateFormat.MonthYear))

  val subjectReview = copy(
    "Review {subject} in {period}",
    "subject" -> param[String],
    "period" -> param[YearMonth](DateFormat.MonthYear)
  )

  val definitions = CopyCatalog.complete[Schema](
    assistantCouldNotAnswer,
    assistantNotConnected,
    assistantRefusedRequest,
    assistantDeclinedRequest,
    assistantAnswerTooLong,
    taskChanged,
    threadChanged,
    noStudyTopics,
    orderConfirmed,
    helloName,
    orderConfirmedBody,
    orderShipped,
    orderIsOnItsWay,
    shippingApiError,
    unknownZip,
    shippingNotConfigured,
    shippingRefused,
    fileUnreadable,
    temperatureAlertAboveLimit,
    temperatureAlertBelowLimit,
    chatRole,
    taskStatus,
    ticketStatus,
    appointmentStatus,
    paymentStatus,
    couldNotFindChecklist,
    expenseRepeated,
    checklistAlreadyCompleted,
    tooManyVouchers,
    tableIsFull,
    sprintAlreadyActive,
    notEnoughStock,
    roomAlreadyBooked,
    partyDoesNotFitRoom,
    presenceStatus,
    appointmentNotOver,
    canOnlyEditOwnArticles,
    couldNotFindPerson,
    expenseStatus,
    profileNotFound,
    searchUnavailable,
    slotTaken,
    slotTakenAt,
    shopClosed,
    projectNameRequired,
    bookingCount,
    openAction,
    reservationStatus,
    reviewMonth,
    subjectReview,
    appScope
  )

// --- App error catalog (mirror shared/Errors.scala) ---

object Errors:
  def llmUnavailable(detail: String): OperationError =
    OperationError.Form(
      "LLM_UNAVAILABLE",
      Message(Copy.assistantCouldNotAnswer),
      detail = Some(detail)
    )

  val llmNotConfigured: OperationError =
    OperationError.Form("LLM_NOT_CONFIGURED", Copy.assistantNotConnected)

  def llmRefused(code: String): OperationError =
    OperationError.Form("LLM_REFUSED", Message(Copy.assistantRefusedRequest, "code" -> code))

  val llmDeclined: OperationError =
    OperationError.Form("LLM_DECLINED", Copy.assistantDeclinedRequest)

  val llmAnswerTooLong: OperationError =
    OperationError.Form("LLM_ANSWER_TOO_LONG", Copy.assistantAnswerTooLong)

  val noStudyTopics: OperationError =
    OperationError.Form("NO_STUDY_TOPICS", Copy.noStudyTopics)

  def shippingApiError(detail: String): OperationError =
    OperationError.Form("SHIPPING_API_ERROR", Message(Copy.shippingApiError), Some(detail))

  val unknownZip: OperationError = OperationError.Form("UNKNOWN_ZIP", Copy.unknownZip)

  val shippingNotConfigured: OperationError =
    OperationError.Form("SHIPPING_NOT_CONFIGURED", Copy.shippingNotConfigured)

  def shippingRefused(code: String): OperationError =
    OperationError.Form("SHIPPING_REFUSED", Message(Copy.shippingRefused, "code" -> code))

  val fileUnreadable: OperationError =
    OperationError.Form("FILE_UNREADABLE", Copy.fileUnreadable)

  val appointmentNotOver: OperationError =
    OperationError.Form("APPOINTMENT_NOT_OVER", Copy.appointmentNotOver)

// --- Effects ---

case class Shop(id: RefTo[Shop], createdAt: Instant, updatedAt: Instant, name: String)
    extends Entity[Shop] derives MarcelCodec, MarcelEntity

object Shop extends MarcelEntityCompanion[Shop]

case class NewShop(name: String) derives MarcelCodec

case class OpenShopCommand(name: String) derives MarcelCodec

object OpenShopCommand extends Authed[OpenShopCommand]:
  def access = AccessRule.authenticated[Schema, OpenShopCommand]
  def validate(args: OpenShopCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: OpenShopCommand, db: Db) = List(Shop.create(NewShop(args.name)).draft)

enum PaymentStatus derives EnumCodec:
  case Pending, Charging, Paid, Declined, BelowMinimum, Failed, NeedsReview

case class Payment(
    id: RefTo[Payment],
    createdAt: Instant,
    updatedAt: Instant,
    amountCents: MoneyCents["USD"],
    receiptTo: Email,
    status: PaymentStatus,
    charge: Option[RecordedCharge] = None
) extends Entity[Payment] derives MarcelCodec, MarcelEntity

case class RecordedCharge(reference: String, charge: ProviderCharge) derives MarcelCodec

object Payment extends MarcelEntityCompanion[Payment]

case class CheckoutPaymentCommand(paymentId: RefTo[Payment]) derives MarcelCodec

object CheckoutPaymentCommand extends Authed[CheckoutPaymentCommand]:
  def access = AccessRule.authenticated[Schema, CheckoutPaymentCommand]
  def validate(args: CheckoutPaymentCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: CheckoutPaymentCommand, db: Db) = Nil

case class ChargePaymentRequested(
    payment: RefTo[Payment],
    amountCents: MoneyCents["USD"],
    receiptTo: Email
) extends EffectRequested[PaymentError] derives MarcelCodec

given EffectRequestedMeta[ChargePaymentRequested] =
  EffectRequested.captured[ChargePaymentRequested](EffectDeliveryMode.ProviderIdempotent)

case class ReceiptEmailRequested(
    payment: RefTo[Payment],
    to: Email,
    amountCents: MoneyCents["USD"]
) extends EffectRequested[EmailError] derives MarcelCodec

given EffectRequestedMeta[ReceiptEmailRequested] =
  EffectRequested.captured[ReceiptEmailRequested](EffectDeliveryMode.ProviderIdempotent)

case class PaymentWebhookRequested(payment: RefTo[Payment]) extends EffectRequested[Nothing]
    derives MarcelCodec

given EffectRequestedMeta[PaymentWebhookRequested] =
  EffectRequested.captured[PaymentWebhookRequested](EffectDeliveryMode.ProviderIdempotent)

// --- Evolving entity shapes ---

enum Seniority derives EnumCodec:
  case Junior, Senior

case class Employee(
    id: RefTo[Employee],
    createdAt: Instant,
    updatedAt: Instant,
    displayName: String,
    email: String,
    phone: Option[String],
    level: Int
) extends Entity[Employee] derives MarcelCodec, MarcelEntity

case class Workspace(id: RefTo[Workspace], createdAt: Instant, updatedAt: Instant, name: String)
    extends Entity[Workspace] derives MarcelCodec, MarcelEntity

case class Post(id: RefTo[Post], createdAt: Instant, updatedAt: Instant, title: String)
    extends Entity[Post] derives MarcelCodec, MarcelEntity:
  def comments(using db: Db): List[Comment] = db.comments.referencing(_.postId, this.id)

object Post extends MarcelEntityCompanion[Post]

case class NewPost(title: String) derives MarcelCodec

case class Comment(
    id: RefTo[Comment],
    createdAt: Instant,
    updatedAt: Instant,
    postId: RefTo[Post],
    body: String
) extends Entity[Comment] derives MarcelCodec, MarcelEntity:
  def post(using db: Db): Option[Post] = postId.resolve

case class DemoOrder(
    id: RefTo[DemoOrder],
    createdAt: Instant,
    updatedAt: Instant,
    placedAt: Instant,
    reference: String
) extends Entity[DemoOrder] derives MarcelCodec, MarcelEntity

object DemoOrder extends MarcelEntityCompanion[DemoOrder]

case class NewDemoOrder(placedAt: Instant, reference: String) derives MarcelCodec

// --- Aggregates, slices and invariants ---

case class ChecklistItem(
    id: RefTo[ChecklistItem],
    createdAt: Instant,
    updatedAt: Instant,
    checklistId: RefTo[Checklist],
    title: String,
    isDone: Boolean
) extends Entity[ChecklistItem] derives MarcelCodec, MarcelEntity:
  def checklist(using db: Db): Option[Checklist] = checklistId.resolve

object ChecklistItem extends MarcelEntityCompanion[ChecklistItem]

case class CheckOffItemCommand(itemId: RefTo[ChecklistItem]) derives MarcelCodec

object CheckOffItemCommand extends Authed[CheckOffItemCommand]:
  def access = AccessRule.authenticated[Schema, CheckOffItemCommand]
  def validate(args: CheckOffItemCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: CheckOffItemCommand, db: Db) = Nil

case class Channel(id: RefTo[Channel], createdAt: Instant, updatedAt: Instant, name: String)
    extends Entity[Channel] derives MarcelCodec, MarcelEntity:
  def channelPosts(using db: Db): List[ChannelPost] =
    db.channelPosts.all.filter(_.channelId == id)

object Channel extends MarcelEntityCompanion[Channel]

case class HeartbeatCommand(x: Option[Int], y: Option[Int]) derives MarcelCodec

object HeartbeatCommand extends Authed[HeartbeatCommand]:
  def access = AccessRule.authenticated[Schema, HeartbeatCommand]
  def validate(args: HeartbeatCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: HeartbeatCommand, db: Db) = Nil

case class DigestSubscription(
    id: RefTo[DigestSubscription],
    createdAt: Instant,
    updatedAt: Instant,
    email: Email
) extends Entity[DigestSubscription] derives MarcelCodec, MarcelEntity

object DigestSubscription extends MarcelEntityCompanion[DigestSubscription]

case class NewDigestSubscription(email: Email) derives MarcelCodec

case class SendDigestRequested(subscriptionId: RefTo[DigestSubscription]) extends AppEvent
    derives MarcelCodec
given AppEventMeta[SendDigestRequested] = AppEvent.derived[SendDigestRequested]

// Not in Schema: no snippet reads these through db.

case class Wedding(id: RefTo[Wedding], createdAt: Instant, updatedAt: Instant, name: String)
    extends Entity[Wedding] derives MarcelCodec, MarcelEntity

case class Table(
    id: RefTo[Table],
    createdAt: Instant,
    updatedAt: Instant,
    weddingId: RefTo[Wedding],
    capacity: Int
) extends Entity[Table] derives MarcelCodec, MarcelEntity:
  def wedding(using db: Db): Option[Wedding] = weddingId.resolve

enum Rsvp derives EnumCodec:
  case Pending, Confirmed, Declined

case class Guest(
    id: RefTo[Guest],
    createdAt: Instant,
    updatedAt: Instant,
    weddingId: RefTo[Wedding],
    tableId: Option[RefTo[Table]],
    rsvp: Rsvp
) extends Entity[Guest] derives MarcelCodec, MarcelEntity:
  def wedding(using db: Db): Option[Wedding] = weddingId.resolve
  def table(using db: Db): Option[Table] = tableId.resolve

enum SprintStatus derives EnumCodec:
  case Planned, Active, Closed

case class Sprint(
    id: RefTo[Sprint],
    createdAt: Instant,
    updatedAt: Instant,
    projectId: RefTo[Project],
    status: SprintStatus
) extends Entity[Sprint] derives MarcelCodec, MarcelEntity:
  def project(using db: Db): Option[Project] = projectId.resolve

object Sprint extends MarcelEntityCompanion[Sprint]

case class NewSprint(projectId: RefTo[Project], status: SprintStatus) derives MarcelCodec

case class StockItem(id: RefTo[StockItem], createdAt: Instant, updatedAt: Instant, stock: Long)
    extends Entity[StockItem] derives MarcelCodec, MarcelEntity

case class Allocation(
    id: RefTo[Allocation],
    createdAt: Instant,
    updatedAt: Instant,
    itemId: RefTo[StockItem],
    qty: Long
) extends Entity[Allocation] derives MarcelCodec, MarcelEntity:
  def item(using db: Db): Option[StockItem] = itemId.resolve

case class Room(id: RefTo[Room], createdAt: Instant, updatedAt: Instant, seats: Int)
    extends Entity[Room] derives MarcelCodec, MarcelEntity

case class RoomBooking(
    id: RefTo[RoomBooking],
    createdAt: Instant,
    updatedAt: Instant,
    roomId: RefTo[Room],
    period: DateTimeInterval,
    partySize: Int
) extends Entity[RoomBooking] derives MarcelCodec, MarcelEntity:
  def room(using db: Db): Option[Room] = roomId.resolve

// --- Auth, events and workflows ---

object AppAccess:
  import Copy.given

  enum AppScope extends MarcelScope derives ScopeRegistry:
    case ManageProjects, ManageMembers, Approver, Accountant

  def sameActor[T](userOf: T => RefTo[User]): AccessRule[Schema, Any, T, User] =
    AccessRule.sameUser[Schema, T](userOf)

case class Report(
    id: RefTo[Report],
    createdAt: Instant,
    updatedAt: Instant,
    title: String,
    generatedAt: Option[Instant]
) extends Entity[Report] derives MarcelCodec, MarcelEntity

object Report extends MarcelEntityCompanion[Report]

case class GenerateDailyReportRequested() extends AppEvent derives MarcelCodec
given AppEventMeta[GenerateDailyReportRequested] = AppEvent.derived[GenerateDailyReportRequested]

case class ReapStaleReportsRequested() extends AppEvent derives MarcelCodec
given AppEventMeta[ReapStaleReportsRequested] = AppEvent.derived[ReapStaleReportsRequested]

case class Giveaway(
    id: RefTo[Giveaway],
    createdAt: Instant,
    updatedAt: Instant,
    title: String,
    closesAt: Instant,
    tiebreakerSeed: Long
) extends Entity[Giveaway] derives MarcelCodec, MarcelEntity

object Giveaway extends MarcelEntityCompanion[Giveaway]

case class NewGiveaway(title: String, closesAt: Instant, tiebreakerSeed: Long) derives MarcelCodec

case class OpenGiveawayCommand(title: String) derives MarcelCodec

object OpenGiveawayCommand extends Authed[OpenGiveawayCommand]:
  def access = AccessRule.authenticated[Schema, OpenGiveawayCommand]
  def validate(args: OpenGiveawayCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: OpenGiveawayCommand, db: Db) = Nil

object AppointmentRules:
  def hasEnded(appointment: Appointment, now: Instant): Boolean = !now.isBefore(appointment.startAt)

case class ExpenseApprovedEmailRequested(expenseId: RefTo[Expense])
    extends EffectRequested[EmailError] derives MarcelCodec
given EffectRequestedMeta[ExpenseApprovedEmailRequested] =
  EffectRequested.captured[ExpenseApprovedEmailRequested](EffectDeliveryMode.ProviderIdempotent)

case class ChargeExpenseRequested(expenseId: RefTo[Expense], amountCents: MoneyCents["USD"])
    extends EffectRequested[PaymentError] derives MarcelCodec
given EffectRequestedMeta[ChargeExpenseRequested] =
  EffectRequested.captured[ChargeExpenseRequested](EffectDeliveryMode.AtMostOnce)

case class ExpenseChargeFailed(expenseId: RefTo[Expense], reason: String) extends AppEvent
    derives MarcelCodec
given AppEventMeta[ExpenseChargeFailed] = AppEvent.derived[ExpenseChargeFailed]

case class ExpenseChargeRefused(expenseId: RefTo[Expense], error: PaymentError) extends AppEvent
    derives MarcelCodec
given AppEventMeta[ExpenseChargeRefused] = AppEvent.derived[ExpenseChargeRefused]

case class ExpenseChargeNeedsReview(expenseId: RefTo[Expense], reason: String) extends AppEvent
    derives MarcelCodec
given AppEventMeta[ExpenseChargeNeedsReview] = AppEvent.derived[ExpenseChargeNeedsReview]

enum PaymentError derives MarcelCodec:
  case CardDeclined
  case AmountTooSmall
  case Other(code: String)

case class ChargeId(value: String) derives MarcelCodec

enum ChargeState derives MarcelCodec:
  case Paid
  case Declined(error: PaymentError)
  case Pending

case class ProviderCharge(id: ChargeId, state: ChargeState) derives MarcelCodec

trait Payments:
  def charge_!(amount: MoneyCents["USD"])(using
      NonIdempotentWriteEffect
  ): Either[PortFailure[PaymentError], ChargeId]
  def charge_!(amount: MoneyCents["USD"], reference: String)(using
      NonIdempotentWriteEffect
  ): Either[PortFailure[PaymentError], ChargeId]
  def findCharge_!(reference: String)(using
      ReadEffect
  ): Either[PortFailure[PaymentError], Option[ProviderCharge]]

object FakePayments extends Payments:
  def charge_!(amount: MoneyCents["USD"])(using NonIdempotentWriteEffect) =
    Right(ChargeId("ch_fake"))
  def charge_!(amount: MoneyCents["USD"], reference: String)(using NonIdempotentWriteEffect) =
    Right(ChargeId("ch_fake"))
  def findCharge_!(reference: String)(using ReadEffect) = Right(None)

// Stands in for a payments field the fixture Ports lacks.
extension (ports: Ports) def payments: Payments = FakePayments

case class Article(
    id: RefTo[Article],
    createdAt: Instant,
    updatedAt: Instant,
    authorId: RefTo[User],
    title: String
) extends Entity[Article] derives MarcelCodec, MarcelEntity:
  def author(using db: Db): Option[User] = authorId.resolve

object Article extends MarcelEntityCompanion[Article]

case class ArticleTitle(title: String) extends PatchShape[Article] derives PatchSchema

case class UpdateArticleCommand(article: Patch[ArticleTitle]) derives MarcelCodec

object UpdateArticleCommand extends Authed[UpdateArticleCommand]:
  def access = AccessRule.authenticated[Schema, UpdateArticleCommand]
  override def whenDataChangedSinceSeen(conflict: Conflict[UpdateArticleCommand]) = Overwrite
  def validate(args: UpdateArticleCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: UpdateArticleCommand, db: Db) = List(
    EventDraft.updateEntity(args.article)
  )

case class BillingInvoice(
    id: RefTo[BillingInvoice],
    createdAt: Instant,
    updatedAt: Instant,
    stripeInvoiceId: String,
    isPaid: Boolean
) extends Entity[BillingInvoice] derives MarcelCodec, MarcelEntity

object BillingInvoice extends MarcelEntityCompanion[BillingInvoice]

case class WhatsAppMessageReceived(payload: Json) extends AppEvent derives MarcelCodec
given AppEventMeta[WhatsAppMessageReceived] = AppEvent.derived[WhatsAppMessageReceived]

case class PaymentEventReceived(payload: Json) extends AppEvent derives MarcelCodec
given AppEventMeta[PaymentEventReceived] = AppEvent.derived[PaymentEventReceived]

// --- Tests and pages ---

case class Profile(
    id: RefTo[Profile],
    createdAt: Instant,
    updatedAt: Instant,
    ownerId: RefTo[User],
    avatar: Option[StoredFileRef]
) extends Entity[Profile] derives MarcelCodec, MarcelEntity:
  def owner(using db: Db): Option[User] = ownerId.resolve

object Profile extends MarcelEntityCompanion[Profile]

case class SetAvatarCommand(picture: FileContent) derives MarcelCodec

object SetAvatarCommand extends Authed[SetAvatarCommand]:
  def access = AccessRule.authenticated[Schema, SetAvatarCommand]
  def validate(args: SetAvatarCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: SetAvatarCommand, db: Db) = Nil

case class CatalogRow(name: String, price: MoneyCents["USD"])

trait ProductCatalog:
  def search_!(term: NonEmptyString)(using
      ReadEffect
  ): Either[PortFailure[Nothing], List[CatalogRow]]

class ProductCatalogLive extends ProductCatalog derives Effect:
  def search_!(term: NonEmptyString)(using
      ReadEffect
  ): Either[PortFailure[Nothing], List[CatalogRow]] =
    Right(Nil)

object ProductCatalogLive extends ProductCatalogLive

object RuleErrors:
  inline val SlotTaken = "SLOT_TAKEN"
  inline val ShopClosed = "SHOP_CLOSED"
  inline val ChecklistCompleted = "CHECKLIST_COMPLETED"
  inline val TooManyVouchers = "TOO_MANY_VOUCHERS"
  inline val BudgetBlocked = "BUDGET_BLOCKED"

enum ReservationStatus derives EnumCodec:
  case Confirmed, Cancelled

case class Reservation(
    id: RefTo[Reservation],
    createdAt: Instant,
    updatedAt: Instant,
    confirmationCode: String,
    status: ReservationStatus
) extends Entity[Reservation] derives MarcelCodec, MarcelEntity

object Reservation extends MarcelEntityCompanion[Reservation]

case class MakeReservationCommand(service: String) derives MarcelCodec

object MakeReservationCommand extends Authed[MakeReservationCommand]:
  def access = AccessRule.authenticated[Schema, MakeReservationCommand]
  def validate(args: MakeReservationCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: MakeReservationCommand, db: Db) = Nil

case class CancelReservationCommand(reservationId: RefTo[Reservation], confirmationCode: String)
    derives MarcelCodec

object CancelReservationCommand extends Authed[CancelReservationCommand]:
  def access = AccessRule.authenticated[Schema, CancelReservationCommand]
  def validate(args: CancelReservationCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: CancelReservationCommand, db: Db) = Nil

case class RequestChatDigestCommand(threadId: RefTo[ChatThread], to: Email) derives MarcelCodec

object RequestChatDigestCommand extends Authed[RequestChatDigestCommand]:
  def access = AccessRule.authenticated[Schema, RequestChatDigestCommand]
  def validate(args: RequestChatDigestCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: RequestChatDigestCommand, db: Db) = Nil
