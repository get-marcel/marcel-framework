package marcel.cli.contract

import cats.data.{NonEmptyList, NonEmptySet}
import io.circe.Decoder
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.cli.contract.load.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import munit.Assertions.fail
import munit.Location

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

/** Contracts that go through the loader, and workspaces that hold them. */
object ContractFixtures:

  val canonicalSchemaPath: Path =
    Path.of("framework/contract/app-contract.schema.json").toAbsolutePath

  private def loadedFromJson(raw: String): Either[ContractRejected, LoadedContract] =
    ContractLoader.fromJson(raw, canonicalSchemaPath)

  private def rendered(issues: Iterable[Diagnostic]): String =
    issues.map(issue => s"${issue.code.wireName} at ${issue.path}: ${issue.message}").mkString("\n")

  /** The contract the loader builds; a rejection fails the test. */
  def loadedContract(document: ContractDocument)(using Location): Contract =
    loadedFromJson(json(document)).fold(
      rejected => fail(s"the loader rejects the contract:\n${rendered(rejected.report.issues)}"),
      _.contract
    )

  /** Reference and semantic issues after every phase, warnings included. */
  def issuesOf(document: ContractDocument)(using Location): List[Diagnostic] =
    loadedFromJson(json(document)) match
      case Left(ContractRejected.Unreadable(issues)) =>
        fail(s"the document is off-schema or undecodable:\n${rendered(issues.toList)}")
      case Left(ContractRejected.Invalid(_, issues)) => issues.toList
      case Right(loadedContract) => loadedContract.warnings

  def findingsOf(document: ContractDocument)(using Location): List[(DiagnosticCode, String)] =
    issuesOf(document).map(issue => issue.code -> issue.path)

  def unreadableIssuesOf(document: ContractDocument)(using Location): NonEmptyList[Diagnostic] =
    loadedFromJson(json(document)) match
      case Left(ContractRejected.Unreadable(issues)) => issues
      case Left(ContractRejected.Invalid(_, issues)) =>
        fail(s"the loader reads the document but rejects it:\n${rendered(issues.toList)}")
      case Right(_) => fail("the loader accepts the document")

  def resolvedOnlyContract(document: ContractDocument)(using Location): Contract =
    Contract(resolvedReferences(document))

  def resolvedReferences(document: ContractDocument)(using Location): ContractReferences =
    ContractReferences
      .resolve(document)
      .fold(
        issues => fail(s"the contract does not resolve:\n${rendered(issues.toList)}"),
        identity
      )

  lazy val emptyContract: Contract = loadedContract(ContractDocument.Empty)

  private final case class ProseSample(text: String) derives Decoder

  private final case class ProseSamples(blank: List[ProseSample], nonBlank: List[ProseSample])
      derives Decoder

  private val proseSamplesPath: Path =
    Path.of("marcel-cli/test/fixtures/blank-prose.json").toAbsolutePath

  private lazy val proseSamples: ProseSamples =
    decode[ProseSamples](Files.readString(proseSamplesPath, StandardCharsets.UTF_8)).fold(
      error => throw IllegalStateException(s"$proseSamplesPath does not decode: $error"),
      identity
    )

  /** Prose made only of Unicode separators, controls and format characters. */
  lazy val blankProse: List[String] = proseSamples.blank.map(_.text)

  /** Prose with a character outside separators, controls and formats. */
  lazy val nonBlankProse: List[String] = proseSamples.nonBlank.map(_.text)

  def appHeader(title: String, description: String, identity: IdentityMode): AppHeader =
    AppHeader(NonBlankText.unsafe(title), NonBlankText.unsafe(description), identity)

  private val testHeader: AppHeader =
    appHeader("Test app", "A contract under test.", IdentityMode.LoggedIn)

  val inviteOnlyPolicy: AccessPolicyDeclaration =
    AccessPolicyDeclaration(EntryPolicyDeclaration.InviteOnly, Nil, Nil)

  /** An initialized document that declares nothing yet, for a spec to fill. */
  val initializedDocument: ContractDocument = initializedWithIdentity(IdentityMode.LoggedIn)

  /** `initializedDocument` under another identity mode. */
  def initializedWithIdentity(identity: IdentityMode): ContractDocument =
    ContractDocument.Empty.copy(
      header = Some(testHeader.copy(identity = identity)),
      accessPolicy = Some(inviteOnlyPolicy)
    )

  /** A whitespace first entity title, which only semantic rules refuse. */
  def blankEntityTitled(document: ContractDocument)(using Location): ContractDocument =
    document.model.entities match
      case first :: rest =>
        document.copy(model = document.model.copy(entities = first.copy(title = " ") :: rest))
      case Nil => fail("the document has no entity to blank")

  private def lifecycleEnum(id: String, ref: String, stateIds: NonEmptyList[String]): ContractEnum =
    ContractEnum(
      id,
      ref,
      ref,
      s"Where a $ref stands.",
      stateIds.map(stateId =>
        EnumValue(stateId, stateId, ScalaIdentifierFixture.pascal(stateId), s"$stateId.")
      )
    )

  private val appointmentStatus =
    lifecycleEnum(
      "appointment-status",
      "AppointmentStatus",
      NonEmptyList.of("confirmed", "cancelled", "no-show")
    )
  private val invoiceStatus =
    lifecycleEnum(
      "invoice-status",
      "InvoiceStatus",
      NonEmptyList.of("open", "cancelled", "settled")
    )

  private def lifecycleEntity(
      id: String,
      ref: String,
      status: ContractEnum,
      initial: String,
      transitions: List[Transition]
  ): Entity =
    Entity(
      id,
      ref,
      ref,
      s"A $ref.",
      List(Field("status", "Status", ValueShape.EnumRef(status.id))),
      lifecycle = Some(Lifecycle("status", status.id, initial, transitions)),
      recordKind = RecordKind.LifecycleRecord,
      visibility = Visibility.Authenticated
    )

  private val appointment = lifecycleEntity(
    "appointment",
    "Appointment",
    appointmentStatus,
    "confirmed",
    List(
      Transition("cancel", NonEmptyList.of("confirmed"), "cancelled", "AppointmentCancelCommand"),
      Transition(
        "mark-no-show",
        NonEmptyList.of("confirmed"),
        "no-show",
        "AppointmentMarkNoShowCommand"
      )
    )
  )

  private val invoice = lifecycleEntity(
    "invoice",
    "Invoice",
    invoiceStatus,
    "open",
    List(
      Transition("void", NonEmptyList.of("open"), "cancelled", "InvoiceVoidCommand"),
      Transition("settle", NonEmptyList.of("open"), "settled", "InvoiceSettleCommand")
    )
  )

  private def command(
      id: String,
      ref: String,
      access: Access,
      effects: NonEmptyList[Effect]
  ): UseCase.Command =
    UseCase.Command(
      id,
      id,
      ref,
      description = Some(s"Runs $id."),
      args = List(Field("appointmentId", "Appointment", ValueShape.Reference("appointment"))),
      access = access,
      effects = effects
    )

  private def cancelling(id: String, ref: String, access: Access): UseCase.Command =
    command(id, ref, access, NonEmptyList.of(Effect.Transition("appointment", "cancel")))

  val clientCancel: UseCase.Command =
    cancelling("client-cancel", "ClientCancelCommand", Access.Authenticated)

  private val admin = Access.Scoped(NonEmptyList.of("admin"))

  /** Two edges of one command, and a create that drives no edge. */
  private val closeOut = command(
    "close-out",
    "CloseOutCommand",
    admin,
    NonEmptyList.of(
      Effect.Transition("appointment", "mark-no-show"),
      Effect.Transition("invoice", "settle")
    )
  )
  private val openInvoice =
    command("open-invoice", "OpenInvoiceCommand", admin, NonEmptyList.of(Effect.Create("invoice")))

  private val cancelWindow = Rule(
    "cancel-window",
    "Cancel in time",
    None,
    List("client-cancel"),
    RuleSeverity.Blocking,
    Enforcement.Validation("TOO_LATE")
  )

  val valid: ContractDocument = initializedDocument.copy(
    header =
      Some(appHeader("Appointments", "Books and cancels appointments.", IdentityMode.LoggedIn)),
    model = ContractModel(
      List(appointment, invoice),
      List(appointmentStatus, invoiceStatus),
      List(Role("admin", "Admin", "admin", "Runs the schedule."))
    ),
    domains = List(
      Domain(
        "booking",
        None,
        None,
        List(
          cancelling("cancel-flow", "CancelFlowCommand", Access.Authenticated)
            .copy(subcases = List(clientCancel))
        ),
        List(cancelWindow),
        Nil
      ),
      Domain(
        "back-office",
        None,
        None,
        List(
          cancelling("staff-cancel", "StaffCancelCommand", admin),
          cancelling("batch-cancel", "BatchCancelCommand", admin),
          closeOut,
          openInvoice
        ),
        Nil,
        Nil
      )
    )
  )

  /** A transition effect on an entity the contract never declares. */
  val dangling: ContractDocument = valid.copy(domains =
    List(
      Domain(
        "booking",
        None,
        None,
        List(clientCancel.copy(effects = NonEmptyList.of(Effect.Transition("refund", "cancel")))),
        Nil,
        Nil
      )
    )
  )

  object BookingHours:
    val entity: Entity = Entity(
      id = "booking",
      title = "Booking",
      ref = "Booking",
      description = "A booking.",
      fields = List(Field("startsAt", "Starts at", ValueShape.DateTime)),
      visibility = Visibility.Authenticated
    )
    val rule: Rule = Rule(
      id = "booking-hours",
      title = "Booking is inside business hours",
      description = None,
      appliesTo = List("create-booking"),
      severity = RuleSeverity.Blocking,
      enforcement = NonEmptyList.of(
        Enforcement.Validation("OUTSIDE_BUSINESS_HOURS"),
        Enforcement.WriteConstraint(
          "OUTSIDE_BUSINESS_HOURS",
          "booking",
          NonEmptySet.of(ContractMutationVerb.Create, ContractMutationVerb.Update),
          List("startsAt")
        )
      )
    )
    val document: ContractDocument =
      val command = UseCase.Command(
        id = "create-booking",
        title = "Create booking",
        ref = "CreateBookingCommand",
        description = Some("Creates a booking."),
        effects = NonEmptyList.of(Effect.Create("booking")),
        rules = List("booking-hours")
      )
      initializedDocument.copy(
        model = ContractModel(entities = List(entity)),
        domains = List(Domain("booking", None, None, List(command), List(rule), Nil))
      )

  object AppointmentCancellation:
    val cancelAppointment: UseCase.Command = UseCase.Command(
      "cancel-appointment",
      "Cancel an appointment",
      "CancelAppointmentCommand",
      description = Some("Calls an appointment off."),
      args = List(Field("appointmentId", "Appointment", ValueShape.Reference("appointment"))),
      effects = NonEmptyList.one(Effect.Transition("appointment", "cancel"))
    )

    def rule(id: String, severity: RuleSeverity, enforcement: Enforcement): Rule =
      Rule(id, id, None, List(cancelAppointment.id), severity, enforcement)

    val appointmentStatus: ContractEnum = ContractEnum(
      "appointment-status",
      "Status",
      "AppointmentStatus",
      "Where an appointment stands.",
      NonEmptyList.of(
        EnumValue("booked", "Booked", "Booked", "Taken."),
        EnumValue("cancelled", "Cancelled", "Cancelled", "Called off.")
      )
    )

    val appointment: Entity = Entity(
      "appointment",
      "Appointment",
      "Appointment",
      "A booked slot.",
      List(
        Field("startAt", "Starts at", ValueShape.DateTime),
        Field("status", "Status", ValueShape.EnumRef(appointmentStatus.id))
      ),
      lifecycle = Some(
        Lifecycle(
          "status",
          appointmentStatus.id,
          "booked",
          List(
            Transition("cancel", NonEmptyList.of("booked"), "cancelled", "AppointmentCancelCommand")
          )
        )
      ),
      recordKind = RecordKind.LifecycleRecord,
      visibility = Visibility.Authenticated
    )

    def documentOf(rules: Rule*): ContractDocument =
      initializedDocument.copy(
        model = ContractModel(List(appointment), List(appointmentStatus)),
        domains = List(Domain("main", None, None, List(cancelAppointment), rules.toList, Nil))
      )

  object DerivedNameShapes:
    def field(name: String, shape: ValueShape, required: Boolean = true): Field =
      Field(name, name.capitalize, shape, required)

    val slot: ValueShape = ValueShape.ObjectOf(
      List(
        field("startAt", ValueShape.DateTime),
        field("professionalName", ValueShape.Text(minLength = Some(1)))
      )
    )

    def query(ref: String, result: ValueShape, args: List[Field] = Nil): UseCase.ExternalQuery =
      UseCase.ExternalQuery("some-query", "Some query", ref, args = args, result = result)

    def documentOf(entities: List[Entity], cases: List[UseCase]): ContractDocument =
      initializedDocument.copy(
        model = ContractModel(entities = entities),
        domains = List(Domain("main", None, None, cases, Nil, Nil))
      )

  def span(amount: Long, unit: TemporalUnit)(using Location): TemporalSpan =
    TemporalSpan.of(amount, unit).fold(error => fail(s"no span: $error"), identity)

  def currency(raw: String)(using Location): CurrencyCode =
    CurrencyCode.parse(raw).fold(message => fail(s"'$raw' is no currency: $message"), identity)

  /** The file as a TypeScript writer leaves it: nested nulls dropped, the header as encoded. */
  def json(document: ContractDocument): String =
    document.asJson.mapObject(_.mapValues(_.deepDropNullValues)).spaces2

  def workspaceWith(contractJson: Option[String], hasSchema: Boolean = true): WorkspaceLayout =
    val workspace = WorkspaceLayout(Files.createTempDirectory("marcel-contract-loader"))
    val studio = workspace.resolve(WorkspaceLayout.StudioDirectory)
    Files.createDirectories(studio)
    if hasSchema then
      Files.copy(
        canonicalSchemaPath,
        studio.resolve("app-contract.schema.json")
      )
    contractJson.foreach(raw =>
      Files.writeString(workspace.appContract, raw, StandardCharsets.UTF_8)
    )
    workspace

  def skeletonWorkspace(prefix: String): WorkspaceLayout =
    val root = WorkspaceLayout(Files.createTempDirectory(prefix))
    List(
      "shared/Entities.scala",
      "shared/Commands.scala",
      "shared/Access.scala",
      "shared/Invariants.scala",
      "jvm/Handlers.scala",
      "jvm/AppMain.scala"
    ).foreach { relative =>
      val target = root.resolve(relative)
      Files.createDirectories(target.getParent)
      Files.copy(Path.of("framework/.skeleton").resolve(relative), target)
    }
    root

private object ScalaIdentifierFixture:
  def pascal(kebab: String): String = kebab.split('-').map(_.capitalize).mkString
