package marcel.test

import java.nio.file.Files as JFiles
import java.time.Instant

import cats.effect.{IO, Resource}
import io.circe.{Encoder, Json}
import io.circe.syntax.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.{Clock, CommandPortRegistry}
import marcel.entity.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.server.*
import marcel.rules.*
import marcel.values.{Email, NonEmptyString, SensitiveValue}
import munit.CatsEffectSuite

import scala.compiletime.testing.{Error, typeCheckErrors}

class PerFieldPatchSpec extends CatsEffectSuite:
  import PerFieldPatchSpec.*

  private type App = Runtime[IO, Unit, Unit, Unit]

  private val taskRef = RefTo[Task]("t-1")

  private def runtime: Resource[IO, App] =
    Resource
      .eval(IO(JFiles.createTempDirectory("per-field-patch-").resolve("app.db")))
      .flatMap(path =>
        Runtime.create(
          RuntimeOptions[Unit, Unit, Unit](
            appPublicUrl = AppPublicUrl.forScenarios,
            commandPorts = CommandPortRegistry(()),
            readPolicy = ReadPolicy.denyAll,
            authContextEncoder = Encoder.encodeUnit,
            dbPath = path,
            entities = List(MarcelEntity.of[Task], MarcelEntity.of[Member]),
            ports = (),
            handlers = List(CreateTask, EditTask, DeleteTask, CreateMember, EditMember)
          )
        )
      )

  private def send[A: Encoder](
      rt: App,
      spec: CommandSpec[?, ?, A, ?],
      args: A,
      clientReqId: ClientReqId = ClientReqId.fresh()
  ): IO[List[Event]] =
    rt.invokeByName(spec.name, args.asJson, clientReqId = clientReqId)

  private def sendJson(
      rt: App,
      spec: CommandSpec[?, ?, ?, ?],
      args: Json
  ): IO[Either[Throwable, List[Event]]] =
    rt.invokeByName(spec.name, args, clientReqId = ClientReqId.fresh()).attempt

  private def createdRef(events: List[Event]): String =
    events.collectFirst { case created: Event.EntityCreated => created.ref.value }.get

  private def createTask(rt: App): IO[RefTo[Task]] =
    send(rt, CreateTaskCommand, CreateTaskCommand(title("T0"), Some("first"), dueAt))
      .map(events => RefTo[Task](createdRef(events)))

  private def taskOf(rt: App, ref: RefTo[Task]): IO[Task] =
    rt.currentDb.map(_.view[Task].find(ref).get)

  private def rejectionCodes(outcome: Either[Throwable, List[Event]]): List[String] =
    outcome match
      case Left(rejected: CommandRejectedError) => rejected.errors.map(OperationError.code)
      case other => fail(s"expected a rejection, got $other")

  private def errorText(errors: List[Error]): String =
    errors.map(_.message).mkString("\n")

  test("Patch.of starts untouched for the given row"):
    val patch = Patch.of[TaskDetails](taskRef)
    assert(patch.isEmpty)
    assertEquals(patch.ref, taskRef)
    assertEquals(patch.get(_.title), None)

  test("set records the field and get reads it back"):
    val patch = Patch.of[TaskDetails](taskRef).set(_.title, title("T1"))
    assert(!patch.isEmpty)
    assertEquals(patch.get(_.title), Some(title("T1")))
    assertEquals(patch.get(_.description), None)

  test("clear reads back as an explicit absence"):
    val patch = Patch.of[TaskDetails](taskRef).clear(_.description)
    assertEquals(patch.get(_.description), Some(None))

  test("the wire form carries the ref and only the touched fields, a clear as null"):
    val patch = Patch.of[TaskDetails](taskRef).set(_.title, title("T1")).clear(_.description)
    assertEquals(
      patch.asJson,
      Json.obj(
        "ref" -> Json.fromString("t-1"),
        "fields" -> Json.obj("title" -> Json.fromString("T1"), "description" -> Json.Null)
      )
    )

  test("an Instant field travels as epoch milliseconds like the stored entity"):
    val patch = Patch.of[TaskSchedule](taskRef).set(_.dueAt, dueAt)
    assertEquals(patch.asJson.hcursor.downField("fields").get[Long]("dueAt"), Right(1767225600000L))
    assertEquals(patch.get(_.dueAt), Some(dueAt))

  test("the decoder reads back what the encoder wrote"):
    val patch = Patch.of[TaskDetails](taskRef).set(_.title, title("T1")).clear(_.description)
    assertEquals(patch.asJson.as[Patch[TaskDetails]], Right(patch))

  test("the decoder refuses an entity field outside the shape"):
    val json = Json.obj(
      "ref" -> Json.fromString("t-1"),
      "fields" -> Json.obj("dueAt" -> Json.fromLong(dueAt.toEpochMilli))
    )
    assertEquals(
      json.as[Patch[TaskDetails]].left.map(_.message),
      Left("'dueAt' is not an editable field")
    )

  test("the decoder refuses null for a required field"):
    val json = Json.obj("ref" -> Json.fromString("t-1"), "fields" -> Json.obj("title" -> Json.Null))
    assertEquals(
      json.as[Patch[TaskDetails]].left.map(_.message),
      Left("'title' is required and cannot be cleared")
    )

  test("the decoder refuses null for a required JSON field whose codec accepts null"):
    val json =
      Json.obj("ref" -> Json.fromString("n-1"), "fields" -> Json.obj("payload" -> Json.Null))
    assertEquals(
      json.as[Patch[NotePayload]].left.map(_.message),
      Left("'payload' is required and cannot be cleared")
    )

  test("set refuses a value that encodes as null on a required field"):
    val patch = Patch.of[NotePayload](RefTo("n-1"))
    assertEquals(
      intercept[IllegalArgumentException](patch.set(_.payload, Json.Null)).getMessage,
      "requirement failed: 'payload' is required and cannot be cleared"
    )
    assertEquals(
      patch.set(_.payload, Json.obj("a" -> Json.fromInt(1))).get(_.payload),
      Some(Json.obj("a" -> Json.fromInt(1)))
    )

  test("the decoder stores a field in the form its type normalizes to"):
    val json = Json.obj(
      "ref" -> Json.fromString("m-1"),
      "fields" -> Json.obj("email" -> Json.fromString(" Alice@Example.COM "))
    )
    assertEquals(
      json.as[Patch[MemberEmail]].map(_.asJson),
      Right(
        Json.obj(
          "ref" -> Json.fromString("m-1"),
          "fields" -> Json.obj("email" -> Json.fromString("alice@example.com"))
        )
      )
    )

  test("patches of two entities with the same ref and fields differ"):
    val memberNote = Patch.of[MemberNote](RefTo("r-1")).clear(_.description)
    assertNotEquals[Patch[?], Patch[?]](
      memberNote,
      Patch.of[TaskDetails](RefTo("r-1")).clear(_.description)
    )
    assertEquals(memberNote, Patch.of[MemberNote](RefTo("r-1")).clear(_.description))

  test("updateEntity writes one FieldUpdated with exactly the patched fields"):
    val draft = EventDraft.updateEntity(
      Patch.of[TaskDetails](taskRef).set(_.title, title("T1")).clear(_.description)
    )
    assertEquals(
      draft,
      EventDraft.FieldUpdated(
        EntityName("task"),
        Ref("t-1"),
        Map("title" -> Json.fromString("T1"), "description" -> Json.Null)
      )
    )

  test("edits of different fields sent one after the other both land"):
    runtime.use { rt =>
      for
        ref <- createTask(rt)
        _ <- send(
          rt,
          EditTaskCommand,
          EditTaskCommand(Patch.of[TaskDetails](ref).set(_.title, title("T1")))
        )
        _ <- send(
          rt,
          EditTaskCommand,
          EditTaskCommand(Patch.of[TaskDetails](ref).set(_.description, Some("written offline")))
        )
        task <- taskOf(rt, ref)
      yield
        assertEquals(task.title, title("T1"))
        assertEquals(task.description, Some("written offline"))
    }

  test("a cleared optional field clears the stored value and keeps the others"):
    runtime.use { rt =>
      for
        ref <- createTask(rt)
        _ <- send(
          rt,
          EditTaskCommand,
          EditTaskCommand(Patch.of[TaskDetails](ref).clear(_.description))
        )
        task <- taskOf(rt, ref)
      yield
        assertEquals(task.description, None)
        assertEquals(task.title, title("T0"))
    }

  test("a patch of a deleted row is rejected with MISSING_REF"):
    runtime.use { rt =>
      for
        ref <- createTask(rt)
        _ <- send(rt, DeleteTaskCommand, DeleteTaskCommand(ref))
        outcome <- send(
          rt,
          EditTaskCommand,
          EditTaskCommand(Patch.of[TaskDetails](ref).set(_.title, title("T1")))
        ).attempt
      yield assertEquals(rejectionCodes(outcome), List("MISSING_REF"))
    }

  test("a patch naming a field outside its shape is rejected with INVALID_ARGS"):
    runtime.use { rt =>
      for
        ref <- createTask(rt)
        outcome <- sendJson(
          rt,
          EditTaskCommand,
          Json.obj(
            "task" -> Json.obj(
              "ref" -> Json.fromString(ref.value),
              "fields" -> Json.obj("dueAt" -> Json.fromLong(0L))
            )
          )
        )
        task <- taskOf(rt, ref)
      yield
        assertEquals(rejectionCodes(outcome), List("INVALID_ARGS"))
        assertEquals(task.dueAt, dueAt)
    }

  test("a resent patch applies at most once"):
    runtime.use { rt =>
      val firstEdit = ClientReqId.fresh()
      for
        ref <- createTask(rt)
        first <- send(
          rt,
          EditTaskCommand,
          EditTaskCommand(Patch.of[TaskDetails](ref).set(_.title, title("T1"))),
          firstEdit
        )
        _ <- send(
          rt,
          EditTaskCommand,
          EditTaskCommand(Patch.of[TaskDetails](ref).set(_.title, title("T2")))
        )
        resent <- send(
          rt,
          EditTaskCommand,
          EditTaskCommand(Patch.of[TaskDetails](ref).set(_.title, title("T1"))),
          firstEdit
        )
        task <- taskOf(rt, ref)
      yield
        assertEquals(resent, first)
        assertEquals(task.title, title("T2"))
    }

  test("an email that differs from a taken one only in case is rejected as taken"):
    runtime.use { rt =>
      for
        _ <- send(rt, CreateMemberCommand, CreateMemberCommand(Email.unsafe("alice@example.com")))
        bob <- send(rt, CreateMemberCommand, CreateMemberCommand(Email.unsafe("bob@example.com")))
        outcome <- sendJson(
          rt,
          EditMemberCommand,
          Json.obj(
            "member" -> Json.obj(
              "ref" -> Json.fromString(createdRef(bob)),
              "fields" -> Json.obj("email" -> Json.fromString("ALICE@example.com"))
            )
          )
        )
      yield assertEquals(rejectionCodes(outcome), List("UNIQUENESS_VIOLATION"))
    }

  test("a shape field missing from the entity is rejected where the shape is declared"):
    val errors = typeCheckErrors("""
      case class Extra(priority: Int) extends PatchShape[Task] derives PatchSchema
    """)
    assertEquals(errorText(errors), "PatchShape Extra of Task: Task has no field 'priority'.")

  test("a shape field with another type than the entity's is rejected"):
    val errors = typeCheckErrors("""
      case class Retyped(title: String) extends PatchShape[Task] derives PatchSchema
    """)
    assertEquals(
      errorText(errors),
      "PatchShape Retyped of Task: 'title' is String here but NonEmptyString on Task."
    )

  test("a framework-managed field is rejected from a shape"):
    val errors = typeCheckErrors("""
      case class Stamp(createdAt: Instant) extends PatchShape[Task] derives PatchSchema
    """)
    assertEquals(
      errorText(errors),
      "PatchShape Stamp of Task: 'createdAt' is managed by the runtime."
    )

  test("a shape holding the workflow status fails when its schema is first used"):
    assertEquals(
      intercept[IllegalArgumentException](summon[PatchSchema[TicketStatusEdit]]).getMessage,
      "requirement failed: PatchShape TicketStatusEdit: 'status' is the workflow status of " +
        "ticket; change it through a transition."
    )

  test("a field sharing the workflow status enum stays editable"):
    assertEquals(
      Patch.of[TicketRequest](RefTo("k-1")).set(_.requestedStatus, TicketStatus.Closed).asJson,
      Json.obj(
        "ref" -> Json.fromString("k-1"),
        "fields" -> Json.obj("requestedStatus" -> Json.fromString("Closed"))
      )
    )

  test("a workflow declared as EntityWorkflow still guards its status field"):
    assertEquals(
      intercept[IllegalArgumentException](summon[PatchSchema[ClaimStatusEdit]]).getMessage,
      "requirement failed: PatchShape ClaimStatusEdit: 'status' is the workflow status of " +
        "claim; change it through a transition."
    )

  test("a SensitiveValue field is rejected from a shape"):
    val errors = typeCheckErrors("""
      case class Secret(apiKey: ApiKey) extends PatchShape[Ticket] derives PatchSchema
    """)
    assertEquals(errorText(errors), "PatchShape Secret of Ticket: 'apiKey' holds a SensitiveValue.")

  test("a SensitiveValue inside a collection field is rejected from a shape"):
    val errors = typeCheckErrors("""
      case class Backups(backupKeys: List[ApiKey]) extends PatchShape[Ticket] derives PatchSchema
    """)
    assertEquals(
      errorText(errors),
      "PatchShape Backups of Ticket: 'backupKeys' holds a SensitiveValue."
    )

  test("a SensitiveValue inside a product field is rejected with its path"):
    val errors = typeCheckErrors("""
      case class Access(credentials: Credentials) extends PatchShape[Ticket] derives PatchSchema
    """)
    assertEquals(
      errorText(errors),
      "PatchShape Access of Ticket: 'credentials.apiKey' holds a SensitiveValue."
    )

  test("a shape that does not extend PatchShape is rejected"):
    val errors = typeCheckErrors("""
      case class Loose(title: NonEmptyString) derives PatchSchema
    """)
    assertEquals(errorText(errors), "Loose must extend PatchShape[<Entity>].")

  test("a shape of a class without derives MarcelEntity is rejected"):
    val errors = typeCheckErrors("""
      case class Plain(title: NonEmptyString)
      case class PlainTitle(title: NonEmptyString) extends PatchShape[Plain] derives PatchSchema
    """)
    assertEquals(
      errorText(errors),
      "PatchShape PlainTitle of Plain: Plain needs `derives MarcelEntity`."
    )

  test("a system entity is rejected where its shape is declared"):
    val errors = typeCheckErrors("""
      case class Login(email: Email) extends PatchShape[User] derives PatchSchema
    """)
    assertEquals(
      errorText(errors),
      "PatchShape Login of User: User is a system entity the app cannot edit; put editable " +
        "user data on the app's UserProfile entity."
    )

  test("a shape without derives PatchSchema names the missing derivation"):
    val errors = typeCheckErrors("""
      case class Bare(title: NonEmptyString) extends PatchShape[Task]
      val patch = Patch.of[Bare](RefTo[Task]("t-1"))
    """)
    assertEquals(
      errorText(errors),
      "Bare needs `derives PatchSchema` beside `extends PatchShape[<Entity>]`."
    )

  test("set refuses a value of another type than the field"):
    val errors = typeCheckErrors("""
      Patch.of[TaskDetails](RefTo[Task]("t-1")).set(_.title, "plain text")
    """)
    assertEquals(errorText(errors), "Cannot prove that String <:< marcel.values.NonEmptyString.")

  test("set refuses a field type widened past the declared one"):
    val errors = typeCheckErrors("""
      Patch.of[TaskDetails](RefTo[Task]("t-1")).set[Any, Int](_.title, 1)
    """)
    assertEquals(errorText(errors), "'title' is NonEmptyString, not Any.")

  test("clear refuses a member that is not a field of the shape"):
    val errors = typeCheckErrors("""
      Patch.of[TaskTitle](RefTo[Task]("t-1")).clear(_.description)
    """)
    assertEquals(errorText(errors), "'description' is not a field of TaskTitle.")

object PerFieldPatchSpec:
  def title(raw: String): NonEmptyString = NonEmptyString.unsafe(raw)

  val dueAt: Instant = Instant.ofEpochMilli(1767225600000L)

  final case class Task(
      id: RefTo[Task],
      createdAt: Instant,
      updatedAt: Instant,
      title: NonEmptyString,
      description: Option[String],
      dueAt: Instant
  ) extends Entity[Task] derives MarcelCodec, MarcelEntity

  object Task extends MarcelEntityCompanion[Task]

  final case class NewTask(title: NonEmptyString, description: Option[String], dueAt: Instant)
      derives MarcelCodec

  final case class TaskDetails(title: NonEmptyString, description: Option[String])
      extends PatchShape[Task] derives PatchSchema

  final case class TaskSchedule(dueAt: Instant) extends PatchShape[Task] derives PatchSchema

  final case class TaskTitle(title: NonEmptyString) extends PatchShape[Task] derives PatchSchema:
    def description: Option[String] = None

  final case class Note(id: RefTo[Note], createdAt: Instant, updatedAt: Instant, payload: Json)
      extends Entity[Note] derives MarcelCodec, MarcelEntity

  object Note extends MarcelEntityCompanion[Note]

  final case class NotePayload(payload: Json) extends PatchShape[Note] derives PatchSchema

  final case class CreateTaskCommand(
      title: NonEmptyString,
      description: Option[String],
      dueAt: Instant
  ) derives MarcelCodec

  object CreateTaskCommand extends CommandSpec[Any, Unit, CreateTaskCommand, Unit]:
    def access = AccessRule.public[Any, CreateTaskCommand]
    def validate(args: CreateTaskCommand, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: CreateTaskCommand, db: TypedDb[Any]) =
      List(Task.create(NewTask(args.title, args.description, args.dueAt)).draft)

  final case class EditTaskCommand(task: Patch[TaskDetails]) derives MarcelCodec

  object EditTaskCommand extends CommandSpec[Any, Unit, EditTaskCommand, Unit]:
    def access = AccessRule.public[Any, EditTaskCommand]
    override def whenDataChangedSinceSeen(conflict: Conflict[EditTaskCommand]) = Overwrite
    def validate(args: EditTaskCommand, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: EditTaskCommand, db: TypedDb[Any]) =
      List(EventDraft.updateEntity(args.task))

  final case class DeleteTaskCommand(taskId: RefTo[Task]) derives MarcelCodec

  object DeleteTaskCommand extends CommandSpec[Any, Unit, DeleteTaskCommand, Unit]:
    def access = AccessRule.public[Any, DeleteTaskCommand]
    def validate(args: DeleteTaskCommand, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: DeleteTaskCommand, db: TypedDb[Any]) =
      db.view[Task].find(args.taskId).map(_.delete).toList

  object CreateTask extends PureHandler[Any, Unit, CreateTaskCommand](CreateTaskCommand)
  object EditTask extends PureHandler[Any, Unit, EditTaskCommand](EditTaskCommand)
  object DeleteTask extends PureHandler[Any, Unit, DeleteTaskCommand](DeleteTaskCommand)

  final case class ApiKey(value: String) derives MarcelCodec

  object ApiKey:
    given SensitiveValue[ApiKey] with {}

  final case class Credentials(apiKey: ApiKey) derives MarcelCodec

  enum TicketStatus derives EnumCodec:
    case Open, Closed

  final case class Ticket(
      id: RefTo[Ticket],
      createdAt: Instant,
      updatedAt: Instant,
      status: TicketStatus,
      requestedStatus: TicketStatus,
      apiKey: ApiKey,
      backupKeys: List[ApiKey],
      credentials: Credentials
  ) extends Entity[Ticket] derives MarcelCodec, MarcelEntity

  object Ticket extends MarcelEntityCompanion[Ticket]:
    val close = transition[Ticket, TicketStatus](
      "close",
      from = TicketStatus.Open,
      to = TicketStatus.Closed
    )
    given workflow: Transitions[Ticket, TicketStatus] =
      Transitions[Ticket, TicketStatus](_.status)(initial = TicketStatus.Open, close)(
        terminal = Set(TicketStatus.Closed)
      )

  final case class TicketStatusEdit(status: TicketStatus) extends PatchShape[Ticket]
      derives PatchSchema

  final case class TicketRequest(requestedStatus: TicketStatus) extends PatchShape[Ticket]
      derives PatchSchema

  final case class Claim(
      id: RefTo[Claim],
      createdAt: Instant,
      updatedAt: Instant,
      status: TicketStatus
  ) extends Entity[Claim] derives MarcelCodec, MarcelEntity

  object Claim extends MarcelEntityCompanion[Claim]:
    val close = transition[Claim, TicketStatus](
      "close",
      from = TicketStatus.Open,
      to = TicketStatus.Closed
    )
    given workflow: EntityWorkflow[Claim] =
      Transitions[Claim, TicketStatus](_.status)(initial = TicketStatus.Open, close)(
        terminal = Set(TicketStatus.Closed)
      )

  final case class ClaimStatusEdit(status: TicketStatus) extends PatchShape[Claim]
      derives PatchSchema

  @uniqueKeys("email")
  final case class Member(
      id: RefTo[Member],
      createdAt: Instant,
      updatedAt: Instant,
      email: Email,
      description: Option[String]
  ) extends Entity[Member] derives MarcelCodec, MarcelEntity

  object Member extends MarcelEntityCompanion[Member]

  final case class NewMember(email: Email, description: Option[String]) derives MarcelCodec

  final case class MemberEmail(email: Email) extends PatchShape[Member] derives PatchSchema

  final case class MemberNote(description: Option[String]) extends PatchShape[Member]
      derives PatchSchema

  final case class CreateMemberCommand(email: Email) derives MarcelCodec

  object CreateMemberCommand extends CommandSpec[Any, Unit, CreateMemberCommand, Unit]:
    def access = AccessRule.public[Any, CreateMemberCommand]
    def validate(args: CreateMemberCommand, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: CreateMemberCommand, db: TypedDb[Any]) =
      List(Member.create(NewMember(args.email, None)).draft)

  final case class EditMemberCommand(member: Patch[MemberEmail]) derives MarcelCodec

  object EditMemberCommand extends CommandSpec[Any, Unit, EditMemberCommand, Unit]:
    def access = AccessRule.public[Any, EditMemberCommand]
    override def whenDataChangedSinceSeen(conflict: Conflict[EditMemberCommand]) = Overwrite
    def validate(args: EditMemberCommand, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: EditMemberCommand, db: TypedDb[Any]) =
      List(EventDraft.updateEntity(args.member))

  object CreateMember extends PureHandler[Any, Unit, CreateMemberCommand](CreateMemberCommand)
  object EditMember extends PureHandler[Any, Unit, EditMemberCommand](EditMemberCommand)
