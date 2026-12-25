package marcel.test

import java.nio.file.{Files, Path}
import java.time.{Instant, LocalDate}

import io.circe.Json
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.sync.*
import marcel.values.*
import marcel.write.*
import marcel.codec.Codecs.given
import marcel.read.HistoryEntry.versions
import munit.ScalaCheckSuite
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.{forAllNoShrink, propBoolean}

class EntityHistorySpec extends ScalaCheckSuite:
  import EntityHistorySpec.*

  // Real 85.0.2 runtime output; keep it byte for byte.
  private val frozenLines =
    Files
      .readString(Path.of("framework/test/resources/entity-history-85.0.2.ndjson"))
      .linesIterator
      .filter(_.nonEmpty)
      .toList
  private val frozen =
    frozenLines.map(line => decode[Event](line).fold(e => fail(s"$e: $line"), identity))

  private val firstTask = RefTo[Task]("01a1c1fe-e00a-7b02-8b2a-18b026f5b4cb")
  private val secondTask = RefTo[Task]("01a1b000-0000-7000-8000-0000000005ec")

  private def taskHistory(events: List[Event], task: RefTo[Task]) =
    EntityHistory.of(taskDef, task, events, registry)

  private def historyOf(events: List[Event], task: RefTo[Task]): List[HistoryEntry[Task]] =
    taskHistory(events, task).fold(error => fail(error.toString), identity)

  private def userHistory(events: List[Event]): List[HistoryEntry[User]] =
    EntityHistory
      .of(MarcelEntity.of[User], alice, events, registry)
      .fold(error => fail(error.toString), identity)

  test("the frozen log still decodes and re-encodes byte for byte"):
    assertEquals(frozen.map(_.asJson.noSpaces), frozenLines)

  test("a frozen task's history has one entry per transaction, origins included"):
    val history = historyOf(frozen, firstTask)
    assertEquals(
      history.map(_.origin),
      List(
        ChangeOrigin.Command(CommandName("CreateTask"), None),
        ChangeOrigin.Command(CommandName("AssignTask"), Some(alice)),
        ChangeOrigin.Command(CommandName("TaskStartCommand"), Some(alice)),
        ChangeOrigin.Async(JobPrincipal.Actor(Some(alice))),
        ChangeOrigin.Command(CommandName("TaskFinishCommand"), Some(alice)),
        ChangeOrigin.Command(CommandName("DeleteTask"), Some(alice))
      )
    )
    assertEquals(
      history.map(entry => (entry.event.value, entry.txn.value, entry.at.toEpochMilli)).last,
      (
        "01a1c1fe-e08a-74ed-8968-1661853e5edd",
        "01a1c1fe-e089-7b91-84eb-6b5e84c35144",
        1794256068745L
      )
    )

  test("FEL-443: assigning a task created without an assignee shows the known empty value"):
    val assigned = historyOf(frozen, firstTask)(1)
    assertEquals(assigned.change.changed(_.assigneeId), Some(FieldChange(None, Some(alice))))
    assertEquals(assigned.change.changed(_.title), None)

  test("a field added by migration reads as its default in every older version"):
    val history = historyOf(frozen, firstTask)
    assertEquals(history.versions.map(_.priority).distinct, List(Priority.Medium))
    assertEquals(
      historyOf(frozen, secondTask).versions.map(_.priority),
      List(Priority.Medium)
    )
    val reprioritized = Log(frozen.toVector, Map.empty).commit(
      Writer.ByCommand(Some(alice)),
      Version(2),
      List(
        DraftOf(
          EventDraft.updateEntity(Patch.of[TaskPriority](secondTask).set(_.priority, Priority.High))
        )
      )
    )
    val change = historyOf(reprioritized.events.toList, secondTask).last.change
    assertEquals(change.changed(_.priority), Some(FieldChange(Priority.Medium, Priority.High)))

  test("a recorded transition resolves to the declared one, or keeps a name no longer declared"):
    assertEquals(
      historyOf(frozen, firstTask).map(_.transitions),
      List(
        Nil,
        Nil,
        List(RecordedTransition.Declared(Task.start)),
        Nil,
        List(RecordedTransition.Undeclared("finish")),
        Nil
      )
    )

  test("every transition of one transaction is kept in log order, a create's included"):
    val (third, fourth) = (taskRefs(0), taskRefs(1))
    def created(ref: RefTo[Task]) = DraftOf(
      Task
        .create(NewTask("New", None, TaskStatus.Open, Priority.Low), Some(RefTarget.Resolved(ref)))
        .draft
    )
    val log = seeded
      .commit(
        Writer.ByCommand(Some(alice)),
        Version(2),
        List(created(third), DraftOf(Task.start.draft(third)), created(fourth))
      )
      .commit(
        Writer.ByCommand(Some(alice)),
        Version(2),
        List(DraftOf(Task.start.draft(fourth)), DraftOf(Task.close.draft(fourth)))
      )
    historyOf(log.events.toList, third) match
      case List(HistoryEntry(_, _, _, _, EntityChange.Created(task), transitions)) =>
        assertEquals(task.status, TaskStatus.Doing)
        assertEquals(transitions, List(RecordedTransition.Declared(Task.start)))
      case other => fail(s"expected one Created entry, got $other")
    historyOf(log.events.toList, fourth).map(_.transitions) match
      case List(Nil, transitions) =>
        assertEquals(
          transitions,
          List(RecordedTransition.Declared(Task.start), RecordedTransition.Declared(Task.close))
        )
      case other => fail(s"expected a create and one updating entry, got $other")

  test("deleting a task yields its last state as the deleted one"):
    val history = historyOf(frozen, firstTask)
    history.last.change match
      case EntityChange.Deleted(before) =>
        assertEquals(before, history.versions.last)
        assertEquals((before.title, before.status), ("Renamed", TaskStatus.Done))
      case other => fail(s"expected Deleted, got $other")

  test("a create and an update in one transaction collapse into one created entry"):
    historyOf(frozen, secondTask).map(_.change) match
      case List(EntityChange.Created(task)) => assertEquals(task.title, "Second, retitled")
      case other => fail(s"expected one Created entry, got $other")

  test("a user's history includes the scope grants a migration made"):
    userHistory(frozen) match
      case List(created, granted) =>
        assertEquals(created.origin, ChangeOrigin.Migration("2026-11-09_a-seed-alice"))
        assertEquals(granted.origin, ChangeOrigin.Migration("2026-11-09_b-grant-admin"))
        assertEquals(
          granted.change.changed(_.scopes.values),
          Some(FieldChange(Set.empty, Set(PermissionScope.MarcelAdmin)))
        )
      case other => fail(s"expected created and granted entries, got $other")

  test("a batch with no recorded command, job or migration is a direct append"):
    val appended = Log(frozen.toVector, Map.empty).commit(
      Writer.Direct,
      Version(2),
      List(DraftOf(EventDraft.updateEntity(Patch.of[TaskTitle](secondTask).set(_.title, "Direct"))))
    )
    assertEquals(
      historyOf(appended.events.toList, secondTask).last.origin,
      ChangeOrigin.DirectAppend
    )

  test("a causation missing from the given events is an error, not a guessed origin"):
    val withoutJob = frozen.filterNot(_.isInstanceOf[Event.JobRequested])
    val retitle = frozen.collectFirst { case job: Event.JobRequested => job.trackedJobId }.get
    assertEquals(
      taskHistory(withoutJob, firstTask).map(_.size),
      Left(
        EntityHistoryError.MissingOrigin(
          TxnId("01a1c1fe-e06a-7e7a-965b-b8e3b058fd95"),
          CausationId(retitle.value)
        )
      )
    )

  test("a migration marker that does not decode is an error, not a guessed origin"):
    val unnamed = frozen.map {
      case Event.EntityCreated(envelope, entity, ref, _, version)
          if entity == MarcelEntity.of[MigrationRecord].name =>
        Event.EntityCreated(envelope, entity, ref, Map.empty, version)
      case event => event
    }
    EntityHistory.of(MarcelEntity.of[User], alice, unnamed, registry) match
      case Left(EntityHistoryError.UndecodableMigrationRecord(event, _)) =>
        assertEquals(event, EventId("01a1c1fe-df52-7bca-bfd3-da6b609c4937"))
      case other => fail(s"expected an undecodable migration record, got $other")

  test("a fold that throws is an error that keeps its cause"):
    val renamed = MigrationRegistry(
      registry.byEntity.updatedWith(taskDef.name)(
        _.map(
          _ :+ SchemaEvolution(
            taskDef.name,
            List(SchemaEvolutionStep.RenameField("heading", "title"))
          )
        )
      )
    )
    val collided = frozen.map {
      case Event.EntityCreated(envelope, entity, ref, data, version)
          if entity == taskDef.name && ref == firstTask.toRef =>
        Event.EntityCreated(
          envelope,
          entity,
          ref,
          data.updated("heading", Json.fromString("Other")),
          version
        )
      case event => event
    }
    EntityHistory.of(taskDef, firstTask, collided, renamed) match
      case Left(error @ EntityHistoryError.FoldFailed(cause: RenameFieldCollisionError)) =>
        assertEquals(HistoryReadException(HistoryReadFailure.Corrupted(error)).getCause, cause)
      case other => fail(s"expected a rename collision, got $other")

  test("every frozen record's versions are the states replay passes through"):
    assertEquals(
      historyOf(frozen, firstTask).versions,
      replayedVersions(frozen, taskDef, firstTask)
    )
    assertEquals(
      historyOf(frozen, secondTask).versions,
      replayedVersions(frozen, taskDef, secondTask)
    )
    assertEquals(
      userHistory(frozen).versions,
      replayedVersions(frozen, MarcelEntity.of[User], alice)
    )
    assertEquals(projected(frozen, taskDef, firstTask), None)

  property("a record's versions are the states replay passes through, origins included"):
    forAllNoShrink(logGen) { log =>
      Prop.all(
        (taskRefs.map(ref => checkAgainstReplay(log, taskDef, ref)) :+
          checkAgainstReplay(log, MarcelEntity.of[User], alice))*
      )
    }

  test("each frozen commit adds to a history what its own events write, job origins included"):
    assertEquals(perCommitMismatches(frozen, taskDef, firstTask), Nil)
    assertEquals(perCommitMismatches(frozen, taskDef, secondTask), Nil)
    assertEquals(perCommitMismatches(frozen, MarcelEntity.of[User], alice), Nil)
    val (_, retitled) = commitsOf(frozen)
      .find((_, commit) => commit.events.exists(_.isInstanceOf[Event.JobSucceeded]))
      .getOrElse(fail("the frozen log has no job commit"))
    assert(!retitled.events.exists(_.isInstanceOf[Event.JobRequested]))
    assertEquals(
      EntityHistory.ofCommit(taskDef, firstTask, retitled, registry).map(_.map(_.origin)),
      Right(List(ChangeOrigin.Async(JobPrincipal.Actor(Some(alice)))))
    )

  test("an event caused by an earlier commit's command is missing to ofCommit and resolved by of"):
    val command = frozen.collectFirst { case invoked: Event.CommandInvoked => invoked }.get
    val causation = CausationId(command.envelope.id.value)
    val latest = frozen.collect {
      case event: Event.FieldUpdated if event.ref == secondTask.toRef => event.version
      case event: Event.EntityCreated if event.ref == secondTask.toRef => event.version
    }.last
    val late = Event.FieldUpdated(
      EventEnvelope(
        EventId("late-event"),
        frozen.last.envelope.t,
        TxnId("late-txn"),
        Some(causation)
      ),
      taskDef.name,
      secondTask.toRef,
      Map("title" -> Json.fromString("Late")),
      latest
    )
    val events = frozen :+ late
    val (_, commit) = commitsOf(events).last
    assertEquals(
      EntityHistory.ofCommit(taskDef, secondTask, commit, registry),
      Left(EntityHistoryError.MissingOrigin(TxnId("late-txn"), causation))
    )
    assertEquals(
      taskHistory(events, secondTask).map(_.last.origin),
      Right(ChangeOrigin.Command(command.name, command.actor))
    )

  test("a job row that does not decode is an error, not a missing origin"):
    val (_, retitled) = commitsOf(frozen)
      .find((_, commit) => commit.events.exists(_.isInstanceOf[Event.JobSucceeded]))
      .getOrElse(fail("the frozen log has no job commit"))
    val jobs = MarcelEntity.of[TrackedJob].name
    val corrupted = retitled.copy(before =
      retitled.before.updatedWith(jobs)(_.map(_.view.mapValues(_ => Map.empty[String, Json]).toMap))
    )
    EntityHistory.ofCommit(taskDef, firstTask, corrupted, registry) match
      case Left(EntityHistoryError.UndecodableJobRecord(causation, _)) =>
        assert(retitled.before(jobs).contains(Ref(causation.value)))
      case other => fail(s"expected an undecodable job record, got $other")

  property("a history is the entries each of its commits adds to the history before it"):
    forAllNoShrink(logGen) { log =>
      val events = log.events.toList
      val mismatches = taskRefs.flatMap(perCommitMismatches(events, taskDef, _)) ++
        perCommitMismatches(events, MarcelEntity.of[User], alice)
      mismatches.isEmpty :| mismatches.mkString("\n")
    }

  test("a history entry crosses the wire as rows and reads back as the same entry"):
    val history = historyOf(frozen, firstTask) ++ historyOf(frozen, secondTask)
    val received = history.map(entry =>
      decode[HistoryEntryRow](HistoryEntryRow.of(taskDef, entry).asJson.noSpaces)
        .fold(error => fail(error.toString), _.decode(taskDef))
    )
    assertEquals(received, history.map(Right(_)))

  test("a carried version the entity cannot decode is an error naming its entry's event"):
    val entry = historyOf(frozen, firstTask).head
    val carried = HistoryEntryRow
      .of(taskDef, entry)
      .copy(change = EntityChange.Created(Map("title" -> Json.fromInt(1))))
    carried.decode(taskDef) match
      case Left(EntityHistoryError.UndecodableVersion(event, _)) =>
        assertEquals(event, entry.event)
      case other => fail(s"expected an undecodable version, got $other")

  test("job and effect rows have no history"):
    assert(
      compileErrors(
        "EntityHistory.of(MarcelEntity.of[TrackedJob], RefTo[TrackedJob](\"job\"), Nil, registry)"
      ).nonEmpty
    )
    assert(
      compileErrors(
        "EntityHistory.of(MarcelEntity.of[marcel.effects.TrackedEffect], RefTo[marcel.effects.TrackedEffect](\"effect\"), Nil, registry)"
      ).nonEmpty
    )
    assertEquals(compileErrors("EntityHistory.of(taskDef, firstTask, Nil, registry)"), "")

  test("a frozen record's rows are its causes and its migration transactions"):
    assertEquals(
      EntityHistory.rows(MarcelEntity.of[User], alice, frozen),
      HistoryRows(
        RowKey(EntityName("user"), alice.toRef),
        Set.empty,
        Set(
          TxnId("01a1c1fe-df4c-7dce-aa3a-0d141b724810"),
          TxnId("01a1c1fe-df6d-7828-947c-9d46cf0a5334")
        )
      )
    )
    assertEquals(
      EntityHistory.rows(taskDef, secondTask, frozen),
      HistoryRows(
        RowKey(taskDef.name, secondTask.toRef),
        Set(CausationId("01a1c1fe-e085-787e-975d-882852549cf8")),
        Set.empty
      )
    )

  test("a frozen record's rows select the events that write it and the origins they name"):
    val rows = EntityHistory.rows(taskDef, firstTask, frozen)
    val written = frozen.zip(writtenRows(frozen))
    assertEquals(
      written.collect {
        case (event, changed) if rows.selects(event) && !changed.contains(rows.record) =>
          event.envelope.id.value
      },
      List(
        "01a1c1fe-e00a-7916-8b29-c222a16892c7",
        "01a1c1fe-e016-730e-8641-86bbd913de85",
        "01a1c1fe-e020-7b89-a78b-ee77c7b4cbaf",
        "01a1c1fe-e028-7c8b-97f4-e3c57c710bfb",
        "01a1c1fe-e081-709f-9f7d-356dcb837ed7",
        "01a1c1fe-e089-7c8f-84ec-e33efcb7ccd2"
      )
    )
    assert(
      written.forall((event, changed) => !changed.contains(rows.record) || rows.selects(event))
    )

  property("every generated event that writes a record is among the rows its history reads"):
    forAllNoShrink(logGen) { log =>
      val events = log.events.toList
      val written = events.zip(writtenRows(events))
      val records = taskRefs.map(EntityHistory.rows(taskDef, _, events)) :+
        EntityHistory.rows(MarcelEntity.of[User], alice, events)
      records.forall(rows =>
        written.forall((event, changed) => !changed.contains(rows.record) || rows.selects(event))
      ) :| "an event that writes a record is not selected for it"
    }

object EntityHistorySpec:

  enum TaskStatus derives EnumCodec:
    case Open, Doing, Done

  enum Priority derives EnumCodec:
    case Low, Medium, High

  case class Task(
      id: RefTo[Task],
      createdAt: Instant,
      updatedAt: Instant,
      title: String,
      assigneeId: Option[RefTo[User]],
      status: TaskStatus,
      priority: Priority
  ) extends Entity[Task] derives MarcelCodec, MarcelEntity:
    def assignee(using db: TypedDb[?]): Option[User] = assigneeId.resolve

  object Task extends MarcelEntityCompanion[Task]:
    val start = transition[Task, TaskStatus]("start", from = TaskStatus.Open, to = TaskStatus.Doing)
    val close = transition[Task, TaskStatus]("close", from = TaskStatus.Doing, to = TaskStatus.Done)
    given workflow: Transitions[Task, TaskStatus] =
      Transitions[Task, TaskStatus](_.status)(initial = TaskStatus.Open, start, close)(
        terminal = Set(TaskStatus.Done)
      )

  case class NewTask(
      title: String,
      assigneeId: Option[RefTo[User]],
      status: TaskStatus,
      priority: Priority
  ) derives MarcelCodec
  case class NewTaskBeforePriority(
      title: String,
      assigneeId: Option[RefTo[User]],
      status: TaskStatus
  ) derives MarcelCodec
  case class TaskTitle(title: String) extends PatchShape[Task] derives PatchSchema
  case class TaskAssignee(assigneeId: Option[RefTo[User]]) extends PatchShape[Task]
      derives PatchSchema
  case class TaskPriority(priority: Priority) extends PatchShape[Task] derives PatchSchema

  object AddPriority extends Migration[Any]:
    val date = LocalDate.of(2026, 11, 9)
    val slug = "c-add-priority"
    override def schemaEvolutions: List[SchemaEvolution] =
      List(evolutionFor[Task].addField("priority", Priority.Medium).build)

  val taskDef: EntityDef[Task] = MarcelEntity.of[Task]
  val alice = RefTo[User]("01a1b000-0000-7000-8000-00000000a11c")
  val defs: Map[EntityName, EntityDef[?]] =
    List(MarcelEntity.of[Task], MarcelEntity.of[User], MarcelEntity.of[MigrationRecord])
      .map(definition => definition.name -> definition)
      .toMap
  val registry: MigrationRegistry = MigrationRegistry.fromMigrations(List(AddPriority))

  def projected[E](events: List[Event], entityDef: EntityDef[E], ref: RefTo[E]): Option[E] =
    Projection
      .projectAll(events, defs, registry)
      .get(entityDef.name)
      .flatMap(_.get(ref.toRef))
      .map(row => decodeInstance(row)(using entityDef.decoder).fold(e => throw e.cause, identity))

  enum Writer:
    case ByCommand(actor: Option[RefTo[User]])
    case ByJob(principal: JobPrincipal)
    case ByMigration(name: String)
    case Direct

  enum Change:
    case DraftOf(draft: EventDraft)
    case Granted(scopes: Set[PermissionScope])
    case Revoked(scopes: Set[PermissionScope])
  export Change.*

  final case class Log(events: Vector[Event], origins: Map[TxnId, ChangeOrigin]):
    def commit(writer: Writer, version: Version, changes: List[Change]): Log =
      val position = events.size
      val txn = TxnId(s"txn-$position")
      val at = Instant.ofEpochMilli(1_800_000_000_000L + position * 1000L)
      def envelope(index: Int, causation: Option[EventId]) =
        EventEnvelope(
          EventId(s"event-$position-$index"),
          at,
          txn,
          causation.map(id => CausationId(id.value))
        )
      val (before, causation, after, origin) = writer match
        case Writer.ByCommand(actor) =>
          val name = CommandName("EditTask")
          val invoked = Event.CommandInvoked(
            envelope(0, None),
            name,
            Map.empty,
            actor,
            ClientReqId(s"request-$position")
          )
          (List(invoked), Some(invoked.envelope.id), Nil, ChangeOrigin.Command(name, actor))
        case Writer.ByJob(principal) =>
          val job = RefTo[TrackedJob](s"job-$position")
          val requested = Event.JobRequested(
            EventEnvelope(
              EventId(s"job-request-$position"),
              at.minusMillis(500),
              TxnId(s"txn-$position-request"),
              None
            ),
            job,
            "EditTaskJob",
            io.circe.Json.obj(),
            Nil,
            at,
            "",
            0,
            principal
          )
          val succeeded = Event.JobSucceeded(envelope(0, Some(EventId(job.value))), job, 1, at)
          (
            List(requested, succeeded),
            Some(EventId(job.value)),
            Nil,
            ChangeOrigin.Async(principal)
          )
        case Writer.ByMigration(name) =>
          val marker = Event.EntityCreated(
            envelope(changes.size + 1, None),
            MarcelEntity.of[MigrationRecord].name,
            Ref(s"marker-$position"),
            encodeAsMap(NewMigrationRecord(name)),
            Version(1)
          )
          (Nil, None, List(marker), ChangeOrigin.Migration(name))
        case Writer.Direct => (Nil, None, Nil, ChangeOrigin.DirectAppend)
      val changed = changes.zipWithIndex.map((change, index) =>
        eventOf(change, version, envelope(index + 1, causation))
      )
      val stored = (before ++ changed ++ after).map(event =>
        decode[Event](event.asJson.noSpaces).fold(error => throw error, identity)
      )
      Log(events ++ stored, origins.updated(txn, origin))

  private def eventOf(change: Change, version: Version, envelope: EventEnvelope): Event =
    change match
      case DraftOf(EventDraft.EntityCreated(entity, data, Some(RefTarget.Resolved(ref)))) =>
        Event.EntityCreated(envelope, entity, ref.toRef, data, versionOf(entity, version))
      case DraftOf(EventDraft.FieldUpdated(entity, ref, data, transition)) =>
        Event.FieldUpdated(envelope, entity, ref, data, versionOf(entity, version), transition)
      case DraftOf(EventDraft.EntityDeleted(entity, ref)) =>
        Event.EntityDeleted(envelope, entity, ref, versionOf(entity, version))
      case DraftOf(other) => throw IllegalArgumentException(s"unsupported draft $other")
      case Granted(scopes) => Event.UserScopesGranted(envelope, alice, scopes)
      case Revoked(scopes) => Event.UserScopesRevoked(envelope, alice, scopes)

  private def versionOf(entity: EntityName, taskVersion: Version): Version =
    if entity == taskDef.name then taskVersion else Version(1)

  val taskRefs: List[RefTo[Task]] =
    List("01a1b000-0000-7000-8000-00000000aaa1", "01a1b000-0000-7000-8000-00000000aaa2")
      .map(RefTo[Task](_))

  private val seeded: Log = Log(Vector.empty, Map.empty).commit(
    Writer.ByMigration("2026-11-09_a-seed-alice"),
    Version(1),
    List(
      DraftOf(
        User
          .create(
            NewUser(Email.unsafe("alice@example.test"), isActive = true),
            Some(RefTarget.Resolved(alice))
          )
          .draft
      )
    )
  )

  private type Live = Map[RefTo[Task], TaskStatus]

  private val writerGen: Gen[Writer] = Gen.oneOf(
    Gen.option(Gen.const(alice)).map(Writer.ByCommand(_)),
    Gen
      .oneOf[JobPrincipal](JobPrincipal.Actor(Some(alice)), JobPrincipal.unprivilegedSystem)
      .map(Writer.ByJob(_)),
    Gen.alphaLowerStr.map(slug => Writer.ByMigration(s"2026-11-10_m-$slug")),
    Gen.const(Writer.Direct)
  )

  private val scopesGen: Gen[Set[PermissionScope]] =
    Gen.atLeastOne(PermissionScope.MarcelAdmin, PermissionScope("reviewer")).map(_.toSet)

  private def changeGen(
      live: Live,
      created: Set[RefTo[Task]],
      hasPriority: Boolean
  ): Gen[(Change, Live)] =
    val creatable = taskRefs.filterNot(created.contains)
    val open = live.filter(_._2 != TaskStatus.Done).keys.toList
    val creations = creatable.map(ref =>
      for
        title <- Generators.nonEmptyStr
        assignee <- Gen.option(Gen.const(alice))
        priority <- Gen.oneOf(Priority.values.toList)
      yield
        val draft =
          if hasPriority then
            Task
              .create(
                NewTask(title, assignee, TaskStatus.Open, priority),
                Some(RefTarget.Resolved(ref))
              )
              .draft
          else
            EventDraft.EntityCreated(
              taskDef.name,
              encodeAsMap(NewTaskBeforePriority(title, assignee, TaskStatus.Open)),
              Some(RefTarget.Resolved(ref))
            )
        (DraftOf(draft), live.updated(ref, TaskStatus.Open))
    )
    val edits = open.flatMap { ref =>
      val status = live(ref)
      List(
        Generators.nonEmptyStr.map(title =>
          (DraftOf(EventDraft.updateEntity(Patch.of[TaskTitle](ref).set(_.title, title))), live)
        ),
        Gen
          .option(Gen.const(alice))
          .map(assignee =>
            (
              DraftOf(
                EventDraft.updateEntity(Patch.of[TaskAssignee](ref).set(_.assigneeId, assignee))
              ),
              live
            )
          )
      ) ++ Option.when(hasPriority)(
        Gen
          .oneOf(Priority.values.toList)
          .map(priority =>
            (
              DraftOf(
                EventDraft.updateEntity(Patch.of[TaskPriority](ref).set(_.priority, priority))
              ),
              live
            )
          )
      ) ++ Option.when(status == TaskStatus.Open)(
        Gen.const((DraftOf(Task.start.draft(ref)), live.updated(ref, TaskStatus.Doing)))
      ) ++ Option.when(status == TaskStatus.Doing)(
        Gen.const((DraftOf(Task.close.draft(ref)), live.updated(ref, TaskStatus.Done)))
      )
    }
    val deletions = live.keys.toList.map(ref =>
      Gen.const((DraftOf(EventDraft.deleteEntity[Task](ref)), live.removed(ref)))
    )
    val grants = List(
      scopesGen.map(scopes => (Granted(scopes), live)),
      scopesGen.map(scopes => (Revoked(scopes), live))
    )
    Gen.oneOf(creations ++ edits ++ deletions ++ grants).flatMap(identity)

  private def batchGen(
      live: Live,
      created: Set[RefTo[Task]],
      hasPriority: Boolean,
      size: Int
  ): Gen[(List[Change], Live, Set[RefTo[Task]])] =
    if size == 0 then Gen.const((Nil, live, created))
    else
      changeGen(live, created, hasPriority).flatMap { (change, next) =>
        batchGen(next, created ++ next.keySet, hasPriority, size - 1).map((rest, last, all) =>
          (change :: rest, last, all)
        )
      }

  val logGen: Gen[Log] =
    def batches(
        log: Log,
        live: Live,
        created: Set[RefTo[Task]],
        left: Int,
        migratedAt: Int
    ): Gen[Log] =
      if left == 0 then Gen.const(log)
      else
        val hasPriority = left <= migratedAt
        for
          writer <- writerGen
          size <- Gen.choose(1, 3)
          (changes, next, all) <- batchGen(live, created, hasPriority, size)
          version = Version(if hasPriority then 2 else 1)
          rest <- batches(log.commit(writer, version, changes), next, all, left - 1, migratedAt)
        yield rest
    for
      total <- Gen.choose(1, 12)
      migratedAt <- Gen.choose(0, total)
      log <- batches(seeded, Map.empty, Set.empty, total, migratedAt)
    yield log

  def replayedVersions[E](events: List[Event], entityDef: EntityDef[E], ref: RefTo[E]): List[E] =
    val boundaries = events.indices.filter(index =>
      index + 1 == events.size || events(index + 1).envelope.txn != events(index).envelope.txn
    )
    boundaries.toList
      .flatMap(index => projected(events.take(index + 1), entityDef, ref))
      .foldRight(List.empty[E])((state, later) =>
        if later.headOption.contains(state) then later else state :: later
      )

  def checkAgainstReplay[E](log: Log, entityDef: EntityDef[E], ref: RefTo[E]): Prop =
    val events = log.events.toList
    EntityHistory.of(entityDef, ref, events, registry) match
      case Left(error) => Prop.falsified :| s"history failed: $error"
      case Right(history) =>
        val replayed = replayedVersions(events, entityDef, ref)
        val finalState = history.lastOption.flatMap(entry => afterOf(entry.change))
        val previous = None :: history.map(entry => afterOf(entry.change))
        (history.versions == replayed) :| s"versions ${history.versions} != replayed $replayed" &&
        (finalState == projected(events, entityDef, ref)) :| "final state differs" &&
        history.zip(previous).forall((entry, before) => beforeOf(entry.change) == before) :|
          "a before is not the previous after" &&
          history.forall(entry => log.origins.get(entry.txn).contains(entry.origin)) :|
          "origin differs" &&
          (EntityHistory.of(entityDef, ref, selected(events, entityDef, ref), registry) ==
            Right(history)) :| "the selected rows give another history"

  def commitsOf(events: List[Event]): List[(List[Event], Commit)] =
    val transactions = events.foldRight(List.empty[List[Event]]) {
      case (event, txn :: rest) if txn.head.envelope.txn == event.envelope.txn =>
        (event :: txn) :: rest
      case (event, grouped) => List(event) :: grouped
    }
    transactions.indices.toList.map { index =>
      val prefix = transactions.take(index).flatten
      val txn = transactions(index)
      prefix -> Commit(
        txn,
        Projection.projectAll(prefix, defs, registry),
        Projection.projectAll(prefix ++ txn, defs, registry),
        prefix.lastOption.fold(EventId("log-start"))(_.envelope.id),
        txn.last.envelope.id
      )
    }

  def perCommitMismatches[E](
      events: List[Event],
      entityDef: EntityDef[E],
      ref: RefTo[E]
  ): List[String] =
    commitsOf(events).flatMap { (prefix, commit) =>
      val whole = EntityHistory.of(entityDef, ref, prefix ++ commit.events, registry)
      val stepped = for
        before <- EntityHistory.of(entityDef, ref, prefix, registry)
        added <- EntityHistory.ofCommit(entityDef, ref, commit, registry)
      yield before ++ added
      Option.when(whole != stepped)(s"${commit.cursor}: $stepped != $whole")
    }

  private def beforeOf[E](change: EntityChange[E]): Option[E] = change match
    case EntityChange.Created(_) => None
    case EntityChange.Updated(before, _) => Some(before)
    case EntityChange.Deleted(before) => Some(before)

  private def afterOf[E](change: EntityChange[E]): Option[E] = change match
    case EntityChange.Created(after) => Some(after)
    case EntityChange.Updated(_, after) => Some(after)
    case EntityChange.Deleted(_) => None

  def selected[E](events: List[Event], entityDef: EntityDef[E], ref: RefTo[E]): List[Event] =
    events.filter(EntityHistory.rows(entityDef, ref, events).selects)

  def writtenRows(events: List[Event]): List[Set[RowKey]] =
    events
      .foldLeft((Map.empty: RawDb, List.empty[Set[RowKey]])) { case ((state, written), event) =>
        val next = Projection.applyEvent(state, event, defs, registry)
        (next, changedRows(state, next) :: written)
      }
      ._2
      .reverse

  private def changedRows(before: RawDb, after: RawDb): Set[RowKey] =
    (before.keySet ++ after.keySet).flatMap { entity =>
      val (rowsBefore, rowsAfter) =
        (before.getOrElse(entity, Map.empty), after.getOrElse(entity, Map.empty))
      (rowsBefore.keySet ++ rowsAfter.keySet)
        .filter(ref => rowsBefore.get(ref) != rowsAfter.get(ref))
        .map(RowKey(entity, _))
    }
