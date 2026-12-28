package marcel.test

import cats.effect.IO
import io.circe.{Codec, Encoder, Json}
import io.circe.parser.decode
import marcel.async.*
import marcel.boot.*
import marcel.core.*
import marcel.evolution.*
import marcel.forms.*
import marcel.handlers.*
import marcel.jobs.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.write.*
import marcel.codec.Codecs.given
import marcel.effects.{Clock, CommandPortRegistry}
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import java.time.{Instant, LocalDate}
import scala.concurrent.duration.*
import marcel.i18n.TestMessages

/** Covers the Runtime paths that `CommandDedupSpec` does not exercise: raw `append`, `appendBatch`,
  * causation propagation through commands, lens-based `viewState`, the `subscribe()` Topic
  * delivery, and replay reconstruction across runtime instances.
  */
class RuntimeAppendSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 30.seconds

  private val memberDef = EntityDef[Json](
    name = EntityName("member"),
    fields = Map("name" -> FieldDef.Str(required = true))
  )
  private val postDef = EntityDef[Json](
    name = EntityName("post"),
    fields = Map(
      "title" -> FieldDef.Str(required = true),
      "author" -> FieldDef.Ref(required = true, entity = EntityName("member"))
    )
  )

  final case class CreateMemberArgs(name: String) derives Codec.AsObject
  final case class ScheduleCronArgs(groupKey: String) derives Codec.AsObject

  private object CreateMemberSpec extends CommandSpec[Any, Unit, CreateMemberArgs, Unit]:
    override val name = CommandName("create_member")
    def access: AccessRule[Any, Unit, CreateMemberArgs, Unit] =
      AccessRule.public[Any, CreateMemberArgs]
    def validate(args: CreateMemberArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: CreateMemberArgs, db: TypedDb[Any]) =
      List(
        EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString(args.name)))
      )

  /** Single-event handler used by causation/dedup tests. */
  private object CreateMember
      extends CommandHandler[Any, Unit, Any, CreateMemberArgs, Unit](CreateMemberSpec):
    def handle(args: CreateMemberArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ) =
      Right(
        List(
          EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString(args.name)))
        )
      )

  private object ScheduleCronSpec extends CommandSpec[Any, Unit, ScheduleCronArgs, Unit]:
    override val name = CommandName("schedule_cron")
    def access: AccessRule[Any, Unit, ScheduleCronArgs, Unit] =
      AccessRule.public[Any, ScheduleCronArgs]
    def validate(args: ScheduleCronArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: ScheduleCronArgs, db: TypedDb[Any]) = Nil

  private object ScheduleCron
      extends CommandHandler[Any, Unit, Any, ScheduleCronArgs, Unit](ScheduleCronSpec):
    def handle(args: ScheduleCronArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ) =
      Right(
        List(
          Cron.every(1.minute, groupKey = args.groupKey)(
            EventDraft.EntityCreated(
              EntityName("member"),
              Map("name" -> Json.fromString("cron-created"))
            )
          )
        )
      )

  private def freshOpts(
      handlers: List[CommandHandler[?, Unit, Any, ?, ?]] = List(CreateMember),
      writeConstraints: WriteConstraintSet = WriteConstraintSet.empty,
      clock: marcel.effects.Clock = marcel.effects.SystemClock
  ): IO[RuntimeOptions[Unit, ClockPorts, Unit]] =
    IO(JFiles.createTempFile("runtime-append-spec-", ".db")).map { p =>
      RuntimeOptions[Unit, ClockPorts, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(ClockPorts(clock)),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = p,
        entities = List(memberDef, postDef),
        ports = (),
        handlers = handlers,
        writeConstraints = writeConstraints
      )
    }

  private def memberConstraint(
      seen: collection.mutable.ListBuffer[Instant],
      rejectedName: Option[String]
  ): WriteConstraint =
    given EntityDef[Json] = memberDef
    WriteConstraint.on[Json](
      ruleId = "member-name-policy",
      code = "MEMBER_NAME_REJECTED",
      verbs = Set(MutationVerb.Create)
    ) { context =>
      seen += context.instant
      val names = context.events.collect {
        case Event.EntityCreated(_, entity, _, data, _) if entity == memberDef.name =>
          data.get("name").flatMap(_.asString).getOrElse("")
      }
      rejectedName
        .filter(names.contains)
        .map(name => TestMessages.text(s"member name '$name' is not allowed"))
    }

  private def internalJobAttemptedDraft: EventDraft =
    decode[EventDraft](
      """{
        |  "kind": "job.attempted",
        |  "trackedJobId": "job-1",
        |  "attemptNumber": 1,
        |  "workerId": null,
        |  "startedAt": 10,
        |  "leaseUntil": null
        |}""".stripMargin
    ).fold(err => fail(s"failed to decode internal draft fixture: $err"), identity)

  // append / appendBatch basics

  test("append(draft) writes 1 event, projects state") {
    for
      opts <- freshOpts()
      _ <- Runtime.create(opts).use { rt =>
        for
          event <- rt.append(
            EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("A")))
          )
          db <- rt.state
        yield
          assertEquals(db.getOrElse(EntityName("member"), Map.empty).size, 1)
          event match
            case _: Event.EntityCreated => ()
            case other => fail(s"expected EntityCreated, got $other")
      }
    yield ()
  }

  test("appendBatch: events share the same envelope.txn; ids distinct; order preserved") {
    for
      opts <- freshOpts()
      _ <- Runtime.create(opts).use { rt =>
        val drafts = List(
          EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("A"))),
          EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("B"))),
          EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("C")))
        )
        for events <- rt.appendBatch(drafts)
        yield
          val txns = events.map(_.envelope.txn).toSet
          assertEquals(txns.size, 1, s"all events in a batch should share txn, got $txns")
          assertEquals(events.map(_.envelope.id).toSet.size, 3, "ids must be distinct")
          val names = events.collect { case Event.EntityCreated(_, _, _, data, _) =>
            data.get("name").flatMap(_.asString).getOrElse("")
          }
          assertEquals(names, List("A", "B", "C"), "order preserved")
      }
    yield ()
  }

  test("write constraints reject the same domain draft through invoke and async origins") {
    val seen = collection.mutable.ListBuffer.empty[Instant]
    val constraints = WriteConstraintSet(memberConstraint(seen, Some("blocked")))
    for
      commandOpts <- freshOpts(writeConstraints = constraints)
      _ <- Runtime.create(commandOpts).use { runtime =>
        runtime
          .invoke(
            CreateMember,
            CreateMemberArgs("blocked"),
            clientReqId = ClientReqId("constraint-command")
          )
          .attempt
          .map {
            case Left(error: CommandRejectedError) =>
              assertEquals(error.errors.map(_.code), List("MEMBER_NAME_REJECTED"))
            case other => fail(s"expected command constraint rejection, got $other")
          }
      }
      asyncOpts <- freshOpts(writeConstraints = constraints)
      _ <- Runtime.create(asyncOpts).use { runtime =>
        runtime
          .appendInternalWithDrafts(
            builders = Nil,
            drafts = List(
              EventDraft.EntityCreated(
                EntityName("member"),
                Map("name" -> Json.fromString("blocked"))
              )
            ),
            principal = JobPrincipal.System(AsyncWriteScope.ofEntities(EntityName("member")))
          )
          .attempt
          .map {
            case Left(error: CommandRejectedError) =>
              assertEquals(error.errors.map(_.code), List("MEMBER_NAME_REJECTED"))
            case other => fail(s"expected async constraint rejection, got $other")
          }
      }
    yield assertEquals(seen.size, 2)
  }

  test(
    "invoke and async appends use the injected transaction clock for envelopes and constraints"
  ) {
    val frozen = Instant.parse("2031-05-06T07:08:09Z")
    val seen = collection.mutable.ListBuffer.empty[Instant]
    val constraints = WriteConstraintSet(memberConstraint(seen, None))
    for
      opts <- freshOpts(
        writeConstraints = constraints,
        clock = marcel.effects.FrozenClock.at(frozen)
      )
      _ <- Runtime.create(opts).use { runtime =>
        for
          commandEvents <- runtime.invoke(
            CreateMember,
            CreateMemberArgs("command"),
            clientReqId = ClientReqId("frozen-command")
          )
          asyncEvents <- runtime.appendInternalWithDrafts(
            builders = Nil,
            drafts = List(
              EventDraft.EntityCreated(
                EntityName("member"),
                Map("name" -> Json.fromString("async"))
              )
            ),
            principal = JobPrincipal.System(AsyncWriteScope.ofEntities(EntityName("member")))
          )
        yield
          assert((commandEvents ++ asyncEvents).forall(_.envelope.t == frozen))
          assertEquals(seen.toList, List(frozen, frozen))
      }
    yield ()
  }

  test("appendBatch: passing causation propagates onto each event's envelope") {
    for
      opts <- freshOpts()
      _ <- Runtime.create(opts).use { rt =>
        val drafts = List(
          EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("A"))),
          EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("B")))
        )
        for events <- rt.appendBatch(drafts, causation = Some(CausationId("upstream-id")))
        yield assert(
          events.forall(_.envelope.causation.contains(CausationId("upstream-id"))),
          s"all events should carry causation=upstream-id, got ${events.map(_.envelope.causation)}"
        )
      }
    yield ()
  }

  test("appendBatch: rejects framework-internal drafts at the public boundary") {
    for
      opts <- freshOpts()
      _ <- Runtime.create(opts).use { rt =>
        for attempt <- rt.appendBatch(List(internalJobAttemptedDraft)).attempt
        yield
          attempt match
            case Left(_: IllegalArgumentException) => ()
            case other => fail(s"expected IllegalArgumentException, got $other")
          assertEquals(
            rt.incidents.since(0L)._2.map(incident => (incident.kind, incident.message)),
            List(
              (
                "defect",
                "INTERNAL_EVENT_DRAFT: appendBatch cannot emit framework-internal EventDrafts"
              )
            )
          )
      }
    yield ()
  }

  test("appendBatch: rejects nested internal drafts inside delayed emission") {
    for
      opts <- freshOpts()
      _ <- Runtime.create(opts).use { rt =>
        val draft = EventDraft.emitAt(internalJobAttemptedDraft, runAt = Instant.ofEpochMilli(10L))
        for attempt <- rt.appendBatch(List(draft)).attempt
        yield attempt match
          case Left(_: IllegalArgumentException) => ()
          case other => fail(s"expected IllegalArgumentException, got $other")
      }
    yield ()
  }

  test("invoke: duplicate active cron groupKey is ignored on rerun") {
    for
      opts <- freshOpts(handlers = List(CreateMember, ScheduleCron))
      _ <- Runtime.create(opts).use { rt =>
        for
          _ <- rt.invoke(
            ScheduleCron,
            ScheduleCronArgs("daily-report"),
            clientReqId = ClientReqId("cron-1")
          )
          _ <- rt.invoke(
            ScheduleCron,
            ScheduleCronArgs("daily-report"),
            clientReqId = ClientReqId("cron-2")
          )
          state <- rt.state
          events <- EventStore.readAll(opts.dbPath)
        yield
          val cronJobs = state.trackedJobs.ofType(BuiltInJobTypes.CronExecution).all
          assertEquals(cronJobs.map(_.groupKey), List("daily-report"))
          assertEquals(events.count(_.isInstanceOf[Event.CommandInvoked]), 2)
          assertEquals(
            events.collect {
              case job: Event.JobRequested if job.jobType == BuiltInJobTypes.CronExecution =>
                job.groupKey
            },
            List("daily-report")
          )
      }
    yield ()
  }

  test("migration: duplicate active cron groupKey is ignored on rerun-like boot") {
    object ScheduleDuplicateCron extends Migration[Any]:
      val date = LocalDate.of(2026, 5, 22)
      val slug = "schedule_duplicate_cron"
      override def run(using
          db: TypedDb[Any],
          clock: marcel.effects.Clock,
          random: marcel.effects.Random,
          cap: marcel.effects.ReadEffect
      ): List[EventDraft] =
        List(
          Cron.every(1.minute, groupKey = "daily-report")(
            EventDraft.EntityCreated(
              EntityName("member"),
              Map("name" -> Json.fromString("cron-created"))
            )
          )
        )

    for
      path <- IO(JFiles.createTempFile("runtime-cron-dedupe-migration-", ".db"))
      baseOpts = RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = path,
        entities = List(memberDef, postDef),
        ports = ()
      )
      migrationOpts = baseOpts.copy(migrations = List(ScheduleDuplicateCron))
      _ <- Runtime.create(baseOpts).use { rt =>
        rt.append(
          Cron.every(1.minute, groupKey = "daily-report")(
            EventDraft.EntityCreated(
              EntityName("member"),
              Map("name" -> Json.fromString("cron-created"))
            )
          )
        )
      }
      _ <- Runtime.create(migrationOpts).use { rt =>
        for state <- rt.state
        yield
          val cronJobs = state.trackedJobs.ofType(BuiltInJobTypes.CronExecution).all
          assertEquals(cronJobs.map(_.groupKey), List("daily-report"))
          assert(Runtime.appliedMigrationNames(state).contains(ScheduleDuplicateCron.name))
      }
    yield ()
  }

  test("appendBatch: tempid in refOverride is substituted with a real UUIDv7 ref") {
    for
      opts <- freshOpts()
      _ <- Runtime.create(opts).use { rt =>
        val temp = RefTo.temp[Any]()
        val draft = EventDraft.EntityCreated(
          EntityName("member"),
          Map("name" -> Json.fromString("Alice")),
          refOverride = Some(temp)
        )
        for events <- rt.appendBatch(List(draft))
        yield
          val ref = events.head match
            case ec: Event.EntityCreated => ec.ref
            case other => fail(s"expected EntityCreated, got $other")
          // UUIDv7 string is 36 chars (8-4-4-4-12 hex). The substitution must NOT have
          // left any tempid / sentinel values in place.
          assert(ref.value.length == 36, s"expected UUIDv7-shaped ref, got '${ref.value}'")
          assert(!ref.value.startsWith("local:"), "should not be an optimistic local: ref")
      }
    yield ()
  }

  test("appendBatch: drafts sharing the same TempRef instance resolve to the same Ref") {
    for
      opts <- freshOpts()
      _ <- Runtime.create(opts).use { rt =>
        // Identity-keying invariant: every occurrence of the same TempRef instance in a batch
        // must end up with the same final Ref after substitution, and a distinct TempRef must
        // map to a distinct Ref. The writer rejects two creates at the same ref (that would be
        // an id collision), so the shared occurrences are one parent-create plus two children
        // whose FK field carries the parent's tempid sentinel.
        val sharedTemp = RefTo.temp[Any]()
        val otherTemp = RefTo.temp[Any]()
        val sharedSentinelId = sharedTemp match
          case RefTarget.Pending(t) => t.sentinelId
          case RefTarget.Resolved(_) => fail("expected Pending from RefTo.temp")
        val sharedSentinelJson =
          Json.obj(RefTarget.SentinelKey -> Json.fromString(sharedSentinelId))
        val drafts = List(
          EventDraft.EntityCreated(
            EntityName("member"),
            Map("name" -> Json.fromString("A")),
            refOverride = Some(sharedTemp)
          ),
          EventDraft.EntityCreated(
            EntityName("post"),
            Map("title" -> Json.fromString("P1"), "author" -> sharedSentinelJson)
          ),
          EventDraft.EntityCreated(
            EntityName("post"),
            Map("title" -> Json.fromString("P2"), "author" -> sharedSentinelJson)
          ),
          EventDraft.EntityCreated(
            EntityName("member"),
            Map("name" -> Json.fromString("C")),
            refOverride = Some(otherTemp)
          )
        )
        for events <- rt.appendBatch(drafts)
        yield
          val created = events.collect { case ec: Event.EntityCreated => ec }
          assertEquals(created.size, 4)
          val memberRef = created(0).ref
          val authors = List(created(1), created(2)).map(_.data("author").asString)
          assertEquals(
            authors,
            List(Some(memberRef.value), Some(memberRef.value)),
            "every occurrence of sharedTemp must resolve to the same Ref"
          )
          assert(created(3).ref != memberRef, "distinct TempRef must map to distinct Refs")
          assert(
            created.forall(_.ref.value.length == 36),
            s"all refs should be UUIDv7-shaped, got ${created.map(_.ref.value)}"
          )
      }
    yield ()
  }

  test("appendBatch: tempid in BOTH refOverride and child data resolves to one Ref") {
    for
      opts <- freshOpts()
      _ <- Runtime.create(opts).use { rt =>
        // The end-to-end pattern: parent's refOverride and child's FK field carry the same
        // tempid (via shared sentinelId). After substitution, parent.id == post.author.
        val temp = RefTo.temp[Any]()
        // Manually construct the sentinel JSON to simulate what the input shape's encoder
        // emits for a Pending tempid. Production code goes through the encoder, but the
        // wire shape is what TempidSubstitution operates on.
        val sentinelId = temp match
          case RefTarget.Pending(t) => t.sentinelId
          case RefTarget.Resolved(_) => fail("expected Pending from RefTo.temp")
        val sentinelJson =
          Json.obj(RefTarget.SentinelKey -> Json.fromString(sentinelId))
        val drafts = List(
          EventDraft.EntityCreated(
            EntityName("member"),
            Map("name" -> Json.fromString("Alice")),
            refOverride = Some(temp)
          ),
          EventDraft.EntityCreated(
            EntityName("post"),
            Map(
              "title" -> Json.fromString("Hello"),
              "author" -> sentinelJson
            )
          )
        )
        for events <- rt.appendBatch(drafts)
        yield
          val (memberRef, postAuthor) = events match
            case List(u: Event.EntityCreated, p: Event.EntityCreated) =>
              (u.ref, p.data("author"))
            case other => fail(s"expected 2 EntityCreated, got $other")
          assertEquals(
            postAuthor.asString,
            Some(memberRef.value),
            "post.author must resolve to the same UUIDv7 ref the member got from refOverride"
          )
          assert(
            !postAuthor.toString.contains(RefTarget.SentinelKey),
            s"sentinel key must not survive substitution; got: $postAuthor"
          )
      }
    yield ()
  }

  test("appendBatch: persisted JSONL never contains tempid sentinels") {
    for
      opts <- freshOpts()
      _ <- Runtime.create(opts).use { rt =>
        val temp = RefTo.temp[Any]()
        val sentinelId = temp match
          case RefTarget.Pending(t) => t.sentinelId
          case RefTarget.Resolved(_) => fail("expected Pending")
        val sentinelJson =
          Json.obj(RefTarget.SentinelKey -> Json.fromString(sentinelId))
        val drafts = List(
          EventDraft.EntityCreated(
            EntityName("member"),
            Map("name" -> Json.fromString("Alice")),
            refOverride = Some(temp)
          ),
          EventDraft.EntityCreated(
            EntityName("post"),
            Map("title" -> Json.fromString("Hi"), "author" -> sentinelJson)
          )
        )
        for
          _ <- rt.appendBatch(drafts)
          // Raw persisted payloads, not decoded events — the assertion is about what hit disk.
          payloads <- EventStore.readAllPayloads(opts.dbPath)
          asText = payloads.mkString("\n")
        yield assert(
          !asText.contains(RefTarget.SentinelKey),
          s"persisted log must not contain '${RefTarget.SentinelKey}' — substitution must run " +
            "before append. Log content:\n$asText"
        )
      }
    yield ()
  }

  test("appendBatch: cron template resolves outer-batch sentinels, preserves template-own ones") {
    for
      opts <- freshOpts()
      _ <- Runtime.create(opts).use { rt =>
        val outerTemp = RefTo.temp[Any]()
        val outerSentinelId = outerTemp match
          case RefTarget.Pending(t) => t.sentinelId
          case RefTarget.Resolved(_) => fail("expected Pending")
        val ownTemp = RefTo.temp[Any]()
        val ownSentinelId = ownTemp match
          case RefTarget.Pending(t) => t.sentinelId
          case RefTarget.Resolved(_) => fail("expected Pending")
        val drafts = List(
          EventDraft.EntityCreated(
            EntityName("member"),
            Map("name" -> Json.fromString("Alice")),
            refOverride = Some(outerTemp)
          ),
          EventDraft.CronScheduled(
            // The template creates a fresh post each fire (ownTemp must survive scheduling so
            // every execution remints it) whose author is the member created by THIS batch
            // (outerSentinelId must be resolved to the member's permanent ref at scheduling
            // time — structured `$marcelTempRef` form).
            drafts = List(
              EventDraft.EntityCreated(
                EntityName("post"),
                Map(
                  "title" -> Json.fromString("digest"),
                  "author" -> Json.obj(RefTarget.SentinelKey -> Json.fromString(outerSentinelId))
                ),
                refOverride = Some(ownTemp)
              )
            ),
            firstRunAt = Instant.ofEpochMilli(Long.MaxValue),
            intervalMs = 60000L
          )
        )
        for events <- rt.appendBatch(drafts)
        yield
          val memberRef = events
            .collectFirst { case ec: Event.EntityCreated => ec.ref }
            .getOrElse(fail("expected EntityCreated"))
          val cronJob = events
            .collectFirst { case jr: Event.JobRequested => jr }
            .getOrElse(fail("expected JobRequested for the cron"))
          val payloadText = cronJob.payload.noSpaces
          assert(
            payloadText.contains(memberRef.value),
            s"outer-batch sentinel must resolve to the member's real ref in the template: $payloadText"
          )
          assert(
            !payloadText.contains(outerSentinelId),
            s"outer-batch sentinel must not survive in the template: $payloadText"
          )
          assert(
            payloadText.contains(ownSentinelId),
            s"template-own sentinel must be preserved for per-fire reminting: $payloadText"
          )
      }
    yield ()
  }

  test("appendBatch: cascade expands EntityDeleted for parent into child deletes") {
    // Build a dedicated runtime with cascade on post.author so deleting the member takes its
    // posts along. The default `freshOpts()` uses `Restrict` (the default for required refs);
    // we override here just for this test.
    val cascadingPostDef = EntityDef[Json](
      name = EntityName("post"),
      fields = Map(
        "title" -> FieldDef.Str(required = true),
        "author" -> FieldDef.Ref(
          required = true,
          entity = EntityName("member"),
          onDelete = OnDeleteRule.Cascade
        )
      )
    )
    val tmpOpts = IO(JFiles.createTempFile("cascade-spec-", ".db")).map { p =>
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = p,
        entities = List(memberDef, cascadingPostDef),
        ports = (),
        handlers = List(CreateMember)
      )
    }
    for
      opts <- tmpOpts
      _ <- Runtime.create(opts).use { rt =>
        for
          createEvents <- rt.appendBatch(
            List(
              EventDraft
                .EntityCreated(EntityName("member"), Map("name" -> Json.fromString("Alice")))
            )
          )
          memberRef = createEvents.head match
            case ec: Event.EntityCreated => ec.ref
            case other => fail(s"expected EntityCreated, got $other")
          _ <- rt.appendBatch(
            List(
              EventDraft.EntityCreated(
                EntityName("post"),
                Map(
                  "title" -> Json.fromString("hi"),
                  "author" -> Json.fromString(memberRef.value)
                )
              )
            )
          )
          deleteEvents <- rt
            .appendBatch(List(EventDraft.EntityDeleted(EntityName("member"), memberRef)))
          db <- rt.state
        yield
          val deleted = deleteEvents.collect { case ed: Event.EntityDeleted =>
            ed.entity.value -> ed.ref.value
          }.toSet
          assertEquals(deleted.map(_._1), Set("member", "post"))
          assertEquals(db.getOrElse(EntityName("member"), Map.empty).size, 0)
          assertEquals(db.getOrElse(EntityName("post"), Map.empty).size, 0)
      }
    yield ()
  }

  test("appendBatch: restrict (default for required ref) raises CommandRejectedError") {
    // Default policy on `post.author` (a required ref) is `Restrict`. Deleting the referenced
    // member must fail loudly with REFS_EXIST and nothing persisted.
    for
      opts <- freshOpts()
      _ <- Runtime.create(opts).use { rt =>
        for
          createEvents <- rt.appendBatch(
            List(
              EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("Bob")))
            )
          )
          memberRef = createEvents.head match
            case ec: Event.EntityCreated => ec.ref
            case other => fail(s"expected EntityCreated, got $other")
          _ <- rt.appendBatch(
            List(
              EventDraft.EntityCreated(
                EntityName("post"),
                Map(
                  "title" -> Json.fromString("hi"),
                  "author" -> Json.fromString(memberRef.value)
                )
              )
            )
          )
          attempt <- rt
            .appendBatch(List(EventDraft.EntityDeleted(EntityName("member"), memberRef)))
            .attempt
          db <- rt.state
        yield
          assert(attempt.isLeft, s"expected Left from cascade Restrict, got $attempt")
          attempt.left.foreach {
            case CommandRejectedError(errors) =>
              assertEquals(errors.size, 1)
              assertEquals(OperationError.code(errors.head), "REFS_EXIST")
            case other => fail(s"expected CommandRejectedError, got $other")
          }
          // Member still exists; post still exists. Restrict blocked the whole batch.
          assertEquals(db.getOrElse(EntityName("member"), Map.empty).size, 1)
          assertEquals(db.getOrElse(EntityName("post"), Map.empty).size, 1)
      }
    yield ()
  }

  test("cascade is persisted (not re-derived on replay): new runtime over same log matches") {
    // The design's central invariant — cascade is a write-time rule, not a projection rule.
    // The expanded events are persisted; replay just calls applyEvent and never re-expands.
    // Without this property, every restart would double-apply (or, if policy changed between
    // versions, behave differently than the original write).
    val cascadingPostDef = EntityDef[Json](
      name = EntityName("post"),
      fields = Map(
        "title" -> FieldDef.Str(required = true),
        "author" -> FieldDef.Ref(
          required = true,
          entity = EntityName("member"),
          onDelete = OnDeleteRule.Cascade
        )
      )
    )
    val makeOpts = (p: java.nio.file.Path) =>
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = p,
        entities = List(memberDef, cascadingPostDef),
        ports = (),
        handlers = List(CreateMember)
      )
    for
      logPath <- IO(JFiles.createTempFile("cascade-replay-", ".db"))
      // Round 1: create member + post, then delete member (cascades to post).
      stateAfterDelete <- Runtime.create(makeOpts(logPath)).use { rt =>
        for
          create <- rt.appendBatch(
            List(
              EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("A")))
            )
          )
          memberRef = create.head match
            case ec: Event.EntityCreated => ec.ref
            case other => fail(s"unexpected: $other")
          _ <- rt.appendBatch(
            List(
              EventDraft.EntityCreated(
                EntityName("post"),
                Map(
                  "title" -> Json.fromString("hi"),
                  "author" -> Json.fromString(memberRef.value)
                )
              )
            )
          )
          _ <- rt.appendBatch(List(EventDraft.EntityDeleted(EntityName("member"), memberRef)))
          db <- rt.state
        yield rowsInMemory(db)
      }
      // Replay never expands; the log already holds the cascaded delete.
      stateAfterReplay <- Runtime.create(makeOpts(logPath)).use(_.state.map(rowsInMemory))
      logEvents <- EventStore.readAll(logPath)
    yield
      assertEquals(stateAfterReplay, stateAfterDelete, "replay must reach the same state")
      // Sanity check: log must contain two EntityDeleted events (member + cascaded post).
      val deletes = logEvents.collect { case ed: Event.EntityDeleted =>
        ed.entity.value
      }.toSet
      assertEquals(deletes, Set("member", "post"))
  }

  test("invoke: handler emitting EntityDeleted triggers cascade via processFresh") {
    // Confirms the cascade wiring in `processFresh` (the command path) — separate from the
    // `appendBatch` site. A custom handler emits EntityDeleted directly; restrict default on
    // post.author should fan it into a CommandRejected.
    final case class DeleteMemberArgsT(userId: String) derives Codec.AsObject

    object DeleteMemberSpec extends CommandSpec[Any, Unit, DeleteMemberArgsT, Unit]:
      override val name = CommandName("delete_user")
      def access: AccessRule[Any, Unit, DeleteMemberArgsT, Unit] =
        AccessRule.public[Any, DeleteMemberArgsT]
      def validate(args: DeleteMemberArgsT, db: TypedDb[Any], clock: Clock) = Nil
      def optimisticHint(args: DeleteMemberArgsT, db: TypedDb[Any]) =
        List(EventDraft.EntityDeleted(EntityName("member"), Ref(args.userId)))

    object DeleteMemberHandler
        extends CommandHandler[Any, Unit, Any, DeleteMemberArgsT, Unit](DeleteMemberSpec):
      def handle(args: DeleteMemberArgsT, proof: Unit, ports: Any)(using
          db: TypedDb[Any]
      ): Either[OperationError, List[EventDraft]] =
        Right(List(EventDraft.EntityDeleted(EntityName("member"), Ref(args.userId))))

    for
      opts <- freshOpts(handlers = List(CreateMember, DeleteMemberHandler))
      _ <- Runtime.create(opts).use { rt =>
        for
          create <- rt.appendBatch(
            List(
              EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("A")))
            )
          )
          memberRef = create.head match
            case ec: Event.EntityCreated => ec.ref
            case other => fail(s"unexpected: $other")
          _ <- rt.appendBatch(
            List(
              EventDraft.EntityCreated(
                EntityName("post"),
                Map(
                  "title" -> Json.fromString("hi"),
                  "author" -> Json.fromString(memberRef.value)
                )
              )
            )
          )
          // Invoke the delete command — should fail with REFS_EXIST because post.author is
          // a required ref → default Restrict.
          attempt <- rt
            .invoke(
              DeleteMemberHandler,
              DeleteMemberArgsT(memberRef.value),
              clientReqId = ClientReqId("rid-delete-member")
            )
            .attempt
          db <- rt.state
          log <- EventStore.readAll(opts.dbPath)
        yield
          assert(attempt.isLeft, s"expected CommandRejectedError, got $attempt")
          attempt.left.foreach {
            case CommandRejectedError(errors) =>
              assertEquals(errors.size, 1)
              assertEquals(OperationError.code(errors.head), "REFS_EXIST")
            case other => fail(s"expected CommandRejectedError, got $other")
          }
          // Restrict rejection must take the same path as a handler-Left or uniqueness
          // violation: log contains a CommandRejected event (not the EntityDeleted), and
          // entity state is untouched.
          assertEquals(db.getOrElse(EntityName("member"), Map.empty).size, 1)
          assertEquals(db.getOrElse(EntityName("post"), Map.empty).size, 1)
          val hasRejected = log.exists {
            case _: Event.CommandRejected => true
            case _ => false
          }
          assert(hasRejected, "log must contain a CommandRejected for the failed delete")
      }
    yield ()
  }

  test("appendBatch: writer rejects the batch (e.g. unknown entity) -> nothing persisted") {
    for
      opts <- freshOpts()
      _ <- Runtime.create(opts).use { rt =>
        val bad = List(EventDraft.EntityCreated(EntityName("ghost"), Map.empty))
        for
          attempt <- rt.appendBatch(bad).attempt
          afterDb <- rt.state
          afterLog <- EventStore.readAll(opts.dbPath)
        yield
          assert(attempt.isLeft, s"expected Left, got $attempt")
          assertEquals(afterDb.filter(_._2.nonEmpty), Map.empty: RawDb)
          assertEquals(afterLog, List.empty[Event])
      }
    yield ()
  }

  // Causation chain through invoke

  test("invoke: every consequent event carries causation = CommandInvoked.envelope.id") {
    for
      opts <- freshOpts()
      _ <- Runtime.create(opts).use { rt =>
        for events <- rt
            .invoke(CreateMember, CreateMemberArgs("Alice"), clientReqId = ClientReqId("rid-1"))
        yield
          val cmdEvent = events.head match
            case ci: Event.CommandInvoked => ci
            case other => fail(s"first event of invoke must be CommandInvoked, got $other")
          val cmdId = cmdEvent.envelope.id
          val consequents = events.tail
          assert(consequents.nonEmpty, "expected at least 1 consequent")
          assert(
            consequents.forall(_.envelope.causation.contains(CausationId(cmdId.value))),
            s"consequents must carry causation=$cmdId, got ${consequents.map(_.envelope.causation)}"
          )
          assert(
            consequents.forall(_.envelope.txn == cmdEvent.envelope.txn),
            "consequents must share the command's txn"
          )
      }
    yield ()
  }

  test("invoke: writer fails on consequents -> CommandRejected persisted, no state change") {
    // Handler returns a draft for an entity that doesn't exist in opts. The structural failure
    // takes the same path as a handler-`Left` or uniqueness violation: the planned events are
    // replaced by a single `CommandRejected`, which IS persisted (so dedup + replay work) while
    // no entity state is mutated.
    object BadSpec extends CommandSpec[Any, Unit, CreateMemberArgs, Unit]:
      override val name = CommandName("bad")
      def access: AccessRule[Any, Unit, CreateMemberArgs, Unit] =
        AccessRule.public[Any, CreateMemberArgs]
      def validate(args: CreateMemberArgs, db: TypedDb[Any], clock: Clock) = Nil
      def optimisticHint(args: CreateMemberArgs, db: TypedDb[Any]) =
        List(EventDraft.EntityCreated(EntityName("ghost"), Map.empty))

    object BadHandler extends CommandHandler[Any, Unit, Any, CreateMemberArgs, Unit](BadSpec):
      def handle(args: CreateMemberArgs, proof: Unit, ports: Any)(using
          db: TypedDb[Any]
      ): Either[OperationError, List[EventDraft]] =
        Right(List(EventDraft.EntityCreated(EntityName("ghost"), Map.empty)))

    for
      opts <- freshOpts(handlers = List(BadHandler))
      _ <- Runtime.create(opts).use { rt =>
        for
          attempt <- rt
            .invoke(BadHandler, CreateMemberArgs("X"), clientReqId = ClientReqId("rid-1"))
            .attempt
          db <- rt.state
          log <- EventStore.readAll(opts.dbPath)
        yield
          assert(attempt.isLeft, s"expected Left, got $attempt")
          attempt.left.foreach {
            case CommandRejectedError(errors) =>
              assertEquals(errors.map(OperationError.code), List("UNKNOWN_ENTITY"))
            case other => fail(s"expected CommandRejectedError, got $other")
          }
          assertEquals(db.filter(_._2.nonEmpty), Map.empty: RawDb)
          assertEquals(log.size, 1, s"expected one CommandRejected event, got ${log.size}")
          log.head match
            case rej: Event.CommandRejected =>
              assertEquals(rej.errors.map(OperationError.code), List("UNKNOWN_ENTITY"))
            case other => fail(s"expected CommandRejected, got $other")
      }
    yield ()
  }

  test("invoke: command handlers cannot return framework-internal drafts") {
    object BadInternalSpec extends CommandSpec[Any, Unit, CreateMemberArgs, Unit]:
      override val name = CommandName("bad_internal")
      def access: AccessRule[Any, Unit, CreateMemberArgs, Unit] =
        AccessRule.public[Any, CreateMemberArgs]
      def validate(args: CreateMemberArgs, db: TypedDb[Any], clock: Clock) = Nil
      def optimisticHint(args: CreateMemberArgs, db: TypedDb[Any]) = Nil

    object BadInternalHandler
        extends CommandHandler[Any, Unit, Any, CreateMemberArgs, Unit](BadInternalSpec):
      def handle(args: CreateMemberArgs, proof: Unit, ports: Any)(using
          db: TypedDb[Any]
      ): Either[OperationError, List[EventDraft]] =
        Right(List(internalJobAttemptedDraft))

    for
      opts <- freshOpts(handlers = List(BadInternalHandler))
      _ <- Runtime.create(opts).use { rt =>
        for
          attempt <- rt
            .invoke(
              BadInternalHandler,
              CreateMemberArgs("X"),
              clientReqId = ClientReqId("rid-internal")
            )
            .attempt
          log <- EventStore.readAll(opts.dbPath)
        yield
          attempt.left.foreach {
            case CommandRejectedError(errors) =>
              assertEquals(errors.map(OperationError.code), List("INTERNAL_EVENT_DRAFT"))
            case other => fail(s"expected CommandRejectedError, got $other")
          }
          assert(attempt.isLeft, s"expected Left, got $attempt")
          assertEquals(log.size, 1, s"expected one CommandRejected event, got ${log.size}")
          log.head match
            case rej: Event.CommandRejected =>
              assertEquals(rej.errors.map(OperationError.code), List("INTERNAL_EVENT_DRAFT"))
            case other => fail(s"expected CommandRejected, got $other")
      }
    yield ()
  }

  // state / snapshot / cursor

  test("snapshot: cursor advances to last event id on every append") {
    for
      opts <- freshOpts()
      _ <- Runtime.create(opts).use { rt =>
        for
          (db0, c0) <- rt.snapshot
          event1 <- rt.append(
            EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("A")))
          )
          (db1, c1) <- rt.snapshot
          event2 <- rt.append(
            EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("B")))
          )
          (_, c2) <- rt.snapshot
        yield
          assertEquals(db0.filter(_._2.nonEmpty), Map.empty: RawDb)
          assertEquals(c0, EventId.logStart)
          assertEquals(c1, event1.envelope.id)
          assertEquals(c2, event2.envelope.id)
          assertEquals(db1.getOrElse(EntityName("member"), Map.empty).size, 1)
      }
    yield ()
  }

  // viewState(lens)

  test("viewState applies entity + field renames; state() returns originals") {
    for
      opts <- freshOpts()
      _ <- Runtime.create(opts).use { rt =>
        val lens = Lens(
          entityRenames = Map(EntityName("member") -> EntityName("person")),
          fieldRenames = Map(EntityName("member") -> Map("name" -> "fullName"))
        )
        for
          _ <- rt.append(
            EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("Alice")))
          )
          original <- rt.state
          renamed <- rt.viewState(lens)
        yield
          assert(original.contains(EntityName("member")))
          assert(!original.contains(EntityName("person")))
          assert(original(EntityName("member")).values.head.contains("name"))

          assert(renamed.contains(EntityName("person")))
          assert(!renamed.contains(EntityName("member")))
          val inst = renamed(EntityName("person")).values.head
          assert(inst.contains("fullName"))
          assert(!inst.contains("name"))
      }
    yield ()
  }

  // subscribe()

  test("subscribe delivers Commit{events, before, after} in append order") {
    for
      opts <- freshOpts()
      _ <- Runtime.create(opts).use { rt =>
        rt.subscribe().use { stream =>
          for
            fiber <- stream.take(2).compile.toList.start
            // No sleep needed: subscribe() uses Topic.subscribeAwait, which registers the subscriber
            // (and its buffer) at Resource ACQUIRE — before this `.use` body runs — so the commits
            // from the appends below are buffered even if the consumer fiber hasn't pulled yet.
            _ <- rt.append(
              EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("A")))
            )
            _ <- rt.append(
              EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("B")))
            )
            commits <- fiber.joinWithNever
          yield
            assertEquals(commits.size, 2)
            assertEquals(commits(0).before.getOrElse(EntityName("member"), Map.empty).size, 0)
            assertEquals(commits(0).after.getOrElse(EntityName("member"), Map.empty).size, 1)
            assertEquals(commits(1).before.getOrElse(EntityName("member"), Map.empty).size, 1)
            assertEquals(commits(1).after.getOrElse(EntityName("member"), Map.empty).size, 2)
        }
      }
    yield ()
  }

  // Replay reconstruction

  test("replay: a fresh Runtime on the same logPath reconstructs identical state") {
    for
      opts <- freshOpts()
      // Phase 1 — write events
      _ <- Runtime.create(opts).use { rt =>
        for
          _ <- rt.append(
            EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("A")))
          )
          _ <- rt.append(
            EventDraft.EntityCreated(EntityName("member"), Map("name" -> Json.fromString("B")))
          )
        yield ()
      }
      // Phase 2 — fresh runtime, must re-derive the same Db
      _ <- Runtime.create(opts).use { rt =>
        for db <- rt.state
        yield assertEquals(db.getOrElse(EntityName("member"), Map.empty).size, 2)
      }
    yield ()
  }
