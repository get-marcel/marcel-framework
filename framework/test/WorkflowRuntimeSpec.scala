package marcel.test

import java.time.Instant

import cats.effect.IO
import io.circe.{Codec, Json}
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.values.*
import marcel.test.AppAccessFixtures.seedMember
import marcel.events.{EventCtx, OnTransition}
import marcel.jobs.JobError
import marcel.effects.{Clock, CommandPortRegistry}

import java.nio.file.Files as JFiles
import munit.CatsEffectSuite
import scala.concurrent.duration.*

/** Runtime integration for workflow state machines. Declaring a `Transitions` machine publishes NO
  * wire commands — a transition is reachable only through a handler the app registers explicitly
  * (opt-in via `Handler(Doc.submit.command)` / `pureHandler(Doc.submit.command)`). Covered here: no
  * derived registration, opt-in enforcement (edge pre-flight + access), the transition name on the
  * persisted event, writer enforcement against generic update commands (the bypass test), and the
  * boot backstop.
  */
class WorkflowRuntimeSpec extends CatsEffectSuite:

  import DocFixtures.*

  private val actorRef = RefTo[User]("019e2188-aaaa-7000-8000-actor000001")

  private def freshOpts: IO[RuntimeOptions[Unit, Unit, Unit]] =
    IO(JFiles.createTempFile("workflow-runtime-spec-", ".db")).map { p =>
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = p,
        entities = List(MarcelEntity.of[Doc]),
        ports = (),
        // Transition handlers are OPT-IN app registrations. `archive` deliberately has none —
        // its edge stays unreachable by wire (see the unknown-command test).
        handlers =
          List(CreateDocHandler, UpdateDocHandler, SubmitHandler, PublishHandler, CancelHandler)
      )
    }

  private def seedActor(logPath: java.nio.file.Path): IO[Unit] =
    val user = User(
      id = actorRef,
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      email = Email.unsafe("actor@example.com"),
      isActive = true,
      scopes = PermissionScopes.empty
    )
    seedMember(logPath, user)

  private def createDoc(runtime: Runtime[IO, Unit, Unit, Unit]): IO[Ref] =
    runtime
      .invoke(CreateDocHandler, CreateDocCommand("spec"), clientReqId = ClientReqId("create-1"))
      .map(_.collectFirst { case e: Event.EntityCreated => e.ref }.get)

  private def rejectionCodes(attempt: Either[Throwable, ?]): List[String] =
    attempt match
      case Left(err: CommandRejectedError) => err.errors.map(OperationError.code)
      case other => fail(s"expected CommandRejectedError, got $other")

  test("declaring a workflow publishes no wire commands — unregistered transitions are unknown"):
    for
      opts <- freshOpts
      _ <- Runtime
        // No transition handlers registered at all: even `submit` must be unknown.
        .create(opts.copy(handlers = List(CreateDocHandler)))
        .use { runtime =>
          for
            ref <- createDoc(runtime)
            attempt <- runtime
              .invokeByName(
                CommandName("DocSubmitCommand"),
                Json.obj("id" -> Json.fromString(ref.value)),
                clientReqId = ClientReqId("ghost-1")
              )
              .attempt
          yield attempt match
            case Left(err: UnknownCommandError) =>
              assertEquals(err.command, CommandName("DocSubmitCommand"))
            case other => fail(s"expected UnknownCommandError, got $other")
        }
    yield ()

  test("a transition without an opt-in handler has no endpoint even when others are registered"):
    for
      opts <- freshOpts
      _ <- seedActor(opts.dbPath)
      _ <- Runtime.create(opts).use { runtime =>
        for
          ref <- createDoc(runtime)
          attempt <- runtime
            .invokeByName(
              CommandName("DocArchiveCommand"),
              Json.obj("id" -> Json.fromString(ref.value)),
              actor = Some(actorRef),
              clientReqId = ClientReqId("archive-1")
            )
            .attempt
        yield attempt match
          case Left(err: UnknownCommandError) =>
            assertEquals(err.command, CommandName("DocArchiveCommand"))
          case other => fail(s"expected UnknownCommandError, got $other")
      }
    yield ()

  test("opt-in transition handler moves the row and records the transition name"):
    for
      opts <- freshOpts
      _ <- seedActor(opts.dbPath)
      _ <- Runtime.create(opts).use { runtime =>
        for
          ref <- createDoc(runtime)
          events <- runtime.invokeByName(
            CommandName("DocSubmitCommand"),
            Json.obj("id" -> Json.fromString(ref.value)),
            actor = Some(actorRef),
            clientReqId = ClientReqId("submit-1")
          )
          db <- runtime.state
        yield
          val update = events.collectFirst { case e: Event.FieldUpdated => e }.get
          assertEquals(update.transition, Some("submit"))
          assertEquals(update.data.get("status"), Some(Json.fromString("Review")))
          val row = db(EntityName("doc"))(ref)
          assertEquals(row.get("status"), Some(Json.fromString("Review")))
      }
    yield ()

  test("one opt-in command accepts every source of a multi-source transition"):
    def cancel(afterSubmit: Boolean, request: String): IO[Unit] =
      freshOpts.flatMap { opts =>
        seedActor(opts.dbPath) *> Runtime.create(opts).use { runtime =>
          for
            ref <- createDoc(runtime)
            _ <-
              if afterSubmit then
                runtime
                  .invokeByName(
                    CommandName("DocSubmitCommand"),
                    Json.obj("id" -> Json.fromString(ref.value)),
                    actor = Some(actorRef),
                    clientReqId = ClientReqId(s"$request-submit")
                  )
                  .void
              else IO.unit
            events <- runtime.invokeByName(
              CommandName("DocCancelCommand"),
              Json.obj("id" -> Json.fromString(ref.value)),
              actor = Some(actorRef),
              clientReqId = ClientReqId(request)
            )
          yield
            val update = events.collectFirst { case event: Event.FieldUpdated => event }.get
            assertEquals(update.transition, Some("cancel"))
            assertEquals(update.data.get("status"), Some(Json.fromString("Archived")))
        }
      }

    cancel(afterSubmit = false, "cancel-draft") *> cancel(afterSubmit = true, "cancel-review")

  test("opt-in handler pre-flight rejects an illegal transition with ILLEGAL_TRANSITION"):
    for
      opts <- freshOpts
      _ <- seedActor(opts.dbPath)
      _ <- Runtime.create(opts).use { runtime =>
        for
          ref <- createDoc(runtime)
          attempt <- runtime
            .invokeByName(
              CommandName("DocPublishCommand"),
              Json.obj("id" -> Json.fromString(ref.value)),
              actor = Some(actorRef),
              clientReqId = ClientReqId("publish-1")
            )
            .attempt
        yield assertEquals(rejectionCodes(attempt), List("ILLEGAL_TRANSITION"))
      }
    yield ()

  test("transition access defaults to authenticated: an anonymous caller gets REQUIRES_LOGIN"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          ref <- createDoc(runtime)
          attempt <- runtime
            .invokeByName(
              CommandName("DocSubmitCommand"),
              Json.obj("id" -> Json.fromString(ref.value)),
              clientReqId = ClientReqId("submit-anon")
            )
            .attempt
        yield assertEquals(rejectionCodes(attempt), List("REQUIRES_LOGIN"))
      }
    yield ()

  test("generic update command cannot bypass the machine — writer rejects the illegal patch"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          ref <- createDoc(runtime)
          attempt <- runtime
            .invoke(
              UpdateDocHandler,
              UpdateDocCommand(ref.value, "Published"),
              clientReqId = ClientReqId("sneaky-1")
            )
            .attempt
          db <- runtime.state
        yield
          assertEquals(rejectionCodes(attempt), List("ILLEGAL_TRANSITION"))
          assertEquals(
            db(EntityName("doc"))(ref).get("status"),
            Some(Json.fromString("Draft"))
          )
      }
    yield ()

  test("generic update command following a legal edge passes (no transition name recorded)"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          ref <- createDoc(runtime)
          events <- runtime.invoke(
            UpdateDocHandler,
            UpdateDocCommand(ref.value, "Review"),
            clientReqId = ClientReqId("legal-1")
          )
        yield
          val update = events.collectFirst { case e: Event.FieldUpdated => e }.get
          assertEquals(update.transition, None)
          assertEquals(update.data.get("status"), Some(Json.fromString("Review")))
      }
    yield ()

  test("OnTransition reaction fires asynchronously after the transition is persisted"):
    def waitUntil(runtime: Runtime[IO, Unit, Unit, Unit], left: Int)(
        p: RawDb => Boolean
    ): IO[Unit] =
      runtime.state.flatMap { db =>
        if p(db) then IO.unit
        else if left <= 0 then IO.raiseError(new AssertionError("reaction never fired"))
        else IO.sleep(50.millis) *> waitUntil(runtime, left - 1)(p)
      }
    for
      opts <- freshOpts
      _ <- seedActor(opts.dbPath)
      _ <- Runtime
        .create(opts.copy(eventHandlers = List(SubmitReaction)))
        .use { runtime =>
          for
            ref <- createDoc(runtime)
            _ <- runtime.invokeByName(
              CommandName("DocSubmitCommand"),
              Json.obj("id" -> Json.fromString(ref.value)),
              actor = Some(actorRef),
              clientReqId = ClientReqId("submit-react-1")
            )
            _ <- waitUntil(runtime, 100) { db =>
              db(EntityName("doc"))(ref).get("title").contains(Json.fromString("REACTED"))
            }
          yield ()
        }
    yield ()

  test("non-command write paths are enforced too: direct append of an illegal transition"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          ref <- createDoc(runtime)
          attempt <- runtime
            .append(
              EventDraft.FieldUpdated(
                EntityName("doc"),
                ref,
                Map("status" -> Json.fromString("Published"))
              )
            )
            .attempt
        yield assertEquals(rejectionCodes(attempt), List("ILLEGAL_TRANSITION"))
      }
    yield ()

  test("boot backstop: a replayed row in a state the machine never mentions fails boot loudly"):
    for
      opts <- freshOpts
      // Write the offending row straight into the log — replay does not re-validate, which is
      // exactly why the boot backstop exists.
      _ <- EventStore
        .open(opts.dbPath)
        .use(
          _.append(
            List(
              Event.EntityCreated(
                EventEnvelope(EventId("01-limbo"), Instant.EPOCH, TxnId("txn-limbo"), None),
                EntityName("doc"),
                Ref("d-limbo"),
                Map(
                  "title" -> Json.fromString("ghost"),
                  "status" -> Json.fromString("Limbo")
                ),
                Version(1)
              )
            )
          )
        )
      attempt <- Runtime.create(opts).use(_ => IO.unit).attempt
    yield attempt match
      case Left(err) => assert(err.getMessage.contains("Limbo"), err.getMessage)
      case Right(_) => fail("expected boot to fail on the unmentioned state")

  test("typed and stringly transition refs resolve to the reserved command spec"):
    assertEquals(Doc.submit.command.name, CommandName("DocSubmitCommand"))
    assertEquals(Doc.workflow.command("submit").name, CommandName("DocSubmitCommand"))
    val ex = intercept[IllegalArgumentException](Doc.workflow.command("aprove"))
    assert(ex.getMessage.contains("no transition named 'aprove'"), ex.getMessage)

  test("OnTransition on an undeclared transition fails at construction, not silently never fires"):
    // The subscription is by name, so a reaction spelling an edge the machine does not declare
    // would wait forever for an event nobody emits — the failure mode splitting one edge into
    // parallel named edges makes easy to hit.
    val stale = transition[Doc, DocStatus]("cancel", from = DocStatus.Draft, to = DocStatus.Review)
    val ex = intercept[IllegalArgumentException] {
      new OnTransition[Doc, Unit](stale):
        def onTransition(row: Doc, ctx: EventCtx, ports: Unit)(using
            db: TypedDb[Any],
            cap: marcel.effects.IdempotentWriteEffect
        ): Either[JobError, List[EventDraft]] = Right(Nil)
    }
    assert(ex.getMessage.contains("OnTransition"), ex.getMessage)
    assert(ex.getMessage.contains("'cancel'"), ex.getMessage)

  test("a spoofed transition label is rejected — no OnTransition reaction can be faked"):
    for
      opts <- freshOpts
      _ <- Runtime
        .create(
          opts.copy(
            handlers = opts.handlers :+ SpoofHandler,
            eventHandlers = List(SubmitReaction)
          )
        )
        .use { runtime =>
          for
            ref <- createDoc(runtime)
            attempt <- runtime
              .invokeByName(
                CommandName("SpoofCommand"),
                Json.obj("id" -> Json.fromString(ref.value)),
                clientReqId = ClientReqId("spoof-1")
              )
              .attempt
            db <- runtime.state
          yield
            assertEquals(rejectionCodes(attempt), List("INVALID_TRANSITION_LABEL"))
            // Nothing persisted, nothing for the reaction to react to.
            assertEquals(db(EntityName("doc"))(ref).get("title"), Some(Json.fromString("spec")))
        }
    yield ()

  test("a custom-bodied handler under the reserved wire name owns the edge"):
    for
      opts <- freshOpts
      _ <- Runtime
        .create(
          opts.copy(handlers = List(CreateDocHandler, UpdateDocHandler, CustomSubmitHandler))
        )
        .use { runtime =>
          for
            ref <- createDoc(runtime)
            events <- runtime.invokeByName(
              CommandName("DocSubmitCommand"),
              Json.obj("id" -> Json.fromString(ref.value)),
              clientReqId = ClientReqId("submit-3")
            )
            db <- runtime.state
          yield
            val update = events.collectFirst { case e: Event.FieldUpdated => e }.get
            // The custom body stamps the title too — proof it, not some framework default, ran.
            assertEquals(update.data.get("title"), Some(Json.fromString("CUSTOM")))
            assertEquals(db(EntityName("doc"))(ref).get("status"), Some(Json.fromString("Review")))
        }
    yield ()

object DocFixtures:

  enum DocStatus derives EnumCodec:
    case Draft, Review, Published, Archived

  case class Doc(
      id: RefTo[Doc],
      createdAt: Instant,
      updatedAt: Instant,
      title: String,
      status: DocStatus
  ) extends Entity[Doc] derives MarcelCodec, MarcelEntity

  object Doc extends MarcelEntityCompanion[Doc]:
    // All transitions keep the default `AccessRule.authenticated` — anonymous access on a
    // transition is rejected at `Transitions` construction (see WorkflowSpec).
    val submit = transition[Doc, DocStatus](
      "submit",
      from = DocStatus.Draft,
      to = DocStatus.Review
    )
    val publish = transition[Doc, DocStatus](
      "publish",
      from = DocStatus.Review,
      to = DocStatus.Published
    )
    val archive = transition[Doc, DocStatus](
      "archive",
      from = DocStatus.Published,
      to = DocStatus.Archived
    )
    val cancel = transition[Doc, DocStatus](
      "cancel",
      from = List(DocStatus.Draft, DocStatus.Review),
      to = DocStatus.Archived
    )

    given workflow: Transitions[Doc, DocStatus] =
      Transitions[Doc, DocStatus](_.status)(
        initial = DocStatus.Draft,
        submit,
        publish,
        archive,
        cancel
      )(terminal = Set(DocStatus.Archived))

  // Opt-in transition handlers: the app decides which edges get a wire command. `archive` has
  // none on purpose.
  val SubmitHandler = pureHandler(Doc.submit.command)
  val PublishHandler = pureHandler(Doc.publish.command)
  val CancelHandler = pureHandler(Doc.cancel.command)

  case class CreateDocCommand(title: String) derives Codec.AsObject

  object CreateDocCommand extends CommandSpec[Any, Unit, CreateDocCommand, Unit]:
    def access: AccessRule[Any, Unit, CreateDocCommand, Unit] =
      AccessRule.public[Any, CreateDocCommand]
    def validate(args: CreateDocCommand, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: CreateDocCommand, db: TypedDb[Any]): List[EventDraft] =
      List(
        EventDraft.EntityCreated(
          EntityName("doc"),
          Map("title" -> Json.fromString(args.title), "status" -> Json.fromString("Draft"))
        )
      )

  val CreateDocHandler = pureHandler(CreateDocCommand)

  /** The scaffolded-generic-update shape: patches whatever status the caller sends. Exists to prove
    * the WRITER stops illegal moves even when no command-level check does.
    */
  case class UpdateDocCommand(id: String, status: String) derives Codec.AsObject

  object UpdateDocCommand extends CommandSpec[Any, Unit, UpdateDocCommand, Unit]:
    def access: AccessRule[Any, Unit, UpdateDocCommand, Unit] =
      AccessRule.public[Any, UpdateDocCommand]
    def validate(args: UpdateDocCommand, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: UpdateDocCommand, db: TypedDb[Any]): List[EventDraft] =
      List(
        EventDraft.FieldUpdated(
          EntityName("doc"),
          Ref(args.id),
          Map("status" -> Json.fromString(args.status))
        )
      )

  val UpdateDocHandler = pureHandler(UpdateDocCommand)

  /** A hand-written spec under the RESERVED wire name (`DocSubmitCommand`) with its own body — the
    * pattern for sync gating effects, now the only way the name comes to exist at all.
    */
  object CustomSubmitSpec extends CommandSpec[Any, Unit, TransitionArgs[Doc], Unit]:
    override val name: CommandName = CommandName("DocSubmitCommand")
    def access: AccessRule[Any, Unit, TransitionArgs[Doc], Unit] =
      AccessRule.public[Any, TransitionArgs[Doc]]
    def validate(args: TransitionArgs[Doc], db: TypedDb[Any], clock: Clock): List[OperationError] =
      Nil
    def optimisticHint(args: TransitionArgs[Doc], db: TypedDb[Any]): List[EventDraft] =
      List(
        EventDraft.FieldUpdated(
          EntityName("doc"),
          args.id.toRef,
          Map(
            "status" -> Json.fromString("Review"),
            "title" -> Json.fromString("CUSTOM")
          ),
          transition = Some("submit")
        )
      )

  val CustomSubmitHandler = pureHandler(CustomSubmitSpec)

  /** A handler that LIES: labels a title rename as the `submit` transition without touching the
    * workflow field. The writer must reject it — otherwise any update could fire OnTransition
    * reactions and forge the audit trail.
    */
  object SpoofSpec extends CommandSpec[Any, Unit, TransitionArgs[Doc], Unit]:
    override val name: CommandName = CommandName("SpoofCommand")
    def access: AccessRule[Any, Unit, TransitionArgs[Doc], Unit] =
      AccessRule.public[Any, TransitionArgs[Doc]]
    def validate(args: TransitionArgs[Doc], db: TypedDb[Any], clock: Clock): List[OperationError] =
      Nil
    def optimisticHint(args: TransitionArgs[Doc], db: TypedDb[Any]): List[EventDraft] =
      List(
        EventDraft.FieldUpdated(
          EntityName("doc"),
          args.id.toRef,
          Map("title" -> Json.fromString("FAKE-SUBMIT")),
          transition = Some("submit")
        )
      )

  val SpoofHandler = pureHandler(SpoofSpec)

  /** Async reaction to `submit`: stamps the title. Stands in for "send an email on approve". */
  object SubmitReaction extends OnTransition[Doc, Unit](Doc.submit):
    def onTransition(row: Doc, ctx: EventCtx, ports: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      Right(
        List(
          EventDraft.FieldUpdated(
            EntityName("doc"),
            row.id.toRef,
            Map("title" -> Json.fromString("REACTED"))
          )
        )
      )
