package marcel.test

import java.time.Instant

import cats.effect.IO
import io.circe.syntax.*
import marcel.async.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.schema.*
import marcel.server.*
import marcel.values.*
import marcel.write.*
import marcel.appaccess.{AppMembership, AppPeople}
import marcel.jobs.*
import marcel.effects.{Clock, CommandPortRegistry}
import munit.CatsEffectSuite

import java.nio.file.Files
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicBoolean
import scala.concurrent.duration.*
import marcel.i18n.TestMessages

class AsyncAuthoritySpec extends CatsEffectSuite:

  private val edit = PermissionScope("secure:edit")
  private val alice = RefTo[User]("019e2188-aaaa-7000-8000-00000000a11c")

  case class SecureRow(
      id: RefTo[SecureRow],
      createdAt: Instant,
      updatedAt: Instant,
      value: String
  ) extends Entity[SecureRow] derives MarcelCodec, MarcelEntity

  case class Parent(id: RefTo[Parent], createdAt: Instant, updatedAt: Instant)
      extends Entity[Parent] derives MarcelCodec, MarcelEntity

  @onDelete("parentId", OnDeleteRule.Cascade)
  case class Child(
      id: RefTo[Child],
      createdAt: Instant,
      updatedAt: Instant,
      parentId: RefTo[Parent]
  ) extends Entity[Child] derives MarcelCodec, MarcelEntity:
    def parent(using db: TypedDb[Any]): Option[Parent] = parentId.resolve

  private val secureName = summon[MarcelEntity[SecureRow]].entityDef.name
  private val parentName = summon[MarcelEntity[Parent]].entityDef.name

  case class UpdateJob(value: String) derives MarcelCodec

  case class DeactivateActorCommand(userId: RefTo[User]) derives MarcelCodec

  object DeactivateActorCommand extends CommandSpec[Any, Any, DeactivateActorCommand, Unit]:
    override val name = CommandName("__test.AsyncAuthorityDeactivateActor")
    def access: AccessRule[Any, Any, DeactivateActorCommand, Unit] =
      AccessRule.public[Any, DeactivateActorCommand]
    def validate(
        args: DeactivateActorCommand,
        db: TypedDb[Any],
        clock: Clock
    ): List[OperationError] = Nil
    def optimisticHint(args: DeactivateActorCommand, db: TypedDb[Any]): List[EventDraft] = Nil

  object DeactivateActorHandler
      extends CommandHandler[Any, Any, Any, DeactivateActorCommand, Unit](DeactivateActorCommand),
        SystemHandlerMarker:
    def handle(args: DeactivateActorCommand, proof: Unit, effects: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      Users.find(args.userId) match
        case Some(current) => Right(List(current.update(_.copy(isActive = false)).draft))
        case None =>
          Left(
            OperationError.Form("MISSING_USER", TestMessages.text(args.userId.value))
          )

  case class RemoveMembershipCommand(userId: RefTo[User]) derives MarcelCodec

  object RemoveMembershipCommand extends CommandSpec[Any, Any, RemoveMembershipCommand, Unit]:
    override val name = CommandName("__test.AsyncAuthorityRemoveMembership")
    def access: AccessRule[Any, Any, RemoveMembershipCommand, Unit] =
      AccessRule.public[Any, RemoveMembershipCommand]
    def validate(
        args: RemoveMembershipCommand,
        db: TypedDb[Any],
        clock: Clock
    ): List[OperationError] = Nil
    def optimisticHint(args: RemoveMembershipCommand, db: TypedDb[Any]): List[EventDraft] = Nil

  object RemoveMembershipHandler
      extends CommandHandler[Any, Any, Any, RemoveMembershipCommand, Unit](RemoveMembershipCommand),
        SystemHandlerMarker:
    def handle(args: RemoveMembershipCommand, proof: Unit, effects: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      Right(
        Users
          .find(args.userId)
          .flatMap(user => AppPeople.forUser(user).membership)
          .map(_.delete)
          .toList
      )

  case class InvalidateActorAndUpdateCommand(userId: RefTo[User], value: String) derives MarcelCodec

  object InvalidateActorAndUpdateCommand
      extends CommandSpec[Any, Any, InvalidateActorAndUpdateCommand, Unit]:
    override val name = CommandName("__test.AsyncAuthorityInvalidateActorAndUpdate")
    def access: AccessRule[Any, Any, InvalidateActorAndUpdateCommand, Unit] =
      AccessRule.public[Any, InvalidateActorAndUpdateCommand]
    def validate(
        args: InvalidateActorAndUpdateCommand,
        db: TypedDb[Any],
        clock: Clock
    ): List[OperationError] = Nil
    def optimisticHint(
        args: InvalidateActorAndUpdateCommand,
        db: TypedDb[Any]
    ): List[EventDraft] = Nil

  object InvalidateActorAndUpdateHandler
      extends CommandHandler[Any, Any, Any, InvalidateActorAndUpdateCommand, Unit](
        InvalidateActorAndUpdateCommand
      ),
        SystemHandlerMarker:
    def handle(args: InvalidateActorAndUpdateCommand, proof: Unit, effects: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      (Users.find(args.userId), db.view[SecureRow].find(RefTo[SecureRow]("secure-1"))) match
        case (Some(actor), Some(row)) =>
          Right(
            List(
              actor.update(_.copy(isActive = false)).draft,
              row.update(_.copy(value = args.value)).draft
            )
          )
        case _ =>
          Left(
            OperationError.Form(
              "MISSING_TEST_STATE",
              TestMessages.text("actor or secure row missing")
            )
          )

  final class UpdateJobHandler(
      override val systemWriteScope: AsyncWriteScope,
      onHandle: () => Unit = () => ()
  ) extends SingleStepJobHandler[Any, Unit, UpdateJob]("UpdateJob"):
    def handle(job: UpdateJob, ctx: JobCtx, effects: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      onHandle()
      Right(List(updateValue(job.value)))

  final class BlockingStartedUpdateHandler(
      prepared: CountDownLatch,
      release: CountDownLatch,
      onHandle: () => Unit
  ) extends SingleStepJobHandler[Any, Unit, UpdateJob]("UpdateJob"):
    override def startedDrafts(job: UpdateJob, ctx: JobCtx)(using
        db: TypedDb[Any]
    ): List[EventDraft] =
      val observed =
        db.view[SecureRow].find(RefTo[SecureRow]("secure-1")).map(_.value).getOrElse("")
      prepared.countDown()
      if !release.await(5L, TimeUnit.SECONDS) then
        throw new RuntimeException("timed out waiting to release started-drafts preparation")
      List(updateValue(s"stale-$observed"))

    def handle(job: UpdateJob, ctx: JobCtx, effects: Unit)(using
        db: TypedDb[Any],
        cap: marcel.effects.IdempotentWriteEffect
    ): Either[JobError, List[EventDraft]] =
      onHandle()
      Right(List(updateValue(job.value)))

  private def user(scopes: Set[PermissionScope]): User =
    User(
      id = alice,
      createdAt = Instant.ofEpochMilli(1L),
      updatedAt = Instant.ofEpochMilli(1L),
      email = Email.unsafe("alice@example.com"),
      isActive = true,
      scopes = PermissionScopes(scopes)
    )

  private def created[A](id: String, value: A)(using ed: EntityDef[A]): Event =
    Event.EntityCreated(
      EventEnvelope(EventId(s"ev-$id"), Instant.ofEpochMilli(1L), TxnId(s"txn-$id")),
      ed.name,
      Ref(id),
      encodeAsMap(value)(using ed.encoder),
      Version(1)
    )

  private def options(
      path: java.nio.file.Path,
      writePolicy: WriteRules[Any, Unit],
      jobHandlers: List[JobHandler[?, Unit, ?]] = Nil,
      startJobWorker: Boolean = true
  ): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions(
      appPublicUrl = AppPublicUrl.forScenarios,
      dbPath = path,
      entities = List(MarcelEntity.of[SecureRow], MarcelEntity.of[Parent], MarcelEntity.of[Child]),
      commandPorts = CommandPortRegistry(()),
      ports = (),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = io.circe.Encoder.encodeUnit,
      writePolicy = writePolicy,
      jobHandlers = jobHandlers,
      startJobWorker = startJobWorker
    )

  private def seed(
      path: java.nio.file.Path,
      includeUser: Boolean,
      scopes: Set[PermissionScope] = Set.empty,
      includeCascadeRows: Boolean = false
  ): IO[Unit] =
    val base = List(
      created(
        "secure-1",
        SecureRow(RefTo("secure-1"), Instant.ofEpochMilli(1L), Instant.ofEpochMilli(1L), "before")
      )
    )
    val users =
      if includeUser then AppAccessFixtures.memberEvents(user(scopes))
      else Nil
    val cascade =
      if includeCascadeRows then
        List(
          created(
            "parent-1",
            Parent(RefTo("parent-1"), Instant.ofEpochMilli(1L), Instant.ofEpochMilli(1L))
          ),
          created(
            "child-1",
            Child(
              RefTo("child-1"),
              Instant.ofEpochMilli(1L),
              Instant.ofEpochMilli(1L),
              RefTo("parent-1")
            )
          )
        )
      else Nil
    EventStore.open(path).use(_.append(users ++ base ++ cascade).void)

  private def updateValue(value: String): EventDraft =
    EventDraft.FieldUpdated(secureName, Ref("secure-1"), Map("value" -> value.asJson))

  private def valueOf(db: RawDb): String =
    db(secureName)(Ref("secure-1"))("value").asString.getOrElse("")

  private def enqueueUpdate(
      path: java.nio.file.Path,
      policy: WriteRules[Any, Unit],
      principal: JobPrincipal,
      value: String = "from-job"
  ): IO[Unit] =
    val handler = new UpdateJobHandler(AsyncWriteScope.ofEntities(secureName))
    Runtime
      .create(options(path, policy, List(handler), startJobWorker = false))
      .use { runtime =>
        runtime
          .appendInternalWithDrafts(
            Nil,
            List(
              EventDraft.JobRequested(
                "UpdateJob",
                UpdateJob(value).asJson,
                Nil,
                runAt = Instant.ofEpochMilli(10L)
              )
            ),
            principal = principal
          )
          .void
      }

  private def runQueuedUpdate(
      path: java.nio.file.Path,
      policy: WriteRules[Any, Unit],
      onHandle: () => Unit = () => ()
  ): IO[(String, JobStatus)] =
    val handler = new UpdateJobHandler(
      AsyncWriteScope.ofEntities(secureName),
      onHandle
    )
    Runtime
      .create(options(path, policy, List(handler), startJobWorker = false))
      .use { runtime =>
        val worker = new JobWorker[Unit](
          runtime,
          Map("UpdateJob" -> handler),
          (),
          clock = IO.pure(Instant.ofEpochMilli(10L))
        )
        worker.tick *> runtime.state.map(db => (valueOf(db), db.trackedJobs.all.head.status))
      }

  private def appendAfterEnqueue(path: java.nio.file.Path, event: Event): IO[Unit] =
    EventStore.open(path).use(_.append(List(event)).void)

  private def envelope(suffix: String): EventEnvelope =
    EventEnvelope(
      EventId(s"ev-authority-$suffix"),
      Instant.ofEpochMilli(5L),
      TxnId(s"txn-authority-$suffix")
    )

  private val scopedPolicy: WriteRules[Any, Unit] =
    WriteRules.unsafe[Any, Unit](WriteRule.requireScope[SecureRow](edit))

  private val publicPolicy: WriteRules[Any, Unit] =
    WriteRules.unsafe[Any, Unit](WriteRule.public[SecureRow])

  // The flow tests below prove the runtime consults these; these prove the algebra itself, since a
  // budget that silently widens is exactly how a narrow handler would become a broad one.

  private val invoiceName = EntityName("invoice")
  private val ledgerName = EntityName("ledger")

  private val billingScope = AsyncWriteScope(
    entities = Set(secureName, invoiceName),
    appEvents = Set("invoice.issued", "invoice.voided"),
    effects = Set("SendInvoiceEmail"),
    jobs = Set("CloseBooks", "SyncLedger")
  )

  private val auditScope = AsyncWriteScope(
    entities = Set(invoiceName, ledgerName),
    appEvents = Set("invoice.voided"),
    effects = Set("ArchiveInvoice"),
    jobs = Set("SyncLedger")
  )

  test("intersect keeps only what both scopes declare, namespace by namespace"):
    assertEquals(
      billingScope.intersect(auditScope),
      AsyncWriteScope(
        entities = Set(invoiceName),
        appEvents = Set("invoice.voided"),
        effects = Set.empty,
        jobs = Set("SyncLedger")
      )
    )

  test("intersect is idempotent: a scope intersected with itself is unchanged"):
    assertEquals(billingScope.intersect(billingScope), billingScope)

  test("intersect is commutative"):
    assertEquals(billingScope.intersect(auditScope), auditScope.intersect(billingScope))

  test("intersect with the empty scope yields the empty scope"):
    assertEquals(billingScope.intersect(AsyncWriteScope.none), AsyncWriteScope.none)
    assertEquals(AsyncWriteScope.none.intersect(billingScope), AsyncWriteScope.none)

  test("intersect of two disjoint scopes is empty"):
    val unrelated = AsyncWriteScope(
      entities = Set(ledgerName),
      appEvents = Set("ledger.closed"),
      effects = Set("ArchiveInvoice"),
      jobs = Set("Reindex")
    )
    assertEquals(
      AsyncWriteScope.ofEntities(secureName).intersect(unrelated),
      AsyncWriteScope.none
    )

  test("intersect never lets one namespace widen another"):
    // "SyncLedger" is a job on the left and an app event on the right: neither may cross over.
    val jobOnly = AsyncWriteScope(jobs = Set("SyncLedger"))
    val eventOnly = AsyncWriteScope(appEvents = Set("SyncLedger"))
    assertEquals(jobOnly.intersect(eventOnly), AsyncWriteScope.none)

  test("permitsEntity accepts a declared entity and refuses an undeclared one"):
    assertEquals(billingScope.permitsEntity(invoiceName), true)
    assertEquals(billingScope.permitsEntity(ledgerName), false)

  test("permitsEntity refuses everything on the empty scope"):
    assertEquals(AsyncWriteScope.none.permitsEntity(secureName), false)

  test("permitsEntity is not satisfied by a same-named grant in another namespace"):
    assertEquals(AsyncWriteScope(jobs = Set("invoice")).permitsEntity(invoiceName), false)

  test("permitsAppEvent accepts a declared event type and refuses an undeclared one"):
    assertEquals(billingScope.permitsAppEvent("invoice.issued"), true)
    assertEquals(billingScope.permitsAppEvent("invoice.deleted"), false)

  test("permitsAppEvent refuses everything on the empty scope"):
    assertEquals(AsyncWriteScope.none.permitsAppEvent("invoice.issued"), false)

  test("permitsEffect accepts a declared effect type and refuses an undeclared one"):
    assertEquals(billingScope.permitsEffect("SendInvoiceEmail"), true)
    assertEquals(billingScope.permitsEffect("ArchiveInvoice"), false)

  test("permitsEffect is not satisfied by a job grant of the same name"):
    assertEquals(billingScope.permitsEffect("CloseBooks"), false)

  test("permitsJob accepts a declared job type and refuses an undeclared one"):
    assertEquals(billingScope.permitsJob("CloseBooks"), true)
    assertEquals(billingScope.permitsJob("Reindex"), false)

  test("permitsJob is not satisfied by an effect grant of the same name"):
    assertEquals(billingScope.permitsJob("SendInvoiceEmail"), false)

  test("AsyncWriteScope.ofEntities grants only entities, never events, effects or jobs"):
    val entitiesOnly = AsyncWriteScope.ofEntities(secureName, invoiceName)
    assertEquals(entitiesOnly.permitsEntity(secureName), true)
    assertEquals(entitiesOnly.appEvents, Set.empty[String])
    assertEquals(entitiesOnly.effects, Set.empty[String])
    assertEquals(entitiesOnly.jobs, Set.empty[String])

  test("the empty app-handler default grants nothing at all"):
    assertEquals(AsyncWriteScope(), AsyncWriteScope.none)
    assertEquals(JobPrincipal.unprivilegedSystem, JobPrincipal.System(AsyncWriteScope.none))
    assertEquals(JobPrincipal.anonymous, JobPrincipal.Actor(None))

  test("actor async writes use the current actor and current permissions"):
    for
      path <- IO(Files.createTempFile("async-authority-actor-", ".db"))
      _ <- seed(path, includeUser = true, scopes = Set(edit))
      _ <- Runtime.create(options(path, scopedPolicy)).use { runtime =>
        runtime.appendInternalWithDrafts(
          Nil,
          List(updateValue("allowed")),
          principal = JobPrincipal.Actor(Some(alice))
        ) *> runtime.state.map(db => assertEquals(valueOf(db), "allowed"))
      }
    yield ()

  test("revoked actor permission is observed at execution time"):
    for
      path <- IO(Files.createTempFile("async-authority-revoked-", ".db"))
      _ <- seed(path, includeUser = true)
      _ <- Runtime.create(options(path, scopedPolicy)).use { runtime =>
        runtime
          .appendInternalWithDrafts(
            Nil,
            List(updateValue("forbidden")),
            principal = JobPrincipal.Actor(Some(alice))
          )
          .attempt
          .flatMap(result =>
            runtime.state.map { db =>
              assert(result.isLeft)
              assertEquals(valueOf(db), "before")
            }
          )
      }
    yield ()

  test("deleted actor fails closed even when the entity write rule is public"):
    for
      path <- IO(Files.createTempFile("async-authority-deleted-", ".db"))
      _ <- seed(path, includeUser = false)
      _ <- Runtime.create(options(path, publicPolicy)).use { runtime =>
        runtime
          .appendInternalWithDrafts(
            Nil,
            List(updateValue("forbidden")),
            principal = JobPrincipal.Actor(Some(alice))
          )
          .attempt
          .map(result => assert(result.isLeft))
      }
    yield ()

  test("anonymous async work remains anonymous and may use only public write rules"):
    for
      path <- IO(Files.createTempFile("async-authority-anon-", ".db"))
      _ <- seed(path, includeUser = false)
      _ <- Runtime.create(options(path, publicPolicy)).use { runtime =>
        runtime.appendInternalWithDrafts(
          Nil,
          List(updateValue("public")),
          principal = JobPrincipal.anonymous
        ) *> runtime.state.map(db => assertEquals(valueOf(db), "public"))
      }
    yield ()

  test("queued actor work rehydrates current authority after replay"):
    for
      path <- IO(Files.createTempFile("async-worker-actor-ok-", ".db"))
      _ <- seed(path, includeUser = true, scopes = Set(edit))
      _ <- enqueueUpdate(path, scopedPolicy, JobPrincipal.Actor(Some(alice)))
      result <- runQueuedUpdate(path, scopedPolicy)
    yield
      assertEquals(result._1, "from-job")
      assert(result._2.isInstanceOf[JobStatus.Succeeded])

  test("permission revoked after enqueue rejects output after the handler has run"):
    val handled = new AtomicBoolean(false)
    for
      path <- IO(Files.createTempFile("async-worker-actor-revoked-", ".db"))
      _ <- seed(path, includeUser = true, scopes = Set(edit))
      _ <- enqueueUpdate(path, scopedPolicy, JobPrincipal.Actor(Some(alice)))
      _ <- appendAfterEnqueue(
        path,
        Event.UserScopesRevoked(envelope("revoke"), alice, Set(edit))
      )
      result <- runQueuedUpdate(
        path,
        scopedPolicy,
        () => handled.set(true)
      )
    yield
      assert(handled.get())
      assertEquals(result._1, "before")
      assert(result._2.isInstanceOf[JobStatus.Failed])

  test("authority revoked during handler execution still persists terminal bookkeeping"):
    val handled = new AtomicBoolean(false)
    val mayWrite = new AtomicBoolean(true)
    val dynamicPolicy = WriteRules.unsafe[Any, Unit](
      WriteRule.of(
        AccessRule.when[Any, Unit, SecureRow](
          (_, _) => mayWrite.get(),
          OperationError.Permission(
            "EDIT_REVOKED",
            TestMessages.text("edit authority was revoked")
          )
        )
      )
    )
    for
      path <- IO(Files.createTempFile("async-worker-mid-attempt-revoked-", ".db"))
      _ <- seed(path, includeUser = true)
      _ <- enqueueUpdate(path, dynamicPolicy, JobPrincipal.Actor(Some(alice)))
      result <- runQueuedUpdate(
        path,
        dynamicPolicy,
        () =>
          handled.set(true)
          mayWrite.set(false)
      )
    yield
      assert(handled.get())
      assertEquals(result._1, "before")
      assert(result._2.isInstanceOf[JobStatus.Failed])

  test("actor deleted after enqueue fails before the handler runs even under a public rule"):
    val handled = new AtomicBoolean(false)
    for
      path <- IO(Files.createTempFile("async-worker-actor-deleted-", ".db"))
      _ <- seed(path, includeUser = true)
      _ <- enqueueUpdate(path, publicPolicy, JobPrincipal.Actor(Some(alice)))
      membership <- EventStore.readAll(path).map { events =>
        val definitions = SystemEntities
          .merged(options(path, publicPolicy).entities)
          .map(definition => definition.name -> definition)
          .toMap
        given TypedDb[Any] = TypedDb.detached[Any](Projection.projectAll(events, definitions))
        AppMembership.of(alice).getOrElse(throw AssertionError("missing actor membership"))
      }
      _ <- appendAfterEnqueue(
        path,
        Event.EntityDeleted(
          envelope("delete-membership"),
          MarcelEntity.of[AppMembership].name,
          membership.id.toRef,
          Version(1)
        )
      )
      _ <- appendAfterEnqueue(
        path,
        Event.EntityDeleted(
          envelope("delete"),
          User.marcelEntity.entityDef.name,
          alice.toRef,
          Version(1)
        )
      )
      result <- runQueuedUpdate(
        path,
        publicPolicy,
        () => handled.set(true)
      )
    yield
      assert(!handled.get())
      assertEquals(result._1, "before")
      assert(result._2.isInstanceOf[JobStatus.Failed])

  test("actor disabled after enqueue fails before the handler runs"):
    val handled = new AtomicBoolean(false)
    for
      path <- IO(Files.createTempFile("async-worker-actor-disabled-", ".db"))
      _ <- seed(path, includeUser = true, scopes = Set(edit))
      _ <- enqueueUpdate(path, scopedPolicy, JobPrincipal.Actor(Some(alice)))
      _ <- appendAfterEnqueue(
        path,
        Event.FieldUpdated(
          envelope("disable"),
          User.marcelEntity.entityDef.name,
          alice.toRef,
          Map("isActive" -> false.asJson),
          Version(1)
        )
      )
      result <- runQueuedUpdate(
        path,
        scopedPolicy,
        () => handled.set(true)
      )
    yield
      assert(!handled.get())
      assertEquals(result._1, "before")
      assert(result._2.isInstanceOf[JobStatus.Failed])

  test("actor disabled after optimistic precheck is fenced by the writer-locked claim"):
    val handled = new AtomicBoolean(false)
    for
      path <- IO(Files.createTempFile("async-worker-actor-claim-race-", ".db"))
      _ <- seed(path, includeUser = true, scopes = Set(edit))
      _ <- enqueueUpdate(path, scopedPolicy, JobPrincipal.Actor(Some(alice)))
      handler = new UpdateJobHandler(
        AsyncWriteScope.ofEntities(secureName),
        () => handled.set(true)
      )
      _ <- Runtime
        .create(options(path, scopedPolicy, List(handler), startJobWorker = false))
        .use { runtime =>
          val worker = new JobWorker[Unit](
            runtime,
            Map("UpdateJob" -> handler),
            (),
            clock = IO.pure(Instant.ofEpochMilli(10L)),
            hooks = JobWorker.Hooks.noop.copy(
              afterActorPrecheck = runtime
                .invoke(
                  DeactivateActorHandler,
                  DeactivateActorCommand(alice),
                  clientReqId = ClientReqId("deactivate-at-job-claim")
                )
                .void
            )
          )
          for
            dispatched <- worker.tick
            state <- runtime.state
            job = state.trackedJobs.all.head
            events <- EventStore.readAll(path)
          yield
            assertEquals(dispatched, Some(job.id))
            assert(!handled.get(), "the raw handler must not start after locked actor rejection")
            assertEquals(valueOf(state), "before")
            assertEquals(
              Users.find(alice)(using TypedDb.detached[Any](state)).map(_.isActive),
              Some(false)
            )
            job.status match
              case JobStatus.Failed(message, _) => assert(message.contains("ASYNC_ACTOR_INACTIVE"))
              case other => fail(s"expected terminal Failed, got $other")
            assertEquals(events.count(_.isInstanceOf[Event.JobAttempted]), 1)
            assertEquals(events.count(_.isInstanceOf[Event.JobFailed]), 1)
        }
      _ <- Runtime
        .create(options(path, scopedPolicy, List(handler), startJobWorker = false))
        .use { runtime =>
          runtime.state.map { state =>
            assertEquals(valueOf(state), "before")
            assert(state.trackedJobs.all.head.status.isInstanceOf[JobStatus.Failed])
            assert(!handled.get(), "replay must not invoke the handler")
          }
        }
    yield ()

  test("an actor removed after the claim cannot append the job's output"):
    val handled = new AtomicBoolean(false)
    for
      path <- IO(Files.createTempFile("async-worker-actor-removed-before-append-", ".db"))
      _ <- seed(path, includeUser = true)
      _ <- enqueueUpdate(path, publicPolicy, JobPrincipal.Actor(Some(alice)))
      handler = new UpdateJobHandler(
        AsyncWriteScope.ofEntities(secureName),
        () => handled.set(true)
      )
      outcome <- Runtime
        .create(options(path, publicPolicy, List(handler), startJobWorker = false))
        .use { runtime =>
          val worker = new JobWorker[Unit](
            runtime,
            Map("UpdateJob" -> handler),
            (),
            clock = IO.pure(Instant.ofEpochMilli(10L)),
            hooks = JobWorker.Hooks.noop.copy(
              beforeOutcomeAppend = runtime
                .invoke(
                  RemoveMembershipHandler,
                  RemoveMembershipCommand(alice),
                  clientReqId = ClientReqId("remove-before-append")
                )
                .void
            )
          )
          worker.tick *> runtime.state.map(db => (valueOf(db), db.trackedJobs.all.head.status))
        }
    yield
      assert(handled.get(), "the handler ran while the actor was still a member")
      assertEquals(outcome._1, "before")
      outcome._2 match
        case JobStatus.Failed(message, _) => assert(message.contains("ASYNC_ACTOR_NOT_ADMITTED"))
        case other => fail(s"expected terminal Failed, got $other")

  test("read-set staleness wins when the actor is invalidated during claim preparation"):
    val prepared = new CountDownLatch(1)
    val release = new CountDownLatch(1)
    val handled = new AtomicBoolean(false)
    for
      path <- IO(Files.createTempFile("async-worker-actor-read-fence-race-", ".db"))
      _ <- seed(path, includeUser = true)
      _ <- enqueueUpdate(path, publicPolicy, JobPrincipal.Actor(Some(alice)))
      handler = new BlockingStartedUpdateHandler(prepared, release, () => handled.set(true))
      _ <- Runtime
        .create(options(path, publicPolicy, List(handler), startJobWorker = false))
        .use { runtime =>
          val worker = new JobWorker[Unit](
            runtime,
            Map("UpdateJob" -> handler),
            (),
            clock = IO.pure(Instant.ofEpochMilli(10L))
          )
          for
            firstFiber <- worker.tick.start
            reached <- IO.blocking(prepared.await(5L, TimeUnit.SECONDS))
            _ = assert(reached, "startedDrafts did not reach the deterministic race barrier")
            _ <- runtime
              .invoke(
                InvalidateActorAndUpdateHandler,
                InvalidateActorAndUpdateCommand(alice, "concurrent"),
                clientReqId = ClientReqId("invalidate-actor-and-read-set")
              )
              .void
              .guarantee(IO(release.countDown()))
            first <- firstFiber.joinWithNever
            afterFirst <- runtime.state
            eventsAfterFirst <- EventStore.readAll(path)
            second <- worker.tick
            afterSecond <- runtime.state
            eventsAfterSecond <- EventStore.readAll(path)
            job = afterSecond.trackedJobs.all.head
          yield
            assertEquals(first, None)
            assertEquals(afterFirst.trackedJobs.all.head.status, JobStatus.Queued)
            assertEquals(valueOf(afterFirst), "concurrent")
            assertEquals(eventsAfterFirst.count(_.isInstanceOf[Event.JobAttempted]), 0)
            assertEquals(second, Some(job.id))
            assertEquals(
              valueOf(afterSecond),
              "concurrent",
              "the stale started draft must not commit"
            )
            assert(!handled.get(), "actor rejection must happen before the raw handler")
            job.status match
              case JobStatus.Failed(message, _) => assert(message.contains("ASYNC_ACTOR_INACTIVE"))
              case other => fail(s"expected terminal Failed, got $other")
            assertEquals(eventsAfterSecond.count(_.isInstanceOf[Event.JobAttempted]), 1)
            assertEquals(eventsAfterSecond.count(_.isInstanceOf[Event.JobFailed]), 1)
        }
      _ <- Runtime
        .create(options(path, publicPolicy, List(handler), startJobWorker = false))
        .use { runtime =>
          runtime.state.map { state =>
            assertEquals(valueOf(state), "concurrent")
            assert(state.trackedJobs.all.head.status.isInstanceOf[JobStatus.Failed])
            assert(!handled.get(), "replay must not invoke the handler")
          }
        }
    yield ()

  test("invalid actor still terminally fails a malformed carrier without a retry loop"):
    val handled = new AtomicBoolean(false)
    for
      path <- IO(Files.createTempFile("async-worker-invalid-actor-malformed-", ".db"))
      _ <- seed(path, includeUser = false)
      handler = new UpdateJobHandler(
        AsyncWriteScope.ofEntities(secureName),
        () => handled.set(true)
      )
      _ <- Runtime
        .create(options(path, publicPolicy, List(handler), startJobWorker = false))
        .use { runtime =>
          val worker = new JobWorker[Unit](
            runtime,
            Map("UpdateJob" -> handler),
            (),
            clock = IO.pure(Instant.ofEpochMilli(10L))
          )
          for
            events <- runtime.appendInternalWithDrafts(
              builders = Nil,
              drafts = List(
                EventDraft.JobRequested(
                  "UpdateJob",
                  io.circe.Json.obj(),
                  Nil,
                  runAt = Instant.ofEpochMilli(10L)
                )
              ),
              principal = JobPrincipal.Actor(Some(alice))
            )
            jobId = events.collectFirst { case e: Event.JobRequested => e.trackedJobId }.get
            first <- worker.tick
            second <- worker.tick
            state <- runtime.state
            job = state.trackedJobs.all.find(_.id == jobId).get
            incidents = runtime.incidents.since(0L)._2
          yield
            assertEquals(first, Some(jobId))
            assertEquals(second, None)
            assert(job.status.isInstanceOf[JobStatus.Failed], s"expected Failed, got ${job.status}")
            assert(!handled.get())
            assertEquals(incidents.map(_.kind), List("job"))
            assert(
              incidents.head.message.contains("related framework work could not be settled"),
              incidents.head.message
            )
            assert(
              incidents.head.detail.exists(_.contains("payload decode failed for UpdateJob")),
              s"expected technical decode detail, got ${incidents.head.detail}"
            )
        }
    yield ()

  test("queued anonymous work stays anonymous across replay"):
    for
      path <- IO(Files.createTempFile("async-worker-anonymous-", ".db"))
      _ <- seed(path, includeUser = false)
      _ <- enqueueUpdate(path, publicPolicy, JobPrincipal.anonymous)
      result <- runQueuedUpdate(path, publicPolicy)
    yield
      assertEquals(result._1, "from-job")
      assert(result._2.isInstanceOf[JobStatus.Succeeded])

  test("bounded system authority allows only declared entities"):
    for
      allowedPath <- IO(Files.createTempFile("async-authority-system-ok-", ".db"))
      deniedPath <- IO(Files.createTempFile("async-authority-system-denied-", ".db"))
      _ <- seed(allowedPath, includeUser = false)
      _ <- seed(deniedPath, includeUser = false)
      allowed <- Runtime.create(options(allowedPath, publicPolicy)).use { runtime =>
        runtime
          .appendInternalWithDrafts(
            Nil,
            List(updateValue("system")),
            principal = JobPrincipal.System(AsyncWriteScope.ofEntities(secureName))
          )
          .attempt
      }
      denied <- Runtime.create(options(deniedPath, publicPolicy)).use { runtime =>
        runtime
          .appendInternalWithDrafts(
            Nil,
            List(updateValue("system")),
            principal = JobPrincipal.System(AsyncWriteScope.none)
          )
          .attempt
      }
    yield
      assert(allowed.isRight)
      assert(denied.isLeft)

  test("system job output is the intersection of persisted and handler-declared authority"):
    def run(path: java.nio.file.Path, handlerScope: AsyncWriteScope): IO[(String, JobStatus)] =
      val handler = new UpdateJobHandler(handlerScope)
      Runtime
        .create(options(path, publicPolicy, List(handler), startJobWorker = false))
        .use { runtime =>
          val upstream = AsyncWriteScope(
            entities = Set(secureName),
            jobs = Set("UpdateJob")
          )
          for
            _ <- runtime.appendInternalWithDrafts(
              Nil,
              List(
                EventDraft.JobRequested(
                  "UpdateJob",
                  UpdateJob("job-write").asJson,
                  Nil,
                  runAt = Instant.ofEpochMilli(1L)
                )
              ),
              principal = JobPrincipal.System(upstream)
            )
            worker = new JobWorker[Unit](
              runtime,
              Map("UpdateJob" -> handler),
              (),
              clock = IO.pure(Instant.ofEpochMilli(1L))
            )
            _ <- worker.tick
            db <- runtime.state
          yield (valueOf(db), db.trackedJobs.all.head.status)
        }
    for
      allowedPath <- IO(Files.createTempFile("async-handler-scope-ok-", ".db"))
      deniedPath <- IO(Files.createTempFile("async-handler-scope-denied-", ".db"))
      _ <- seed(allowedPath, includeUser = false)
      _ <- seed(deniedPath, includeUser = false)
      allowed <- run(allowedPath, AsyncWriteScope.ofEntities(secureName))
      denied <- run(deniedPath, AsyncWriteScope.none)
    yield
      assertEquals(allowed._1, "job-write")
      assert(allowed._2.isInstanceOf[JobStatus.Succeeded])
      assertEquals(denied._1, "before")
      assert(denied._2.isInstanceOf[JobStatus.Failed])

  test("bounded system authority cannot escalate through cascade expansion"):
    val policy = WriteRules.unsafe[Any, Unit](
      WriteRule.public[SecureRow],
      WriteRule.public[Parent],
      WriteRule.public[Child]
    )
    for
      path <- IO(Files.createTempFile("async-authority-cascade-", ".db"))
      _ <- seed(path, includeUser = false, includeCascadeRows = true)
      _ <- Runtime.create(options(path, policy)).use { runtime =>
        runtime
          .appendInternalWithDrafts(
            Nil,
            List(EventDraft.EntityDeleted(parentName, Ref("parent-1"))),
            principal = JobPrincipal.System(AsyncWriteScope.ofEntities(parentName))
          )
          .attempt
          .flatMap(result =>
            runtime.state.map { db =>
              assert(result.isLeft)
              assert(db(parentName).contains(Ref("parent-1")))
              assert(db(EntityName("child")).contains(Ref("child-1")))
            }
          )
      }
    yield ()

  test("delayed drafts retain their bounded system scope across projection and dispatch"):
    for
      path <- IO(Files.createTempFile("async-authority-delay-", ".db"))
      _ <- seed(path, includeUser = false)
      _ <- Runtime.create(options(path, publicPolicy)).use { runtime =>
        for
          _ <- runtime.appendInternalWithDrafts(
            Nil,
            List(
              EventDraft
                .DelayedEmission(List(updateValue("laundered")), runAt = Instant.ofEpochMilli(10L))
            ),
            principal = JobPrincipal.System(AsyncWriteScope.none)
          )
          _ <- waitUntilFailed(runtime)
          db <- runtime.state
          jobs = db.trackedJobs.all
        yield
          assertEquals(valueOf(db), "before")
          assert(jobs.exists(_.principal == JobPrincipal.System(AsyncWriteScope.none)))
          assert(jobs.exists(_.status.isInstanceOf[JobStatus.Failed]))
      }
    yield ()

  private def waitUntilFailed(runtime: Runtime[IO, ?, ?, ?], remaining: Int = 100): IO[Unit] =
    runtime.state.flatMap { db =>
      if db.trackedJobs.all.exists(_.status.isInstanceOf[JobStatus.Failed]) then IO.unit
      else if remaining <= 0 then
        IO.raiseError(
          new RuntimeException(
            s"job did not fail: ${db.trackedJobs.all.map(job => s"${job.id.value}=${job.status}")}"
          )
        )
      else
        IO.sleep(10.millis) *>
          waitUntilFailed(runtime, remaining - 1)
    }
