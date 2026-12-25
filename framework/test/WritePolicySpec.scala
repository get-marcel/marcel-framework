package marcel.test

import java.time.Instant

import cats.effect.IO
import io.circe.{Codec, Json}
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
import marcel.server.*
import marcel.values.*
import marcel.test.AppAccessFixtures.seedMember
import marcel.effects.{Clock, CommandPortRegistry}
import app.ScopeFixtures.AdminScope
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import scala.concurrent.duration.*

/** Row-level write authorization: `@ownedBy` + `WriteRules` enforced by the writer below all
  * handler code. The headline property: an IDOR-shaped handler (takes a ref from args, does ZERO
  * ownership checks) cannot mutate another user's row — the writer bounces the batch.
  */
class WritePolicySpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 10.seconds

  @ownedBy("ownerId")
  case class Note(
      id: RefTo[Note],
      createdAt: Instant,
      updatedAt: Instant,
      title: String,
      ownerId: RefTo[User]
  ) extends Entity[Note] derives MarcelCodec, MarcelEntity:
    def owner(using db: TypedDb[Any]): Option[User] = ownerId.resolve
  object Note extends MarcelEntityCompanion[Note]

  case class NewNote(title: String) derives MarcelCodec

  @ownedBy("ownerId")
  case class Folder(
      id: RefTo[Folder],
      createdAt: Instant,
      updatedAt: Instant,
      name: String,
      ownerId: RefTo[User]
  ) extends Entity[Folder] derives MarcelCodec, MarcelEntity:
    def owner(using db: TypedDb[Any]): Option[User] = ownerId.resolve

  @ownedBy("ownerId")
  @onDelete("folderId", OnDeleteRule.Cascade)
  case class Doc(
      id: RefTo[Doc],
      createdAt: Instant,
      updatedAt: Instant,
      folderId: RefTo[Folder],
      ownerId: RefTo[User]
  ) extends Entity[Doc] derives MarcelCodec, MarcelEntity:
    def folder(using db: TypedDb[Any]): Option[Folder] = folderId.resolve
    def owner(using db: TypedDb[Any]): Option[User] = ownerId.resolve

  private val noteName = EntityName("note")

  private val alice = RefTo[User]("019e2188-aaaa-7000-8000-00000000a11c")
  private val bob = RefTo[User]("019e2188-aaaa-7000-8000-00000000b0b0")

  private val adminScope = AdminScope.`members:manage`.permission

  private def user(id: RefTo[User], scopes: PermissionScope*): User =
    User(
      id = id,
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      email = Email.unsafe(s"${id.value.takeRight(4)}@example.com"),
      isActive = true,
      scopes = PermissionScopes(scopes.toSet)
    )

  case class CreateNoteArgs(title: String) derives Codec.AsObject
  case class NoteRefArgs(noteId: RefTo[Note]) derives Codec.AsObject
  case class RenameNoteArgs(noteId: RefTo[Note], title: String) derives Codec.AsObject
  case class GrantArgs(userId: RefTo[User]) derives Codec.AsObject
  case class FolderRefArgs(folderId: RefTo[Folder]) derives Codec.AsObject

  private def spec[A](commandName: String)(using
      Codec.AsObject[A]
  ): CommandSpec[Any, Unit, A, User] =
    new CommandSpec[Any, Unit, A, User]:
      override val name: CommandName = CommandName(commandName)
      def access: AccessRule[Any, Unit, A, User] = AccessRule.authenticated
      def validate(args: A, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
      def optimisticHint(args: A, db: TypedDb[Any]): List[EventDraft] = Nil

  private def handler[A](
      s: CommandSpec[Any, Unit, A, Any]
  )(body: A => List[EventDraft]): CommandHandler[Any, Unit, Unit, A, Any] =
    new CommandHandler[Any, Unit, Unit, A, Any](s):
      def handle(args: A, proof: Any, ports: Unit)(using
          db: TypedDb[Any]
      ): Either[OperationError, List[EventDraft]] =
        Right(body(args))

  private val createNote = handler(spec[CreateNoteArgs]("create_note")) { args =>
    List(Note.create(NewNote(args.title)).draft)
  }

  // Deliberately unchecked delete — the IDOR shape. The write policy must save us.
  private val deleteNote = handler(spec[NoteRefArgs]("delete_note")) { args =>
    List(EventDraft.EntityDeleted(noteName, args.noteId.toRef))
  }

  private val renameNote = handler(spec[RenameNoteArgs]("rename_note")) { args =>
    List(EventDraft.FieldUpdated(noteName, args.noteId.toRef, Map("title" -> args.title.asJson)))
  }

  // Owner spoofing via the raw-draft escape hatch: inject a FOREIGN owner into create data.
  private val spoofCreate = handler(spec[CreateNoteArgs]("spoof_create")) { args =>
    List(
      EventDraft.EntityCreated(
        noteName,
        Map("title" -> args.title.asJson, "ownerId" -> bob.asJson)
      )
    )
  }

  // Owner reassignment via update.
  private val reassignNote = handler(spec[NoteRefArgs]("reassign_note")) { args =>
    List(EventDraft.FieldUpdated(noteName, args.noteId.toRef, Map("ownerId" -> bob.asJson)))
  }

  // Admin override: same unchecked delete, but the spec opts out of the row gate.
  private val adminDeleteSpec: CommandSpec[Any, Unit, NoteRefArgs, User] =
    new CommandSpec[Any, Unit, NoteRefArgs, User]:
      override val name: CommandName = CommandName("admin_delete_note")
      def access: AccessRule[Any, Unit, NoteRefArgs, User] = AccessRule.requireScope(adminScope)
      override def overridesWritePolicy: Boolean = true
      def validate(args: NoteRefArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
      def optimisticHint(args: NoteRefArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  private val adminDeleteNote = handler(adminDeleteSpec) { args =>
    List(EventDraft.EntityDeleted(noteName, args.noteId.toRef))
  }

  private val grantScope = handler(spec[GrantArgs]("grant_scope")) { args =>
    // Forges the proof directly (possible only from marcel.test) to exercise the writer floor
    // in isolation — real handlers go through ScopeGrantingHandler's capability.
    List(EventDraft.ScopesGranted(args.userId, Set(adminScope), new ScopeGrantProof()))
  }

  // The pre-registry grant shape: a scopes-only FieldUpdated on the system User entity. The
  // carve-out that allowed it is gone — the writer must reject it like any system write.
  private val legacyGrantScope = handler(spec[GrantArgs]("legacy_grant_scope")) { args =>
    List(
      EventDraft.FieldUpdated(
        EntityName("user"),
        args.userId.toRef,
        Map("scopes" -> PermissionScopes(Set(adminScope)).asJson)
      )
    )
  }

  private val deleteFolder = handler(spec[FolderRefArgs]("delete_folder")) { args =>
    List(EventDraft.EntityDeleted(EntityName("folder"), args.folderId.toRef))
  }

  // Scheduled-write bypass attempts: wrap the same IDOR-shaped writes in DelayedEmission /
  // CronScheduled so they would fire later under the persisted async principal.
  private val delayedDeleteNote = handler(spec[NoteRefArgs]("delayed_delete_note")) { args =>
    List(
      EventDraft.DelayedEmission(
        List(EventDraft.EntityDeleted(noteName, args.noteId.toRef)),
        runAt = Instant.ofEpochMilli(System.currentTimeMillis() + 60_000)
      )
    )
  }

  private val cronRenameNote = handler(spec[RenameNoteArgs]("cron_rename_note")) { args =>
    List(
      EventDraft.CronScheduled(
        List(
          EventDraft.FieldUpdated(noteName, args.noteId.toRef, Map("title" -> args.title.asJson))
        ),
        firstRunAt = Instant.ofEpochMilli(System.currentTimeMillis() + 60_000),
        intervalMs = 60_000
      )
    )
  }

  private val delayedCreateNote = handler(spec[CreateNoteArgs]("delayed_create_note")) { args =>
    List(
      EventDraft.DelayedEmission(
        List(Note.create(NewNote(args.title)).draft),
        runAt = Instant.ofEpochMilli(System.currentTimeMillis() + 60_000)
      )
    )
  }

  private val delayedDeleteFolder = handler(spec[FolderRefArgs]("delayed_delete_folder")) { args =>
    List(
      EventDraft.DelayedEmission(
        List(EventDraft.EntityDeleted(EntityName("folder"), args.folderId.toRef)),
        runAt = Instant.ofEpochMilli(System.currentTimeMillis() + 60_000)
      )
    )
  }

  // overridesWritePolicy command scheduling a grant: row checks are skipped, but a scheduled
  // grant can never succeed at fire time — must still be rejected at enqueue.
  private val overrideDelayedGrantSpec: CommandSpec[Any, Unit, GrantArgs, User] =
    new CommandSpec[Any, Unit, GrantArgs, User]:
      override val name: CommandName = CommandName("override_delayed_grant")
      def access: AccessRule[Any, Unit, GrantArgs, User] = AccessRule.requireScope(adminScope)
      override def overridesWritePolicy: Boolean = true
      def validate(args: GrantArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
      def optimisticHint(args: GrantArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  private val overrideDelayedGrant = handler(overrideDelayedGrantSpec) { args =>
    List(
      EventDraft.DelayedEmission(
        List(EventDraft.ScopesGranted(args.userId, Set(adminScope), new ScopeGrantProof())),
        runAt = Instant.ofEpochMilli(System.currentTimeMillis() + 60_000)
      )
    )
  }

  private val delayedGrantScope = handler(spec[GrantArgs]("delayed_grant_scope")) { args =>
    List(
      EventDraft.DelayedEmission(
        List(EventDraft.ScopesGranted(args.userId, Set(adminScope), new ScopeGrantProof())),
        runAt = Instant.ofEpochMilli(System.currentTimeMillis() + 60_000)
      )
    )
  }

  private val ownedPolicy: WriteRules[Any, Unit] =
    WriteRules.unsafe[Any, Unit](
      WriteRule.ownedBy[Note],
      WriteRule.ownedBy[Folder],
      WriteRule.ownedBy[Doc]
    )

  private def freshOpts(
      writePolicy: WriteRules[?, Unit],
      handlers: List[CommandHandler[?, Unit, Unit, ?, ?]]
  ): IO[RuntimeOptions[Unit, Unit, Unit]] =
    IO(JFiles.createTempFile("write-policy-spec-", ".db")).map { p =>
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        dbPath = p,
        entities = List(MarcelEntity.of[Note], MarcelEntity.of[Folder], MarcelEntity.of[Doc]),
        ports = (),
        handlers = handlers,
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = summon[io.circe.Encoder[Unit]],
        writePolicy = writePolicy,
        scopeRegistry = summon[ScopeRegistry[AdminScope]].erased
      )
    }

  private def seedRow(
      logPath: java.nio.file.Path,
      entity: EntityName,
      ref: Ref,
      data: Map[String, Json]
  ): IO[Unit] =
    val event: Event = Event.EntityCreated(
      EventEnvelope(EventId(s"seed-${ref.value}"), Instant.EPOCH, TxnId("seed"), None),
      entity,
      ref,
      data,
      Version(1)
    )
    EventStore.open(logPath).use(_.append(List(event)).void)

  private def rejectionCodes(attempt: Either[Throwable, ?]): List[String] =
    attempt match
      case Left(err: CommandRejectedError) => err.errors.map(OperationError.code)
      case other => fail(s"expected CommandRejectedError, got: $other")

  private val aliceNote = Ref("019e2188-bbbb-7000-8000-000000000001")

  private def seedAliceNote(logPath: java.nio.file.Path): IO[Unit] =
    seedRow(
      logPath,
      noteName,
      aliceNote,
      Map("title" -> "alice's note".asJson, "ownerId" -> alice.asJson)
    )

  test("IDOR: an unchecked delete handler cannot delete another user's row"):
    for
      opts <- freshOpts(ownedPolicy, List(deleteNote))
      _ <- seedMember(opts.dbPath, user(alice))
      _ <- seedMember(opts.dbPath, user(bob))
      _ <- seedAliceNote(opts.dbPath)
      attempt <- Runtime.create(opts).use { rt =>
        rt.invoke(
          deleteNote,
          NoteRefArgs(RefTo[Note](aliceNote.value)),
          actor = Some(bob),
          clientReqId = ClientReqId("rid-idor-delete")
        ).attempt
      }
      events <- EventStore.readAll(opts.dbPath)
    yield
      assertEquals(rejectionCodes(attempt), List("NOT_OWNER"))
      assert(
        events.exists {
          case ev: Event.CommandRejected =>
            ev.errors.map(OperationError.code) == List("NOT_OWNER")
          case _ => false
        },
        s"expected persisted CommandRejected(NOT_OWNER): $events"
      )
      assert(
        !events.exists(_.isInstanceOf[Event.EntityDeleted]),
        s"the delete must not persist: $events"
      )

  test("IDOR: an unchecked update handler cannot rename another user's row"):
    for
      opts <- freshOpts(ownedPolicy, List(renameNote))
      _ <- seedMember(opts.dbPath, user(alice))
      _ <- seedMember(opts.dbPath, user(bob))
      _ <- seedAliceNote(opts.dbPath)
      attempt <- Runtime.create(opts).use { rt =>
        rt.invoke(
          renameNote,
          RenameNoteArgs(RefTo[Note](aliceNote.value), "bob was here"),
          actor = Some(bob),
          clientReqId = ClientReqId("rid-idor-update")
        ).attempt
      }
    yield assertEquals(rejectionCodes(attempt), List("NOT_OWNER"))

  test("the owner can still delete and update their own row"):
    for
      opts <- freshOpts(ownedPolicy, List(renameNote, deleteNote))
      _ <- seedMember(opts.dbPath, user(alice))
      _ <- seedAliceNote(opts.dbPath)
      events <- Runtime.create(opts).use { rt =>
        for
          renamed <- rt.invoke(
            renameNote,
            RenameNoteArgs(RefTo[Note](aliceNote.value), "still mine"),
            actor = Some(alice),
            clientReqId = ClientReqId("rid-own-update")
          )
          deleted <- rt.invoke(
            deleteNote,
            NoteRefArgs(RefTo[Note](aliceNote.value)),
            actor = Some(alice),
            clientReqId = ClientReqId("rid-own-delete")
          )
        yield renamed ++ deleted
      }
    yield
      assert(events.exists(_.isInstanceOf[Event.FieldUpdated]), s"expected update: $events")
      assert(events.exists(_.isInstanceOf[Event.EntityDeleted]), s"expected delete: $events")

  test("create stamps the @ownedBy field from the actor; the persisted event carries it"):
    for
      opts <- freshOpts(ownedPolicy, List(createNote))
      _ <- seedMember(opts.dbPath, user(alice))
      events <- Runtime.create(opts).use { rt =>
        rt.invoke(
          createNote,
          CreateNoteArgs("mine"),
          actor = Some(alice),
          clientReqId = ClientReqId("rid-stamp")
        )
      }
    yield
      val created = events.collectFirst { case ev: Event.EntityCreated => ev }
      assertEquals(
        created.flatMap(_.data.get("ownerId")),
        Some(alice.asJson),
        s"expected the stamped owner on the persisted create: $events"
      )

  test("owner spoofing via raw draft data is rejected with NOT_OWNER"):
    for
      opts <- freshOpts(ownedPolicy, List(spoofCreate))
      _ <- seedMember(opts.dbPath, user(alice))
      _ <- seedMember(opts.dbPath, user(bob))
      attempt <- Runtime.create(opts).use { rt =>
        rt.invoke(
          spoofCreate,
          CreateNoteArgs("for bob, allegedly"),
          actor = Some(alice),
          clientReqId = ClientReqId("rid-spoof")
        ).attempt
      }
    yield assertEquals(rejectionCodes(attempt), List("NOT_OWNER"))

  test("anonymous actors cannot create owned rows (owner field never stamped)"):
    val publicCreate =
      handler(
        new CommandSpec[Any, Unit, CreateNoteArgs, Unit]:
          override val name: CommandName = CommandName("public_create_note")
          def access: AccessRule[Any, Unit, CreateNoteArgs, Unit] = AccessRule.public
          def validate(args: CreateNoteArgs, db: TypedDb[Any], clock: Clock): List[OperationError] =
            Nil
          def optimisticHint(args: CreateNoteArgs, db: TypedDb[Any]): List[EventDraft] = Nil
      ) { args => List(Note.create(NewNote(args.title)).draft) }
    for
      opts <- freshOpts(ownedPolicy, List(publicCreate))
      attempt <- Runtime.create(opts).use { rt =>
        rt.invoke(
          publicCreate,
          CreateNoteArgs("nobody's"),
          actor = None,
          clientReqId = ClientReqId("rid-anon")
        ).attempt
      }
    yield assertEquals(rejectionCodes(attempt), List("REQUIRED_FIELD_MISSING"))

  test("the @ownedBy field is immutable through updates (OWNER_FIELD_IMMUTABLE)"):
    for
      opts <- freshOpts(ownedPolicy, List(reassignNote))
      _ <- seedMember(opts.dbPath, user(alice))
      _ <- seedMember(opts.dbPath, user(bob))
      _ <- seedAliceNote(opts.dbPath)
      attempt <- Runtime.create(opts).use { rt =>
        rt.invoke(
          reassignNote,
          NoteRefArgs(RefTo[Note](aliceNote.value)),
          actor = Some(alice), // even the owner cannot give the row away
          clientReqId = ClientReqId("rid-reassign")
        ).attempt
      }
    yield assertEquals(rejectionCodes(attempt), List("OWNER_FIELD_IMMUTABLE"))

  test("overridesWritePolicy: a scope-gated admin command may delete any user's row"):
    for
      opts <- freshOpts(ownedPolicy, List(adminDeleteNote))
      _ <- seedMember(opts.dbPath, user(alice))
      _ <- seedMember(opts.dbPath, user(bob, adminScope))
      _ <- seedAliceNote(opts.dbPath)
      events <- Runtime.create(opts).use { rt =>
        rt.invoke(
          adminDeleteNote,
          NoteRefArgs(RefTo[Note](aliceNote.value)),
          actor = Some(bob),
          clientReqId = ClientReqId("rid-admin-delete")
        )
      }
    yield assert(events.exists(_.isInstanceOf[Event.EntityDeleted]), s"expected delete: $events")

  test("an entity without a declared write rule is not writable (fail closed)"):
    for
      opts <- freshOpts(WriteRules.unsafe[Any, Unit](), List(createNote))
      _ <- seedMember(opts.dbPath, user(alice))
      attempt <- Runtime.create(opts).use { rt =>
        rt.invoke(
          createNote,
          CreateNoteArgs("no rule"),
          actor = Some(alice),
          clientReqId = ClientReqId("rid-norule")
        ).attempt
      }
    yield assertEquals(rejectionCodes(attempt), List("WRITE_RULE_MISSING"))

  test("cascaded child deletes are checked against the root actor (no privilege laundering)"):
    val aliceFolder = Ref("019e2188-cccc-7000-8000-000000000001")
    val bobDoc = Ref("019e2188-dddd-7000-8000-000000000001")
    for
      opts <- freshOpts(ownedPolicy, List(deleteFolder))
      _ <- seedMember(opts.dbPath, user(alice))
      _ <- seedMember(opts.dbPath, user(bob))
      _ <- seedRow(
        opts.dbPath,
        EntityName("folder"),
        aliceFolder,
        Map("name" -> "shared".asJson, "ownerId" -> alice.asJson)
      )
      _ <- seedRow(
        opts.dbPath,
        EntityName("doc"),
        bobDoc,
        Map("folderId" -> RefTo[Folder](aliceFolder.value).asJson, "ownerId" -> bob.asJson)
      )
      attempt <- Runtime.create(opts).use { rt =>
        rt.invoke(
          deleteFolder,
          FolderRefArgs(RefTo[Folder](aliceFolder.value)),
          actor = Some(alice), // owns the folder, does NOT own bob's doc inside it
          clientReqId = ClientReqId("rid-cascade")
        ).attempt
      }
      events <- EventStore.readAll(opts.dbPath)
    yield
      assertEquals(rejectionCodes(attempt), List("NOT_OWNER"))
      assert(
        !events.exists(_.isInstanceOf[Event.EntityDeleted]),
        s"nothing may be deleted when a cascaded child is out of scope: $events"
      )

  test("DelayedEmission cannot smuggle a delete of another user's row past the gate"):
    for
      opts <- freshOpts(ownedPolicy, List(delayedDeleteNote))
      _ <- seedMember(opts.dbPath, user(alice))
      _ <- seedMember(opts.dbPath, user(bob))
      _ <- seedAliceNote(opts.dbPath)
      attempt <- Runtime.create(opts).use { rt =>
        rt.invoke(
          delayedDeleteNote,
          NoteRefArgs(RefTo[Note](aliceNote.value)),
          actor = Some(bob),
          clientReqId = ClientReqId("rid-delayed-idor")
        ).attempt
      }
      events <- EventStore.readAll(opts.dbPath)
    yield
      assertEquals(rejectionCodes(attempt), List("NOT_OWNER"))
      assert(
        !events.exists(_.isInstanceOf[Event.JobRequested]),
        s"the delayed job must not be enqueued: $events"
      )

  test("CronScheduled cannot smuggle an update of another user's row past the gate"):
    for
      opts <- freshOpts(ownedPolicy, List(cronRenameNote))
      _ <- seedMember(opts.dbPath, user(alice))
      _ <- seedMember(opts.dbPath, user(bob))
      _ <- seedAliceNote(opts.dbPath)
      attempt <- Runtime.create(opts).use { rt =>
        rt.invoke(
          cronRenameNote,
          RenameNoteArgs(RefTo[Note](aliceNote.value), "bob's cron"),
          actor = Some(bob),
          clientReqId = ClientReqId("rid-cron-idor")
        ).attempt
      }
    yield assertEquals(rejectionCodes(attempt), List("NOT_OWNER"))

  test("the owner may schedule a delayed write to their own row"):
    for
      opts <- freshOpts(ownedPolicy, List(delayedDeleteNote))
      _ <- seedMember(opts.dbPath, user(alice))
      _ <- seedAliceNote(opts.dbPath)
      events <- Runtime.create(opts).use { rt =>
        rt.invoke(
          delayedDeleteNote,
          NoteRefArgs(RefTo[Note](aliceNote.value)),
          actor = Some(alice),
          clientReqId = ClientReqId("rid-delayed-own")
        )
      }
    yield assert(
      events.exists(_.isInstanceOf[Event.JobRequested]),
      s"the owner's delayed delete must enqueue: $events"
    )

  test("scheduled updates must target rows that exist at scheduling time"):
    val ghost = RefTo[Note]("019e2188-eeee-7000-8000-000000000bad")
    for
      opts <- freshOpts(ownedPolicy, List(cronRenameNote))
      _ <- seedMember(opts.dbPath, user(alice))
      attempt <- Runtime.create(opts).use { rt =>
        rt.invoke(
          cronRenameNote,
          RenameNoteArgs(ghost, "ghost"),
          actor = Some(alice),
          clientReqId = ClientReqId("rid-sched-ghost")
        ).attempt
      }
    yield assertEquals(rejectionCodes(attempt), List("SCHEDULED_WRITE_TARGET_MISSING"))

  test("scheduled creates carry the stamped owner inside the persisted job payload"):
    for
      opts <- freshOpts(ownedPolicy, List(delayedCreateNote))
      _ <- seedMember(opts.dbPath, user(alice))
      events <- Runtime.create(opts).use { rt =>
        rt.invoke(
          delayedCreateNote,
          CreateNoteArgs("later"),
          actor = Some(alice),
          clientReqId = ClientReqId("rid-delayed-stamp")
        )
      }
    yield
      val payload = events.collectFirst { case ev: Event.JobRequested => ev.payload }
      assert(payload.isDefined, s"expected a JobRequested: $events")
      val raw = payload.get.noSpaces
      assert(
        raw.contains("ownerId") && raw.contains(alice.value),
        s"the nested create must carry the stamped owner: $raw"
      )

  test("scheduled deletes expand cascades at enqueue — no privilege laundering on a delay"):
    val aliceFolder = Ref("019e2188-cccc-7000-8000-000000000002")
    val bobDoc = Ref("019e2188-dddd-7000-8000-000000000002")
    for
      opts <- freshOpts(ownedPolicy, List(delayedDeleteFolder))
      _ <- seedMember(opts.dbPath, user(alice))
      _ <- seedMember(opts.dbPath, user(bob))
      _ <- seedRow(
        opts.dbPath,
        EntityName("folder"),
        aliceFolder,
        Map("name" -> "shared".asJson, "ownerId" -> alice.asJson)
      )
      _ <- seedRow(
        opts.dbPath,
        EntityName("doc"),
        bobDoc,
        Map("folderId" -> RefTo[Folder](aliceFolder.value).asJson, "ownerId" -> bob.asJson)
      )
      attempt <- Runtime.create(opts).use { rt =>
        rt.invoke(
          delayedDeleteFolder,
          FolderRefArgs(RefTo[Folder](aliceFolder.value)),
          actor = Some(alice), // owns the folder, NOT bob's doc that would cascade
          clientReqId = ClientReqId("rid-delayed-cascade")
        ).attempt
      }
      events <- EventStore.readAll(opts.dbPath)
    yield
      assertEquals(rejectionCodes(attempt), List("NOT_OWNER"))
      assert(
        !events.exists(_.isInstanceOf[Event.JobRequested]),
        s"the delayed job must not be enqueued: $events"
      )

  test("scheduled deletes whose cascade stays within the actor's rows are allowed"):
    val aliceFolder = Ref("019e2188-cccc-7000-8000-000000000003")
    val aliceDoc = Ref("019e2188-dddd-7000-8000-000000000003")
    for
      opts <- freshOpts(ownedPolicy, List(delayedDeleteFolder))
      _ <- seedMember(opts.dbPath, user(alice))
      _ <- seedRow(
        opts.dbPath,
        EntityName("folder"),
        aliceFolder,
        Map("name" -> "mine".asJson, "ownerId" -> alice.asJson)
      )
      _ <- seedRow(
        opts.dbPath,
        EntityName("doc"),
        aliceDoc,
        Map("folderId" -> RefTo[Folder](aliceFolder.value).asJson, "ownerId" -> alice.asJson)
      )
      events <- Runtime.create(opts).use { rt =>
        rt.invoke(
          delayedDeleteFolder,
          FolderRefArgs(RefTo[Folder](aliceFolder.value)),
          actor = Some(alice),
          clientReqId = ClientReqId("rid-delayed-cascade-own")
        )
      }
    yield assert(
      events.exists(_.isInstanceOf[Event.JobRequested]),
      s"the owner's delayed cascade delete must enqueue: $events"
    )

  test("overridesWritePolicy commands still cannot schedule scope grants"):
    for
      opts <- freshOpts(ownedPolicy, List(overrideDelayedGrant))
      _ <- seedMember(opts.dbPath, user(alice, adminScope))
      _ <- seedMember(opts.dbPath, user(bob))
      attempt <- Runtime.create(opts).use { rt =>
        rt.invoke(
          overrideDelayedGrant,
          GrantArgs(bob),
          actor = Some(alice),
          clientReqId = ClientReqId("rid-override-delayed-grant")
        ).attempt
      }
    yield assertEquals(rejectionCodes(attempt), List("SCOPES_WRITE_FORBIDDEN"))

  test("scope grants cannot be scheduled, even by a satisfying grantor"):
    val gatedPolicy = ownedPolicy.userScopesGrantedBy(AccessRule.requireScope(adminScope))
    for
      opts <- freshOpts(gatedPolicy, List(delayedGrantScope))
      _ <- seedMember(opts.dbPath, user(alice, adminScope))
      _ <- seedMember(opts.dbPath, user(bob))
      attempt <- Runtime.create(opts).use { rt =>
        rt.invoke(
          delayedGrantScope,
          GrantArgs(bob),
          actor = Some(alice), // holds the scope — still not schedulable
          clientReqId = ClientReqId("rid-delayed-grant")
        ).attempt
      }
    yield assertEquals(rejectionCodes(attempt), List("SCOPES_WRITE_FORBIDDEN"))

  test("the framework append path (jobs/event handlers) cannot grant scopes"):
    for
      opts <- freshOpts(ownedPolicy, Nil)
      _ <- seedMember(opts.dbPath, user(bob))
      attempt <- Runtime.create(opts).use { rt =>
        rt.appendBatch(
          List(EventDraft.ScopesGranted(bob, Set(adminScope), new ScopeGrantProof()))
        ).attempt
      }
    yield attempt match
      case Left(err: CommandRejectedError) =>
        assertEquals(err.errors.map(OperationError.code), List("SCOPES_WRITE_FORBIDDEN"))
      case other => fail(s"expected CommandRejectedError, got: $other")

  test("the FieldUpdated scopes carve-out is gone: legacy grant shape dies as a system write"):
    val gatedPolicy = ownedPolicy.userScopesGrantedBy(AccessRule.requireScope(adminScope))
    for
      opts <- freshOpts(gatedPolicy, List(legacyGrantScope))
      _ <- seedMember(opts.dbPath, user(alice, adminScope))
      _ <- seedMember(opts.dbPath, user(bob))
      attempt <- Runtime.create(opts).use { rt =>
        rt.invoke(
          legacyGrantScope,
          GrantArgs(bob),
          actor = Some(alice), // satisfies the grant rule — shape is rejected regardless
          clientReqId = ClientReqId("rid-legacy-grant")
        ).attempt
      }
    yield assertEquals(rejectionCodes(attempt), List("SYSTEM_ENTITY_NOT_WRITABLE"))

  test("scope grant without a declared userScopesGrantedBy rule is rejected"):
    for
      opts <- freshOpts(ownedPolicy, List(grantScope))
      _ <- seedMember(opts.dbPath, user(alice))
      _ <- seedMember(opts.dbPath, user(bob))
      attempt <- Runtime.create(opts).use { rt =>
        rt.invoke(
          grantScope,
          GrantArgs(bob),
          actor = Some(alice),
          clientReqId = ClientReqId("rid-grant-norule")
        ).attempt
      }
    yield assertEquals(rejectionCodes(attempt), List("SCOPES_WRITE_FORBIDDEN"))

  test("scope grant routed through the declared rule: holder may grant, non-holder may not"):
    val gatedPolicy = ownedPolicy.userScopesGrantedBy(AccessRule.requireScope(adminScope))
    for
      deniedOpts <- freshOpts(gatedPolicy, List(grantScope))
      allowedOpts <- freshOpts(gatedPolicy, List(grantScope))
      _ <- seedMember(deniedOpts.dbPath, user(alice))
      _ <- seedMember(deniedOpts.dbPath, user(bob))
      _ <- seedMember(allowedOpts.dbPath, user(alice, adminScope))
      _ <- seedMember(allowedOpts.dbPath, user(bob))
      denied <- Runtime.create(deniedOpts).use { rt =>
        rt.invoke(
          grantScope,
          GrantArgs(bob),
          actor = Some(alice), // no admin scope
          clientReqId = ClientReqId("rid-grant-denied")
        ).attempt
      }
      allowed <- Runtime.create(allowedOpts).use { rt =>
        rt.invoke(
          grantScope,
          GrantArgs(bob),
          actor = Some(alice), // holds admin scope
          clientReqId = ClientReqId("rid-grant-ok")
        )
      }
    yield
      assertEquals(rejectionCodes(denied), List("FORBIDDEN"))
      assert(
        allowed.exists {
          case ev: Event.UserScopesGranted => ev.userId == bob && ev.scopes == Set(adminScope)
          case _ => false
        },
        s"expected a UserScopesGranted event: $allowed"
      )

  test("optimistic draftsToEvents stamps the owner from the viewer"):
    val defs = Map(noteName -> (MarcelEntity.of[Note]: EntityDef[?]))
    val drafts = List(Note.create(NewNote("optimistic")).draft)
    val events =
      Optimistic.draftsToEvents(drafts, ClientReqId.fresh(), defs, actor = Some(alice))
    events.collectFirst { case ev: Event.EntityCreated => ev } match
      case Some(ev) => assertEquals(ev.data.get("ownerId"), Some(alice.asJson))
      case None => fail(s"expected an optimistic EntityCreated: $events")

  test("optimistic draftsToEvents leaves the owner absent for anonymous viewers"):
    val defs = Map(noteName -> (MarcelEntity.of[Note]: EntityDef[?]))
    val drafts = List(Note.create(NewNote("anon")).draft)
    val events = Optimistic.draftsToEvents(drafts, ClientReqId.fresh(), defs, actor = None)
    events.collectFirst { case ev: Event.EntityCreated => ev } match
      case Some(ev) => assertEquals(ev.data.get("ownerId"), None)
      case None => fail(s"expected an optimistic EntityCreated: $events")

  test("@ownedBy: the input shape cannot declare the owner field"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.read.*

      @ownedBy("ownerId")
      case class Item(
          id: RefTo[Item],
          createdAt: Instant,
          updatedAt: Instant,
          title: String,
          ownerId: RefTo[User]
      ) extends Entity[Item] derives MarcelCodec, MarcelEntity:
        def owner(using db: TypedDb[Any]): Option[User] = ownerId.resolve

      case class NewItem(title: String, ownerId: RefTo[User]) derives MarcelCodec

      val draft = EventDraft.createEntity[Item](NewItem("x", RefTo[User]("u1")))
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(errors.nonEmpty, "expected the owner field on the input shape to be rejected")
    assert(
      msg.contains("@ownedBy owner field") && msg.contains("impersonation"),
      s"error should explain the owner exclusion, got: $msg"
    )

  test("@ownedBy: a patch shape cannot hold the owner field"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.read.*

      @ownedBy("ownerId")
      case class Item(
          id: RefTo[Item],
          createdAt: Instant,
          updatedAt: Instant,
          title: String,
          ownerId: RefTo[User]
      ) extends Entity[Item] derives MarcelCodec, MarcelEntity:
        def owner(using db: TypedDb[Any]): Option[User] = ownerId.resolve

      case class ItemOwner(ownerId: RefTo[User]) extends PatchShape[Item] derives PatchSchema
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(errors.nonEmpty, "expected the owner field on a patch shape to be rejected")
    assert(msg.contains("@ownedBy owner field"), s"error should name the owner field, got: $msg")

  test("@ownedBy: rejects optional owner fields"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.read.*

      @ownedBy("ownerId")
      case class Item(
          id: RefTo[Item],
          createdAt: Instant,
          updatedAt: Instant,
          ownerId: Option[RefTo[User]]
      ) extends Entity[Item] derives MarcelCodec, MarcelEntity:
        def owner(using db: TypedDb[Any]): Option[User] = ownerId.resolve
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(errors.nonEmpty, "expected an optional owner field to be rejected")
    assert(
      msg.contains("must be a required RefTo[User]"),
      s"error should require RefTo[User], got: $msg"
    )

  test("@ownedBy: rejects unknown fields"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*

      @ownedBy("nope")
      case class Item(
          id: RefTo[Item],
          createdAt: Instant,
          updatedAt: Instant,
          title: String
      ) extends Entity[Item] derives MarcelCodec, MarcelEntity
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(errors.nonEmpty, "expected an unknown owner field to be rejected")
    assert(msg.contains("unknown field 'nope'"), s"error should name the field, got: $msg")

  test("WriteRule.ownedBy requires the @ownedBy annotation"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.policy.*

      case class Plain(
          id: RefTo[Plain],
          createdAt: Instant,
          updatedAt: Instant,
          title: String
      ) extends Entity[Plain] derives MarcelCodec, MarcelEntity

      val entry = WriteRule.ownedBy[Plain]
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(errors.nonEmpty, "expected WriteRule.ownedBy on an unannotated entity to fail")
    assert(
      msg.contains("requires the entity to declare its owner field"),
      s"error should point at @ownedBy, got: $msg"
    )

  test("WriteRules.exhaustive rejects a schema entity without a write rule"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.policy.*

      case class Project(
          id: RefTo[Project],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) extends Entity[Project] derives MarcelCodec, MarcelEntity

      case class Task(
          id: RefTo[Task],
          createdAt: Instant,
          updatedAt: Instant,
          title: String
      ) extends Entity[Task] derives MarcelCodec, MarcelEntity

      type Schema = (projects: Project, tasks: Task)

      val rules = WriteRules.exhaustive[Schema, Unit](
        WriteRule.authenticated[Project]
      )
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(errors.nonEmpty, "expected the missing entity to fail compilation")
    assert(
      msg.contains("must name every app entity exactly once") && msg.contains("missing: Task"),
      s"error should name the missing entity, got: $msg"
    )

  test("WriteRules.exhaustive accepts one rule per entity"):
    val rules = WriteRules.exhaustive[(notes: Note, folders: Folder, docs: Doc), Unit](
      WriteRule.ownedBy[Note],
      WriteRule.ownedBy[Folder],
      WriteRule.ownedBy[Doc]
    )
    assertEquals(
      rules.entries.map(_.entityName),
      List(EntityName("note"), EntityName("folder"), EntityName("doc"))
    )

  test("the preview of an owned create carries the placeholder owner sentinel"):
    val Created(preview, _) = Note.create(NewNote("preview"))
    assertEquals(preview.ownerId, RefTo[User](Created.PlaceholderOwnerId))
