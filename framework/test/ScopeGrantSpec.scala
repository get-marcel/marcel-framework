package marcel.test

import java.time.Instant

import cats.effect.IO
import io.circe.Codec
import marcel.boot.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.server.*
import marcel.values.*
import marcel.write.*
import marcel.test.AppAccessFixtures.seedMember
import marcel.appaccess.{
  AccessPolicy,
  AdmissionRoles,
  ApprovalAuthority,
  DeclaredAccess,
  EntryPolicy,
  ManagementReach,
  PeopleAuthority,
  PeopleGrants
}
import marcel.effects.{Clock, CommandPortRegistry}
import app.ScopeFixtures.{AppScope, CollidingScope, OnlyManageMembers}
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import scala.concurrent.duration.*
import marcel.i18n.TestMessages

/** End-to-end coverage of the sealed scope catalog + capability-gated grants: budget enforcement at
  * mint time, the writer floor underneath, registry boot checks, orphan grandfathering, replay
  * determinism of grant/revoke deltas, and the migration seed path.
  */
class ScopeGrantSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 10.seconds

  private val alice = RefTo[User]("019e2188-aaaa-7000-8000-00000000a11c")
  private val bob = RefTo[User]("019e2188-aaaa-7000-8000-00000000b0b0")

  private def user(id: RefTo[User], scopes: PermissionScope*): User =
    User(
      id = id,
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      email = Email.unsafe(s"${id.value.takeRight(4)}@example.com"),
      isActive = true,
      scopes = PermissionScopes(scopes.toSet)
    )

  case class GrantArgs(userId: RefTo[User]) derives Codec.AsObject

  private def grantSpec(commandName: String): CommandSpec[Any, Unit, GrantArgs, User] =
    new CommandSpec[Any, Unit, GrantArgs, User]:
      override val name: CommandName = CommandName(commandName)
      def access: AccessRule[Any, Unit, GrantArgs, User] = AccessRule.authenticated
      def validate(args: GrantArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
      def optimisticHint(args: GrantArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  private def grantingHandler(
      commandName: String,
      budget: Set[PermissionScope],
      attempted: MarcelScope,
      revokeInstead: Boolean = false
  ): CommandHandler[Any, Unit, Unit, GrantArgs, User] =
    new ScopeGrantingHandler[Any, Unit, Unit, GrantArgs, User](grantSpec(commandName)):
      val grantable: Set[PermissionScope] = budget
      def handleGrant(args: GrantArgs, actor: User, ports: Unit, scopes: ScopeGrant)(using
          db: TypedDb[Any]
      ): Either[OperationError, List[EventDraft]] =
        db.view[User].find(args.userId) match
          case None =>
            Left(
              OperationError.Form(
                "USER_NOT_FOUND",
                TestMessages.text("no such user")
              )
            )
          case Some(target) =>
            val minted =
              if revokeInstead then scopes.revoke(target, attempted)
              else scopes.grant(target, attempted)
            minted.map(List(_))

  private def freshOpts(
      handlers: List[CommandHandler[?, Unit, Unit, ?, ?]],
      registry: ScopeRegistry[?] = summon[ScopeRegistry[AppScope]],
      grantedBy: Option[AccessRule[Any, Unit, User, User]] = Some(
        AccessRule.requireScope(AppScope.ManageMembers)
      ),
      migrations: List[Migration[Any]] = Nil
  ): IO[RuntimeOptions[Unit, Unit, Unit]] =
    IO(JFiles.createTempFile("scope-grant-spec-", ".db")).map { p =>
      val basePolicy = WriteRules.unsafe[Any, Unit]()
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        dbPath = p,
        entities = Nil,
        ports = (),
        handlers = handlers,
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = summon[io.circe.Encoder[Unit]],
        writePolicy = grantedBy.fold(basePolicy)(basePolicy.userScopesGrantedBy),
        scopeRegistry = registry.erased,
        migrations = migrations
      )
    }

  private def scopesOf(state: RawDb, id: RefTo[User]): Set[PermissionScope] =
    state
      .getOrElse(EntityName("user"), Map.empty)
      .get(id.toRef)
      .flatMap(_.get("scopes"))
      .flatMap(_.as[PermissionScopes].toOption)
      .fold(Set.empty[PermissionScope])(_.values)

  test("end-to-end: within-budget grant persists UserScopesGranted and unions User.scopes"):
    val promote = grantingHandler(
      "promote_accountant",
      budget = Set(AppScope.Accountant.permission),
      attempted = AppScope.Accountant
    )
    for
      opts <- freshOpts(List(promote))
      _ <- seedMember(opts.dbPath, user(alice, AppScope.ManageMembers.permission))
      _ <- seedMember(opts.dbPath, user(bob, AppScope.Auditor.permission))
      result <- Runtime.create(opts).use { rt =>
        rt.invoke(
          promote,
          GrantArgs(bob),
          actor = Some(alice),
          clientReqId = ClientReqId("rid-grant-ok")
        ).product(rt.state.map(rowsInMemory))
      }
      (events, state) = result
    yield
      // The persisted shape must be the NATIVE event — a regression back to a legacy
      // scopes FieldUpdated would project the same final state, so check the log entry.
      assert(
        events.exists {
          case ev: Event.UserScopesGranted =>
            ev.userId == bob && ev.scopes == Set(AppScope.Accountant.permission)
          case _ => false
        },
        s"expected a native UserScopesGranted event, got: $events"
      )
      assert(
        !events.exists(_.isInstanceOf[Event.FieldUpdated]),
        s"a grant must not ride a FieldUpdated: $events"
      )
      assertEquals(
        scopesOf(state, bob),
        Set(AppScope.Auditor.permission, AppScope.Accountant.permission)
      )

  test("budget violation: minting outside grantable fails, nothing persisted"):
    val sneaky = grantingHandler(
      "promote_accountant_sneaky",
      budget = Set(AppScope.Accountant.permission),
      attempted = AppScope.ManageMembers // outside the declared budget
    )
    for
      opts <- freshOpts(List(sneaky))
      _ <- seedMember(opts.dbPath, user(alice, AppScope.ManageMembers.permission))
      _ <- seedMember(opts.dbPath, user(bob))
      result <- Runtime.create(opts).use { rt =>
        rt.invoke(
          sneaky,
          GrantArgs(bob),
          actor = Some(alice),
          clientReqId = ClientReqId("rid-budget")
        ).attempt
          .product(rt.state.map(rowsInMemory))
      }
      (attempt, state) = result
    yield
      attempt match
        case Left(err: CommandRejectedError) =>
          assertEquals(err.errors.map(OperationError.code), List("SCOPE_BUDGET_EXCEEDED"))
        case other => fail(s"expected SCOPE_BUDGET_EXCEEDED rejection, got: $other")
      assertEquals(scopesOf(state, bob), Set.empty[PermissionScope])

  test("grantor failing the userScopesGrantedBy rule is rejected by the writer"):
    val promote = grantingHandler(
      "promote_accountant_unauth",
      budget = Set(AppScope.Accountant.permission),
      attempted = AppScope.Accountant
    )
    for
      opts <- freshOpts(List(promote))
      _ <- seedMember(opts.dbPath, user(alice))
      _ <- seedMember(opts.dbPath, user(bob))
      attempt <- Runtime.create(opts).use { rt =>
        rt.invoke(
          promote,
          GrantArgs(bob),
          actor = Some(alice),
          clientReqId = ClientReqId("rid-grantor")
        ).attempt
      }
    yield attempt match
      case Left(err: CommandRejectedError) =>
        assertEquals(err.errors.map(OperationError.code), List("FORBIDDEN"))
      case other => fail(s"expected FORBIDDEN rejection, got: $other")

  test("boot fails when a handler budget names a scope outside the registry"):
    val phantom = grantingHandler(
      "grant_phantom",
      budget = Set(PermissionScope.MarcelAdmin, AppScope.Accountant.permission),
      attempted = AppScope.Accountant
    )
    // Registry deliberately missing Accountant: budget ⊄ registry.
    val tinyRegistry = summon[ScopeRegistry[OnlyManageMembers]]
    for
      opts <- freshOpts(List(phantom), registry = tinyRegistry)
      attempt <- Runtime.create(opts).use(_ => IO.unit).attempt
    yield attempt match
      case Left(err: IllegalStateException) =>
        assert(err.getMessage.contains("grantable budget outside the ScopeRegistry"))
      case other => fail(s"expected boot failure, got: $other")

  test("boot fails when the declared access names a scope outside the registry"):
    val accountantInvites = PeopleAuthority(
      AppScope.ManageMembers.permission,
      PeopleGrants(
        canInvite = true,
        assignableRoles = AdmissionRoles(AppScope.Accountant),
        management = ManagementReach.Nobody
      )
    )
    val access = DeclaredAccess(
      AccessPolicy(EntryPolicy.InviteOnly, ApprovalAuthority.Undeclared, List(accountantInvites)),
      builderRoles = Set(AppScope.ManageMembers.permission)
    )
    val tinyRegistry = summon[ScopeRegistry[OnlyManageMembers]]
    for
      opts <- freshOpts(Nil, registry = tinyRegistry)
      attempt <- Runtime.create(opts.copy(access = access)).use(_ => IO.unit).attempt
    yield attempt match
      case Left(err: IllegalStateException) =>
        assert(err.getMessage.contains("declared access names 'Accountant'"), err.getMessage)
        assert(!err.getMessage.contains("'ManageMembers'"), err.getMessage)
      case other => fail(s"expected boot failure, got: $other")

  test("boot fails when an app scope shadows the framework-reserved 'marcel' prefix"):
    val collidingRegistry = summon[ScopeRegistry[CollidingScope]]
    for
      opts <- freshOpts(Nil, registry = collidingRegistry)
      attempt <- Runtime.create(opts).use(_ => IO.unit).attempt
    yield attempt match
      case Left(err: IllegalStateException) =>
        assert(err.getMessage.contains("reserved (case-insensitively"))
        assert(err.getMessage.contains("'marcelPower'"), "message must quote the offending value")
      case other => fail(s"expected boot failure, got: $other")

  test("orphaned scopes on replay are grandfathered: boot succeeds, scope stays inert"):
    for
      opts <- freshOpts(Nil)
      // bob holds a scope that is not (anymore) in the registry — historical grant.
      _ <- seedMember(opts.dbPath, user(bob, PermissionScope("RemovedScope")))
      state <- Runtime.create(opts).use(_.state.map(rowsInMemory))
    yield assertEquals(scopesOf(state, bob), Set(PermissionScope("RemovedScope")))

  test("replay determinism: grant then revoke deltas re-project to the same scopes"):
    val promote = grantingHandler(
      "promote_auditor",
      budget = Set(AppScope.Auditor.permission, AppScope.Accountant.permission),
      attempted = AppScope.Auditor
    )
    val demote = grantingHandler(
      "demote_accountant",
      budget = Set(AppScope.Accountant.permission),
      attempted = AppScope.Accountant,
      revokeInstead = true
    )
    for
      opts <- freshOpts(List(promote, demote))
      _ <- seedMember(opts.dbPath, user(alice, AppScope.ManageMembers.permission))
      _ <- seedMember(opts.dbPath, user(bob, AppScope.Accountant.permission))
      live <- Runtime.create(opts).use { rt =>
        rt.invoke(
          promote,
          GrantArgs(bob),
          actor = Some(alice),
          clientReqId = ClientReqId("rid-p")
        ) *>
          rt.invoke(
            demote,
            GrantArgs(bob),
            actor = Some(alice),
            clientReqId = ClientReqId("rid-d")
          ) *> rt.state.map(rowsInMemory)
      }
      // Second boot: replay alone must land on the exact same projection as the live appends.
      replayed <- Runtime.create(opts).use(_.state.map(rowsInMemory))
    yield
      assertEquals(live, replayed)
      assertEquals(scopesOf(replayed, bob), Set(AppScope.Auditor.permission))

  test("migration seed: scopeGrant grants MarcelAdmin on the system path"):
    val seedAdmin = new Migration[Any]:
      def date = java.time.LocalDate.of(2026, 6, 11)
      def slug = "seed-admin-scope"
      override def run(using
          db: TypedDb[Any],
          clock: marcel.effects.Clock,
          random: marcel.effects.Random,
          cap: marcel.effects.ReadEffect
      ): List[EventDraft] =
        // Target ONE user by email, like the users-and-auth skill's guarded seed — never a
        // grant-to-everyone sweep.
        db.view[User].all.filter(_.email == Email.unsafe("a11c@example.com")).flatMap { u =>
          scopeGrant
            .grantScopes(u, Set(PermissionScope.MarcelAdmin))
            .fold(err => throw new RuntimeException(s"seed grant failed: $err"), List(_))
        }
    for
      opts <- freshOpts(Nil, migrations = List(seedAdmin))
      _ <- seedMember(opts.dbPath, user(alice))
      state <- Runtime.create(opts).use(_.state.map(rowsInMemory))
    yield assertEquals(scopesOf(state, alice), Set(PermissionScope.MarcelAdmin))

  test("same-batch bootstrap: create user + grant against the Created preview tempid"):
    val seedPrivileged = new Migration[Any]:
      def date = java.time.LocalDate.of(2026, 6, 11)
      def slug = "seed-privileged-user"
      override def run(using
          db: TypedDb[Any],
          clock: marcel.effects.Clock,
          random: marcel.effects.Random,
          cap: marcel.effects.ReadEffect
      ): List[EventDraft] =
        val Created(admin, userDraft) = User.create(
          NewUser(
            email = Email.unsafe("boot@example.com"),
            isActive = true
          )
        )
        userDraft :: scopeGrant
          .grant(admin, AppScope.ManageMembers)
          .fold(err => throw new RuntimeException(s"seed grant failed: $err"), List(_))
    for
      opts <- freshOpts(Nil, migrations = List(seedPrivileged))
      state <- Runtime.create(opts).use(_.state.map(rowsInMemory))
      seeded = state
        .getOrElse(EntityName("user"), Map.empty)
        .collectFirst {
          case (ref, row) if row.get("email").flatMap(_.asString).contains("boot@example.com") =>
            ref
        }
    yield seeded match
      case None => fail(s"seeded user not found in: ${state.get(EntityName("user"))}")
      case Some(ref) =>
        assertEquals(
          scopesOf(state, RefTo[User](ref.value)),
          Set(AppScope.ManageMembers.permission),
          "the grant must follow the minted ref, not the preview tempid"
        )

  test("boot fails when a granting handler declares an empty budget"):
    val useless = grantingHandler(
      "grant_nothing",
      budget = Set.empty,
      attempted = AppScope.Accountant
    )
    for
      opts <- freshOpts(List(useless))
      attempt <- Runtime.create(opts).use(_ => IO.unit).attempt
    yield attempt match
      case Left(err: IllegalStateException) =>
        assert(err.getMessage.contains("empty grantable budget"))
      case other => fail(s"expected boot failure, got: $other")

  test("writer floor: an empty scope set is rejected (EMPTY_SCOPE_MUTATION)"):
    val userDef = Runtime.systemEntities.find(_.name == EntityName("user")).get
    val state: RawDb =
      Map(EntityName("user") -> Map(alice.toRef -> Map.empty[String, io.circe.Json]))
    val event: Event = Event.UserScopesGranted(
      EventEnvelope(EventId("g-empty"), Instant.EPOCH, TxnId("t")),
      alice,
      Set.empty
    )
    Writer.validateBatch(
      Map(userDef.name -> userDef),
      TypedDb.detached(state),
      List(event),
      registry = summon[ScopeRegistry[AppScope]].erased
    ) match
      case Left(_: WriterError.EmptyScopeMutation) => ()
      case other => fail(s"expected EmptyScopeMutation, got $other")

  test("scope-grant drafts cannot be deserialized (no proof re-minting via the codec)"):
    import io.circe.syntax.*
    import marcel.codec.Codecs.given
    val json = io.circe.Json.obj(
      "kind" -> "scopes.granted".asJson,
      "user" -> alice.asJson,
      "scopes" -> Set(AppScope.Accountant.permission).asJson
    )
    summon[io.circe.Decoder[EventDraft]].decodeJson(json) match
      case Left(err) =>
        assert(
          err.getMessage.contains("ScopeGrant capability"),
          s"rejection should explain the seal, got: ${err.getMessage}"
        )
      case Right(d) => fail(s"scope draft must not deserialize, got: $d")

  test("writer floor: granting to a missing user is rejected (MISSING_REF backstop)"):
    val userDef = Runtime.systemEntities.find(_.name == EntityName("user")).get
    val event: Event = Event.UserScopesGranted(
      EventEnvelope(EventId("g-missing"), Instant.EPOCH, TxnId("t")),
      RefTo[User]("no-such-user"),
      Set(AppScope.Accountant.permission)
    )
    Writer.validateBatch(
      Map(userDef.name -> userDef),
      TypedDb.detached(Map.empty),
      List(event),
      registry = summon[ScopeRegistry[AppScope]].erased
    ) match
      case Left(WriterError.MissingRef(entity, ref)) =>
        assertEquals(entity, EntityName("user"))
        assertEquals(ref.value, "no-such-user")
      case other => fail(s"expected MissingRef, got $other")

  test("migration granting to a missing user fails boot instead of silently no-op'ing"):
    val grantToGhost = new Migration[Any]:
      def date = java.time.LocalDate.of(2026, 6, 12)
      def slug = "grant-to-ghost"
      override def run(using
          db: TypedDb[Any],
          clock: marcel.effects.Clock,
          random: marcel.effects.Random,
          cap: marcel.effects.ReadEffect
      ): List[EventDraft] =
        scopeGrant
          .grantScopes(user(RefTo[User]("ghost-user")), Set(PermissionScope.MarcelAdmin))
          .fold(err => throw new RuntimeException(s"seed grant failed: $err"), List(_))
    for
      opts <- freshOpts(Nil, migrations = List(grantToGhost))
      attempt <- Runtime.create(opts).use(_ => IO.unit).attempt
    yield attempt match
      case Left(err) =>
        assert(
          err.getMessage.contains("MISSING_REF") || err.getMessage.contains("does not exist"),
          s"boot failure should name the missing target, got: ${err.getMessage}"
        )
      case Right(_) => fail("expected boot failure for a grant to a missing user")

  test("migration nesting a grant inside a DelayedEmission fails boot (never schedulable)"):
    // Authority changes are intentionally foreground-only. The migration enqueue path must reject
    // a scheduled grant like every other origin.
    val scheduleGrant = new Migration[Any]:
      def date = java.time.LocalDate.of(2026, 6, 12)
      def slug = "schedule-a-grant"
      override def run(using
          db: TypedDb[Any],
          clock: marcel.effects.Clock,
          random: marcel.effects.Random,
          cap: marcel.effects.ReadEffect
      ): List[EventDraft] =
        val grant = scopeGrant
          .grantScopes(user(alice), Set(PermissionScope.MarcelAdmin))
          .fold(err => throw new RuntimeException(s"seed grant failed: $err"), identity)
        List(EventDraft.DelayedEmission(List(grant), runAt = Instant.ofEpochMilli(Long.MaxValue)))
    for
      opts <- freshOpts(Nil, migrations = List(scheduleGrant))
      attempt <- Runtime.create(opts).use(_ => IO.unit).attempt
    yield attempt match
      case Left(err) =>
        assert(
          err.getMessage.contains("cannot be scheduled"),
          s"boot failure should explain grants are unschedulable, got: ${err.getMessage}"
        )
      case Right(_) => fail("expected boot failure for a scheduled scope grant")

  test("revoke of a non-held scope is a silent no-op: event persists, scopes unchanged"):
    // Delta semantics, documented on ScopeGrant.revoke: the projection diffs the set, so a
    // revoke of something the user never held succeeds, persists, and replays to no change.
    // Deliberate — NOT a bug to "fix" with a held-check, which would break idempotent retries.
    val demote = grantingHandler(
      "demote_unheld",
      budget = Set(AppScope.Accountant.permission),
      attempted = AppScope.Accountant,
      revokeInstead = true
    )
    for
      opts <- freshOpts(List(demote))
      _ <- seedMember(opts.dbPath, user(alice, AppScope.ManageMembers.permission))
      _ <- seedMember(
        opts.dbPath,
        user(bob, AppScope.Auditor.permission)
      )
      result <- Runtime.create(opts).use { rt =>
        rt.invoke(
          demote,
          GrantArgs(bob),
          actor = Some(alice),
          clientReqId = ClientReqId("rid-unheld")
        ).product(rt.state.map(rowsInMemory))
      }
      (events, state) = result
    yield
      assert(
        events.exists {
          case ev: Event.UserScopesRevoked => ev.userId == bob
          case _ => false
        },
        s"the revoke event must persist even when nothing changes: $events"
      )
      assertEquals(scopesOf(state, bob), Set(AppScope.Auditor.permission))

  test("replaying a delta onto a corrupt scopes field skips the update, never wipes"):
    // With delta semantics, falling back to empty on a decode failure would write back ONLY
    // the new delta — silently discarding whatever the corrupt field held. Projection must
    // leave the row untouched instead (the corruption itself fails boot via StateDecoding;
    // this guards pure replay paths).
    val userDef = Runtime.systemEntities.find(_.name == EntityName("user")).get
    val corrupt = io.circe.Json.fromString("not-a-scopes-object")
    val state: RawDb = Map(
      EntityName("user") -> Map(
        alice.toRef -> Map[String, io.circe.Json]("scopes" -> corrupt)
      )
    )
    val grant: Event = Event.UserScopesGranted(
      EventEnvelope(EventId("g-corrupt"), Instant.ofEpochMilli(5L), TxnId("t")),
      alice,
      Set(AppScope.Accountant.permission)
    )
    val after = Projection.applyEvent(state, grant, Map(userDef.name -> userDef))
    assertEquals(
      after(EntityName("user"))(alice.toRef).get("scopes"),
      Some(corrupt),
      "the corrupt field must remain untouched — no delta fabricated from empty"
    )

  // The flows above prove the writer floor; these pin the mint-time budget check itself, which is
  // the layer that stops a revoke-only command from quietly handing out a privilege.

  private val budgetedGrant: ScopeGrant =
    ScopeGrant.withBudget(Set(AppScope.Accountant.permission, AppScope.Auditor.permission))

  private def revokedDraft(draft: EventDraft): (RefTo[User], Set[PermissionScope]) =
    draft match
      case EventDraft.ScopesRevoked(userId, scopes, _) => (userId, scopes)
      case other => fail(s"expected a ScopesRevoked draft, got: $other")

  test("revokeScopes mints a ScopesRevoked draft for the target user and the given scopes"):
    budgetedGrant.revokeScopes(user(bob), Set(AppScope.Accountant.permission)) match
      case Right(draft) =>
        assertEquals(revokedDraft(draft), (bob, Set(AppScope.Accountant.permission)))
      case Left(err) => fail(s"expected a minted revoke, got: $err")

  test("revokeScopes rejects a scope outside the declared budget"):
    budgetedGrant.revokeScopes(user(bob), Set(AppScope.ManageMembers.permission)) match
      case Left(err) =>
        assertEquals(OperationError.code(err), "SCOPE_BUDGET_EXCEEDED")
        assert(
          OperationError.sourceText(err).contains("ManageMembers"),
          s"the message must name the offending scope, got: ${OperationError.sourceText(err)}"
        )
        FrameworkCatalog.assertRenders(
          OperationError.message(err),
          "This command may not change these scopes: ManageMembers",
          "Este comando não pode alterar estes escopos: ManageMembers"
        )
        // The "declare it in `grantable`" hint is for the developer, so it lives in `detail`.
        assert(
          OperationError.detail(err).exists(_.contains("grantable")),
          s"the fix belongs in detail, got: ${OperationError.detail(err)}"
        )
      case Right(draft) => fail(s"a revoke outside the budget must not mint: $draft")

  test("revokeScopes rejects the whole set when only one scope is outside the budget"):
    budgetedGrant.revokeScopes(
      user(bob),
      Set(AppScope.Accountant.permission, AppScope.ManageMembers.permission)
    ) match
      case Left(err) => assertEquals(OperationError.code(err), "SCOPE_BUDGET_EXCEEDED")
      case Right(draft) => fail(s"a partially out-of-budget revoke must not mint: $draft")

  test("revokeScopes rejects an empty scope set with SCOPE_GRANT_EMPTY"):
    budgetedGrant.revokeScopes(user(bob), Set.empty) match
      case Left(err) =>
        assertEquals(OperationError.code(err), "SCOPE_GRANT_EMPTY")
        FrameworkCatalog.assertRenders(
          OperationError.message(err),
          "No scopes were given to grant or revoke.",
          "Nenhum escopo foi informado para conceder ou revogar."
        )
      case Right(draft) => fail(s"an empty revoke must not mint: $draft")

  test("an unrestricted capability still rejects an empty revoke"):
    ScopeGrant.unrestricted.revokeScopes(user(bob), Set.empty) match
      case Left(err) => assertEquals(OperationError.code(err), "SCOPE_GRANT_EMPTY")
      case Right(draft) => fail(s"an empty revoke must not mint: $draft")

  test("an unrestricted capability may revoke a framework-reserved scope"):
    ScopeGrant.unrestricted.revokeScopes(user(bob), Set(PermissionScope.MarcelAdmin)) match
      case Right(draft) =>
        assertEquals(revokedDraft(draft), (bob, Set(PermissionScope.MarcelAdmin)))
      case Left(err) => fail(s"the migration path has no budget, got: $err")

  test("revokeScopes mints a revoke, never a grant, from the same budget"):
    val revoke = budgetedGrant.revokeScopes(user(bob), Set(AppScope.Auditor.permission))
    val grant = budgetedGrant.grantScopes(user(bob), Set(AppScope.Auditor.permission))
    assert(revoke.exists(_.isInstanceOf[EventDraft.ScopesRevoked]), s"got: $revoke")
    assert(grant.exists(_.isInstanceOf[EventDraft.ScopesGranted]), s"got: $grant")

  test("revoke varargs delegates to revokeScopes with the enum cases' permissions"):
    budgetedGrant.revoke(user(bob), AppScope.Accountant, AppScope.Auditor) match
      case Right(draft) =>
        assertEquals(
          revokedDraft(draft),
          (bob, Set(AppScope.Accountant.permission, AppScope.Auditor.permission))
        )
      case Left(err) => fail(s"expected a minted revoke, got: $err")

  test("revoke with a scope set delegates to revokeScopes"):
    budgetedGrant.revoke(user(bob), Set[MarcelScope](AppScope.Auditor)) match
      case Right(draft) =>
        assertEquals(revokedDraft(draft), (bob, Set(AppScope.Auditor.permission)))
      case Left(err) => fail(s"expected a minted revoke, got: $err")

  test("revoke varargs with no scopes is rejected rather than silently minting nothing"):
    budgetedGrant.revoke(user(bob)) match
      case Left(err) => assertEquals(OperationError.code(err), "SCOPE_GRANT_EMPTY")
      case Right(draft) => fail(s"a zero-scope revoke must not mint: $draft")

  test("boot fails when a granting handler is registered without a userScopesGrantedBy rule"):
    val promote = grantingHandler(
      "promote_no_rule",
      budget = Set(AppScope.Accountant.permission),
      attempted = AppScope.Accountant
    )
    for
      opts <- freshOpts(List(promote), grantedBy = None) // policy declares no grant rule
      attempt <- Runtime.create(opts).use(_ => IO.unit).attempt
    yield attempt match
      case Left(err: IllegalStateException) =>
        assert(err.getMessage.contains("declares no userScopesGrantedBy rule"))
      case other => fail(s"expected boot failure, got: $other")
