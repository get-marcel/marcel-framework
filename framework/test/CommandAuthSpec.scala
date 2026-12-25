package marcel.test

import java.time.Instant

import cats.effect.IO
import io.circe.{Codec, Encoder, Json}
import io.circe.syntax.*
import marcel.boot.*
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
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.*
import marcel.i18n.TestMessages

class CommandAuthSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 10.seconds

  final case class ProtectedArgs(ownerId: RefTo[User], name: String) derives Codec.AsObject
  final case class ScopedArgs(orgKey: String, name: String) derives Codec.AsObject
  final case class Profile(userId: RefTo[User], name: String)
  final case class RenameProfileArgs(userId: RefTo[User], name: String)

  private def sameActor[T](userOf: T => RefTo[User]): AccessRule[Any, Any, T, User] =
    AccessRule.sameUser[Any, T](userOf)

  // Auth facts for the scoped app: the set of org keys the actor may touch. The runtime builds this
  // once from the read policy and hands it to command authorization, so reads and commands share it.
  type OrgScope = Set[String]

  // A single domain rule, scope-typed, reused by BOTH the read policy and the command rule. This is
  // the symmetry the typed AuthContext buys: "can touch this org" is one `AccessRule`, not two.
  private val canUseOrg: AccessRule[Any, OrgScope, ScopedArgs, Unit] =
    AccessRule.when(
      (args, ctx) => ctx.authContext.contains(args.orgKey),
      OperationError.Permission(
        "OUTSIDE_SCOPE",
        TestMessages.text("actor cannot access this org")
      )
    )

  private object ProtectedSpec extends CommandSpec[Any, Unit, ProtectedArgs, User]:
    override val name: CommandName = CommandName("protected")
    private val rule: AccessRule[Any, Unit, ProtectedArgs, User] =
      AccessRule
        .authenticated[Any, ProtectedArgs]
        .and(
          AccessRule.when(
            (args, ctx) => ctx.actor.exists(_.id == args.ownerId),
            OperationError.Permission(
              "FORBIDDEN",
              TestMessages.text("only the owner can run this command")
            )
          )
        )
    def access: AccessRule[Any, Unit, ProtectedArgs, User] = rule
    def validate(args: ProtectedArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: ProtectedArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  private object ScopedSpec extends CommandSpec[Any, OrgScope, ScopedArgs, Unit]:
    override val name: CommandName = CommandName("scoped")
    def access: AccessRule[Any, OrgScope, ScopedArgs, Unit] = canUseOrg
    def validate(args: ScopedArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: ScopedArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  test("one AccessRule serves both read visibility and command authorization"):
    val owner = RefTo[User]("019e2188-aaaa-7000-8000-owner000001")
    val other = RefTo[User]("019e2188-aaaa-7000-8000-other000001")
    val ownerUser = testUser(owner)
    val otherUser = testUser(other)
    val profileRead: ReadRule[Any, Unit, Profile] =
      ReadRule.fromAccess(sameActor[Profile](_.userId), dependsOnAuthContext = false)
    val renameCommand: AccessRule[Any, Unit, RenameProfileArgs, User] =
      sameActor[RenameProfileArgs](_.userId)
    val db = TypedDb.detached[Any](Map.empty)
    val ownerCtx = AccessCtx[Any, Unit](Some(ownerUser), db, ())
    val otherCtx = AccessCtx[Any, Unit](Some(otherUser), db, ())

    assert(profileRead.allows(Profile(owner, "Alice"), ownerCtx))
    assert(!profileRead.allows(Profile(owner, "Alice"), otherCtx))
    assertEquals(renameCommand.authorize(RenameProfileArgs(owner, "A"), ownerCtx), Nil)
    assertEquals(
      renameCommand
        .authorize(RenameProfileArgs(owner, "A"), otherCtx)
        .map(OperationError.code),
      List("NOT_OWNER")
    )

  test("sameUser: unauthenticated caller gets REQUIRES_LOGIN, not FORBIDDEN"):
    val owner = RefTo[User]("019e2188-aaaa-7000-8000-owner000001")
    val rule: AccessRule[Any, Unit, RenameProfileArgs, User] =
      sameActor[RenameProfileArgs](_.userId)
    val anonCtx = AccessCtx[Any, Unit](None, TypedDb.detached[Any](Map.empty), ())
    assertEquals(
      rule.authorize(RenameProfileArgs(owner, "A"), anonCtx).map(OperationError.code),
      List("REQUIRES_LOGIN")
    )

  test("the same scoped AccessRule authorizes over the AuthContext value"):
    val owner = RefTo[User]("019e2188-aaaa-7000-8000-owner000001")
    val commandRule: AccessRule[Any, OrgScope, ScopedArgs, Unit] = canUseOrg
    val db = TypedDb.detached[Any](Map.empty)
    val ownerUser = testUser(owner)
    val inScope = AccessCtx[Any, OrgScope](Some(ownerUser), db, Set("org-a"))
    val outOfScope = AccessCtx[Any, OrgScope](Some(ownerUser), db, Set("org-b"))

    assertEquals(commandRule.authorize(ScopedArgs("org-a", "ok"), inScope), Nil)
    assertEquals(
      commandRule.authorize(ScopedArgs("org-a", "no"), outOfScope).map(OperationError.code),
      List("OUTSIDE_SCOPE")
    )

  private def protectedHandler(
      calls: AtomicInteger
  ): CommandHandler[Any, Unit, Unit, ProtectedArgs, User] =
    new CommandHandler[Any, Unit, Unit, ProtectedArgs, User](ProtectedSpec):
      def handle(args: ProtectedArgs, actor: User, ports: Unit)(using
          db: TypedDb[Any]
      ): Either[OperationError, List[EventDraft]] =
        calls.incrementAndGet()
        Right(
          List(
            EventDraft.EntityCreated(
              EntityName("thing"),
              Map("name" -> Json.fromString(args.name))
            )
          )
        )

  private def scopedHandler(
      calls: AtomicInteger
  ): CommandHandler[Any, OrgScope, Unit, ScopedArgs, Unit] =
    new CommandHandler[Any, OrgScope, Unit, ScopedArgs, Unit](ScopedSpec):
      def handle(args: ScopedArgs, proof: Unit, ports: Unit)(using
          db: TypedDb[Any]
      ): Either[OperationError, List[EventDraft]] =
        calls.incrementAndGet()
        Right(
          List(
            EventDraft.EntityCreated(
              EntityName("thing"),
              Map("name" -> Json.fromString(args.name))
            )
          )
        )

  private val thingDef = EntityDef[Json](
    name = EntityName("thing"),
    fields = Map("name" -> FieldDef.Str(required = true))
  )

  // A read policy whose AuthContext is the actor's org keys. The runtime builds it once and feeds
  // the SAME value into command authorization, so `ScopedSpec` and read visibility never drift.
  private val scopedReadPolicy: ReadPolicy.Aux[Any, OrgScope] =
    new ReadPolicy[Any]:
      type AuthContext = OrgScope
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): AuthContext =
        actor match
          case Some(user) if user.id.value == "019e2188-aaaa-7000-8000-owner000001" =>
            Set("org-a")
          case _ => Set.empty
      def rules: ReadRules[Any, AuthContext] = ReadRules.unsafeAllowAll[Any, AuthContext]

  private def testUser(id: RefTo[User]): User =
    userWithScopes(id)

  private def userWithScopes(id: RefTo[User], scopes: PermissionScope*): User =
    User(
      id = id,
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      email = Email.unsafe(s"${id.value.take(8)}@example.com"),
      isActive = true,
      scopes = PermissionScopes(scopes.toSet)
    )

  private def freshOpts[AC](
      handler: CommandHandler[?, AC, Unit, ?, ?],
      readPolicy: ReadPolicy.Aux[?, AC]
  )(using authContextEncoder: io.circe.Encoder[AC]): IO[RuntimeOptions[AC, Unit, Unit]] =
    IO(JFiles.createTempFile("command-auth-spec-", ".db")).map { p =>
      RuntimeOptions[AC, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        dbPath = p,
        entities = List(thingDef),
        ports = (),
        handlers = List(handler),
        readPolicy = readPolicy,
        authContextEncoder = authContextEncoder
      )
    }

  test("runtime rejects unauthenticated commands before the handler runs"):
    val owner = RefTo[User]("019e2188-aaaa-7000-8000-owner000001")
    for
      calls <- IO.delay(AtomicInteger(0))
      handler = protectedHandler(calls)
      opts <- freshOpts(handler, ReadPolicy.denyAll)
      attempt <- Runtime.create(opts).use { rt =>
        rt.invoke(
          handler,
          ProtectedArgs(owner, "secret"),
          actor = None,
          clientReqId = ClientReqId("rid-login")
        ).attempt
      }
      callCount <- IO.delay(calls.get())
      events <- EventStore.readAll(opts.dbPath)
    yield
      attempt match
        case Left(err: CommandRejectedError) =>
          assertEquals(err.errors.map(OperationError.code), List("REQUIRES_LOGIN"))
        case other => fail(s"expected CommandRejectedError, got: $other")
      assertEquals(callCount, 0)
      assertEquals(events.size, 1)
      events.head match
        case rejected: Event.CommandRejected =>
          assertEquals(rejected.errors.map(OperationError.code), List("REQUIRES_LOGIN"))
        case other => fail(s"expected CommandRejected, got: $other")

  test("runtime allows matching actor and then runs the handler"):
    val owner = RefTo[User]("019e2188-aaaa-7000-8000-owner000001")
    for
      calls <- IO.delay(AtomicInteger(0))
      handler = protectedHandler(calls)
      opts <- freshOpts(handler, ReadPolicy.denyAll)
      _ <- seedMember(opts.dbPath, testUser(owner))
      events <- Runtime.create(opts).use { rt =>
        rt.invoke(
          handler,
          ProtectedArgs(owner, "secret"),
          actor = Some(owner),
          clientReqId = ClientReqId("rid-ok")
        )
      }
      callCount <- IO.delay(calls.get())
    yield
      assertEquals(callCount, 1)
      assert(events.exists(_.isInstanceOf[Event.CommandInvoked]), s"expected invocation: $events")
      assert(
        events.exists {
          case ev: Event.EntityCreated => ev.entity == EntityName("thing")
          case _ => false
        },
        s"expected created thing: $events"
      )

  test("runtime builds the read-policy AuthContext and feeds it to command authorization"):
    val owner = RefTo[User]("019e2188-aaaa-7000-8000-owner000001")
    for
      calls <- IO.delay(AtomicInteger(0))
      handler = scopedHandler(calls)
      deniedOpts <- freshOpts(handler, scopedReadPolicy)
      allowedOpts <- freshOpts(handler, scopedReadPolicy)
      _ <- seedMember(deniedOpts.dbPath, testUser(owner))
      _ <- seedMember(allowedOpts.dbPath, testUser(owner))
      denied <- Runtime.create(deniedOpts).use { rt =>
        rt.invoke(
          handler,
          ScopedArgs("org-b", "blocked"),
          actor = Some(owner),
          clientReqId = ClientReqId("rid-scope-deny")
        ).attempt
      }
      deniedCalls <- IO.delay(calls.get())
      allowed <- Runtime.create(allowedOpts).use { rt =>
        rt.invoke(
          handler,
          ScopedArgs("org-a", "allowed"),
          actor = Some(owner),
          clientReqId = ClientReqId("rid-scope-allow")
        )
      }
      allowedCalls <- IO.delay(calls.get())
    yield
      denied match
        case Left(err: CommandRejectedError) =>
          assertEquals(err.errors.map(OperationError.code), List("OUTSIDE_SCOPE"))
        case other => fail(s"expected CommandRejectedError, got: $other")
      assertEquals(deniedCalls, 0)
      assertEquals(allowedCalls, 1)
      assert(allowed.exists(_.isInstanceOf[Event.CommandInvoked]), s"expected invocation: $allowed")

  // Permission scopes — AccessRule.require*Scope (the convenience layer over scopes)

  private val viewScope = PermissionScope("things:view")
  private val manageScope = PermissionScope("things:manage")

  private object ScopeGatedSpec extends CommandSpec[Any, Unit, ProtectedArgs, User]:
    override val name: CommandName = CommandName("scope_gated")
    def access: AccessRule[Any, Unit, ProtectedArgs, User] =
      AccessRule.requireScope[Any, ProtectedArgs](manageScope)
    def validate(args: ProtectedArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: ProtectedArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  private def scopeGatedHandler(
      calls: AtomicInteger
  ): CommandHandler[Any, Unit, Unit, ProtectedArgs, User] =
    new CommandHandler[Any, Unit, Unit, ProtectedArgs, User](ScopeGatedSpec):
      def handle(args: ProtectedArgs, actor: User, ports: Unit)(using
          db: TypedDb[Any]
      ): Either[OperationError, List[EventDraft]] =
        calls.incrementAndGet()
        Right(
          List(
            EventDraft.EntityCreated(EntityName("thing"), Map("name" -> args.name.asJson))
          )
        )

  test(
    "requireScope: anonymous → REQUIRES_LOGIN, logged-in-without-scope → FORBIDDEN, holder → allowed"
  ):
    val rule = AccessRule.requireScope[Any, ProtectedArgs](manageScope)
    val db = TypedDb.detached[Any](Map.empty)
    val id = RefTo[User]("019e2188-aaaa-7000-8000-holder00001")
    val args = ProtectedArgs(id, "x")
    val anon = AccessCtx[Any, Unit](None, db, ())
    val noScope = AccessCtx[Any, Unit](Some(userWithScopes(id)), db, ())
    val holder = AccessCtx[Any, Unit](Some(userWithScopes(id, manageScope)), db, ())
    assertEquals(rule.authorize(args, anon).map(OperationError.code), List("REQUIRES_LOGIN"))
    assertEquals(rule.authorize(args, noScope).map(OperationError.code), List("FORBIDDEN"))
    assertEquals(rule.authorize(args, holder), Nil)

  test("requireAnyScope / requireAllScopes over the actor's held scopes"):
    val db = TypedDb.detached[Any](Map.empty)
    val id = RefTo[User]("019e2188-aaaa-7000-8000-holder00002")
    val args = ProtectedArgs(id, "x")
    def ctx(held: PermissionScope*) = AccessCtx[Any, Unit](Some(userWithScopes(id, held*)), db, ())
    val any = AccessRule.requireAnyScope[Any, ProtectedArgs](viewScope, manageScope)
    val all = AccessRule.requireAllScopes[Any, ProtectedArgs](viewScope, manageScope)
    assertEquals(any.authorize(args, ctx(viewScope)), Nil)
    assertEquals(any.authorize(args, ctx()).map(OperationError.code), List("FORBIDDEN"))
    assertEquals(all.authorize(args, ctx(viewScope)).map(OperationError.code), List("FORBIDDEN"))
    assertEquals(all.authorize(args, ctx(viewScope, manageScope)), Nil)

  test("runtime: a scope-gated command rejects a user lacking the scope before the handler runs"):
    val id = RefTo[User]("019e2188-aaaa-7000-8000-noscope00001")
    for
      calls <- IO.delay(AtomicInteger(0))
      handler = scopeGatedHandler(calls)
      opts <- freshOpts(handler, ReadPolicy.denyAll)
      _ <- seedMember(
        opts.dbPath,
        userWithScopes(id)
      )
      attempt <- Runtime.create(opts).use { rt =>
        rt.invoke(
          handler,
          ProtectedArgs(id, "x"),
          actor = Some(id),
          clientReqId = ClientReqId("rid-noscope")
        ).attempt
      }
      callCount <- IO.delay(calls.get())
      events <- EventStore.readAll(opts.dbPath)
    yield
      attempt match
        case Left(err: CommandRejectedError) =>
          assertEquals(err.errors.map(OperationError.code), List("FORBIDDEN"))
        case other => fail(s"expected CommandRejectedError, got: $other")
      assertEquals(callCount, 0)
      assert(
        events.exists {
          case ev: Event.CommandRejected => ev.errors.map(OperationError.code) == List("FORBIDDEN")
          case _ => false
        },
        s"expected a persisted CommandRejected(FORBIDDEN): $events"
      )

  // AccessRule.requiresAuth provenance — drives the first-admin bootstrap gate

  test("requiresAuth provenance: builtin builders carry the right flag"):
    assert(!AccessRule.public[Any, ProtectedArgs].requiresAuth)
    assert(!AccessRule.publicWithOptionalActor[Any, ProtectedArgs].requiresAuth)
    assert(AccessRule.authenticated[Any, ProtectedArgs].requiresAuth)
    assert(AccessRule.requireScope[Any, ProtectedArgs](manageScope).requiresAuth)
    assert(AccessRule.requireAnyScope[Any, ProtectedArgs](viewScope, manageScope).requiresAuth)
    assert(AccessRule.requireAllScopes[Any, ProtectedArgs](viewScope, manageScope).requiresAuth)
    assert(sameActor[RenameProfileArgs](_.userId).requiresAuth) // authenticated.and(...)
    assert(!AccessRule.deny[Any, ProtectedArgs]().requiresAuth)

  test("requiresAuth provenance: reachability propagates through `and` / `or`"):
    val auth = AccessRule.authenticated[Any, ProtectedArgs]
    val pub = AccessRule.public[Any, ProtectedArgs]
    val deny = AccessRule.deny[Any, ProtectedArgs]()
    // `and` passes only if both pass → requires auth if EITHER side closes the anon path.
    assert(auth.and(pub).requiresAuth)
    assert(!pub.and(pub).requiresAuth)
    // `or` passes if either passes → an anon caller gets in only if SOME branch is anon-reachable.
    assert(!auth.or(pub).requiresAuth)
    assert(auth.or(auth).requiresAuth)
    // deny opens no anonymous path, so `authenticated.or(deny)` is still auth-only — the case a
    // single &&-combined `requiresAuth` flag got wrong.
    assert(auth.or(deny).requiresAuth)
    // deny alone: nobody can run it → no login need (authReachable is false).
    assert(!deny.requiresAuth)

  // What the built-in rules SAY — the half a person reads. Every one of them is a
  // framework string, so the sentence exists in both languages the framework ships.

  private val protectedArgs: ProtectedArgs =
    ProtectedArgs(RefTo[User]("019e2188-aaaa-7000-8000-owner000001"), "Anything")

  private val anonCtx: AccessCtx[Any, Unit] =
    AccessCtx[Any, Unit](None, TypedDb.detached[Any](Map.empty), ())

  private def loggedInCtx: AccessCtx[Any, Unit] =
    AccessCtx[Any, Unit](
      Some(testUser(RefTo[User]("019e2188-aaaa-7000-8000-actor000001"))),
      TypedDb.detached[Any](Map.empty),
      ()
    )

  test("deny's default rejection is the generic permission sentence"):
    val denied = AccessRule.deny[Any, ProtectedArgs]().authorize(protectedArgs, loggedInCtx)
    assertEquals(denied.map(OperationError.code), List("FORBIDDEN"))
    FrameworkCatalog.assertRenders(
      OperationError.message(denied.head),
      "You do not have permission to do this.",
      "Você não tem permissão para fazer isso."
    )

  test("deny carries the app's own wording untouched"):
    val denied = AccessRule
      .deny[Any, ProtectedArgs](
        "SEASON_CLOSED",
        app.Copy.seasonClosed
      )
      .authorize(protectedArgs, loggedInCtx)
    assertEquals(denied.map(OperationError.code), List("SEASON_CLOSED"))
    assertEquals(
      OperationError.message(denied.head),
      TestMessages.text("Bookings are closed for the season.")
    )

  test("when's default rejection is the same generic permission sentence"):
    val denied = AccessRule
      .when[Any, Unit, ProtectedArgs]((_, _) => false)
      .authorize(protectedArgs, loggedInCtx)
    assertEquals(denied.map(OperationError.code), List("FORBIDDEN"))
    FrameworkCatalog.assertRenders(
      OperationError.message(denied.head),
      "You do not have permission to do this.",
      "Você não tem permissão para fazer isso."
    )

  test("sameUser tells the wrong actor the resource is not theirs"):
    val denied = sameActor[RenameProfileArgs](_.userId)
      .authorize(
        RenameProfileArgs(RefTo[User]("019e2188-aaaa-7000-8000-owner000001"), "A"),
        loggedInCtx
      )
    assertEquals(denied.map(OperationError.code), List("NOT_OWNER"))
    FrameworkCatalog.assertRenders(
      OperationError.message(denied.head),
      "You do not own this resource.",
      "Este recurso não é seu."
    )

  test("an anonymous caller is asked to sign in, in words"):
    val denied = AccessRule.authenticated[Any, ProtectedArgs].authorize(protectedArgs, anonCtx)
    assertEquals(denied.map(OperationError.code), List("REQUIRES_LOGIN"))
    FrameworkCatalog.assertRenders(
      OperationError.message(denied.head),
      "You need to sign in to do this.",
      "Você precisa entrar na sua conta para fazer isso."
    )

  test("a logged-in caller lacking the scope gets the generic permission sentence"):
    val denied =
      AccessRule.requireScope[Any, ProtectedArgs](manageScope).authorize(protectedArgs, loggedInCtx)
    assertEquals(denied.map(OperationError.code), List("FORBIDDEN"))
    FrameworkCatalog.assertRenders(
      OperationError.message(denied.head),
      "You do not have permission to do this.",
      "Você não tem permissão para fazer isso."
    )

  test("CommandSpec.requiresAuth reads through to the access rule"):
    assert(ProtectedSpec.requiresAuth) // authenticated.and(owner-guard)
    assert(ScopeGatedSpec.requiresAuth) // requireScope
    assert(!ScopedSpec.requiresAuth) // custom `when` guard, no actor requirement

  test("runtime: a scope-gated command runs for a user holding the required scope"):
    val id = RefTo[User]("019e2188-aaaa-7000-8000-holder00003")
    for
      calls <- IO.delay(AtomicInteger(0))
      handler = scopeGatedHandler(calls)
      opts <- freshOpts(handler, ReadPolicy.denyAll)
      _ <- seedMember(opts.dbPath, userWithScopes(id, manageScope))
      events <- Runtime.create(opts).use { rt =>
        rt.invoke(
          handler,
          ProtectedArgs(id, "ok"),
          actor = Some(id),
          clientReqId = ClientReqId("rid-hasscope")
        )
      }
      callCount <- IO.delay(calls.get())
    yield
      assertEquals(callCount, 1)
      assert(events.exists(_.isInstanceOf[Event.CommandInvoked]), s"expected invocation: $events")
      assert(
        events.exists {
          case ev: Event.EntityCreated => ev.entity == EntityName("thing")
          case _ => false
        },
        s"expected created thing: $events"
      )
