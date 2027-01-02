package marcel.test

import java.time.Instant

import cats.data.NonEmptySet
import cats.effect.{IO, Resource}
import cats.effect.std.{Dispatcher, Queue}
import cats.syntax.all.*
import com.comcast.ip4s.*
import io.circe.{Codec, Json}
import io.circe.parser.parse
import io.circe.syntax.*
import marcel.auth.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.server.*
import marcel.values.*
import marcel.appaccess.*
import marcel.auth.{AuthMiddleware, ChangePasswordCommand, JwtCodec, ResettableAccounts}
import marcel.effects.{Clock, MovableClock}
import marcel.transport.{CommandRequest, DbSyncResponse}
import munit.CatsEffectSuite
import org.http4s.{Header, HttpApp, Method, Request, Response, Status, Uri}
import org.http4s.circe.CirceEntityCodec.{circeEntityDecoder, circeEntityEncoder}
import org.http4s.implicits.*
import org.http4s.server.websocket.WebSocketBuilder2

import java.net.http.{HttpClient, WebSocket}
import java.nio.file.Files
import java.util.concurrent.{CompletableFuture, CompletionStage}
import scala.concurrent.duration.*

import AppAccessFixtures.*

case class Note(
    id: RefTo[Note],
    createdAt: Instant,
    updatedAt: Instant,
    text: String
) extends Entity[Note] derives MarcelCodec, MarcelEntity

object Note extends MarcelEntityCompanion[Note]

case class NewNote(text: String) derives MarcelCodec

case class WriteNote(text: String) derives MarcelCodec

object NoteAccess:
  type Schema = (notes: Note)

  object ReadPolicyForNotes extends ReadPolicy[Schema]:
    type AuthContext = Unit
    def buildAuthContext(actor: Option[User])(using db: TypedDb[Schema]): Unit = ()
    def rules: ReadRules[Schema, Unit] =
      ReadRules.exhaustive[Schema, Unit](
        ReadRuleEntry.of[Schema, Unit, Note](ReadRule.authenticated)
      )

  private def noteDraft(text: String): List[EventDraft] = List(Note.create(NewNote(text)).draft)

  object MemberNoteSpec extends CommandSpec[Any, Any, WriteNote, User]:
    override val name = CommandName("__test.MemberNote")
    def access: AccessRule[Any, Any, WriteNote, User] = AccessRule.authenticated[Any, WriteNote]
    def validate(args: WriteNote, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: WriteNote, db: TypedDb[Any]): List[EventDraft] = Nil

  object MemberNote extends CommandHandler[Any, Any, Any, WriteNote, User](MemberNoteSpec):
    def handle(args: WriteNote, actor: User, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] = Right(noteDraft(args.text))

  object OwnerNoteSpec extends CommandSpec[Any, Any, WriteNote, User]:
    override val name = CommandName("__test.OwnerNote")
    def access: AccessRule[Any, Any, WriteNote, User] =
      AccessRule.requireScope[Any, WriteNote](owner)
    def validate(args: WriteNote, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: WriteNote, db: TypedDb[Any]): List[EventDraft] = Nil

  object OwnerNote extends CommandHandler[Any, Any, Any, WriteNote, User](OwnerNoteSpec):
    def handle(args: WriteNote, actor: User, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] = Right(noteDraft(args.text))

  object PublicNoteSpec extends CommandSpec[Any, Any, WriteNote, Unit]:
    override val name = CommandName("__test.PublicNote")
    def access: AccessRule[Any, Any, WriteNote, Unit] = AccessRule.public[Any, WriteNote]
    def validate(args: WriteNote, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: WriteNote, db: TypedDb[Any]): List[EventDraft] = Nil

  object PublicNote extends CommandHandler[Any, Any, Any, WriteNote, Unit](PublicNoteSpec):
    def handle(args: WriteNote, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] = Right(noteDraft(args.text))

  case class SeedCredential(email: Email) derives MarcelCodec

  object SeedCredentialSpec extends CommandSpec[Any, Any, SeedCredential, Unit]:
    override val name = CommandName("__test.SeedCredential")
    def access: AccessRule[Any, Any, SeedCredential, Unit] =
      AccessRule.public[Any, SeedCredential]
    def validate(args: SeedCredential, db: TypedDb[Any], clock: Clock): List[OperationError] =
      Nil
    def optimisticHint(args: SeedCredential, db: TypedDb[Any]): List[EventDraft] = Nil

  object SeedCredentialHandler
      extends CommandHandler[Any, Any, Any, SeedCredential, Unit](SeedCredentialSpec),
        SystemHandlerMarker:
    def handle(args: SeedCredential, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      Right(
        Users
          .findByEmail(args.email)
          .toList
          .map(user =>
            UserCredentials.upsertDraft(user.id)(
              _.copy(hashedPassword = Some(SeededAccounts.passwordHash.value))
            )
          )
      )

  case class CountArgs() derives Codec.AsObject
  case class CountResult(count: Int) derives Codec.AsObject

  object MemberCountSpec extends QuerySpec[Any, Any, CountArgs, User, CountResult]:
    override val name: QueryName = QueryName("__test.MemberCount")
    def access: AccessRule[Any, Any, CountArgs, User] = AccessRule.authenticated[Any, CountArgs]

  object MemberCount
      extends ServerQueryHandler[Any, Any, Any, CountArgs, User, CountResult](MemberCountSpec):
    def run(args: CountArgs, proof: User, ports: Any)(using db: TypedDb[Any]) =
      Right(CountResult(db.view[Note].count))

/** Every membership state against public, authenticated, scoped and framework-admin requests. */
class AppAccessEnforcementSpec extends CatsEffectSuite:

  import NoteAccess.*

  override val munitIOTimeout: Duration = 60.seconds

  private val admin = PermissionScope.MarcelAdmin
  private val policy = AccessPolicy(
    EntryPolicy.ApprovalRequired(AdmissionRoles.none),
    ApprovalAuthority.DeclaredFor(NonEmptySet.one(owner)),
    List(
      PeopleAuthority(
        owner,
        PeopleGrants(
          canInvite = true,
          assignableRoles = admissionRoles(owner, member),
          management = ManagementReach.Everyone
        )
      )
    )
  )
  private val builder = stewardEmail
  private val activeMember = Email.unsafe("active@example.com")
  private val invited = Email.unsafe("invited@example.com")
  private val awaiting = Email.unsafe("awaiting@example.com")
  private val removed = Email.unsafe("removed@example.com")
  private val blocked = Email.unsafe("blocked@example.com")
  private val declined = Email.unsafe("declined@example.com")

  private final class World(
      val people: PeopleRuntime,
      val appFor: WebSocketBuilder2[IO] => HttpApp[IO],
      val app: HttpApp[IO]
  ):
    private val secret = people.options.authConfig.secret

    def request(
        method: Method,
        path: String,
        asPerson: Option[Email],
        body: Option[Json] = None
    ): IO[Response[IO]] =
      for
        token <- asPerson.traverse(tokenFor)
        response <- requestWithToken(method, path, token, body)
      yield response

    def requestWithToken(
        method: Method,
        path: String,
        token: Option[String],
        body: Option[Json] = None
    ): IO[Response[IO]] =
      val base = Request[IO](method, Uri.unsafeFromString(path))
      val withBody = body.fold(base)(base.withEntity(_))
      val authorized = token.fold(withBody)(jwt =>
        withBody.putHeaders(Header.Raw(org.typelevel.ci.CIString("Authorization"), s"Bearer $jwt"))
      )
      app.run(authorized)

    def command(name: CommandName, asPerson: Option[Email]): IO[Status] =
      val body = CommandRequest(
        args = WriteNote("hello").asJson,
        clientReqId = ClientReqId.fresh().value
      ).asJson
      request(Method.POST, s"/__marcel/commands/${name.value}", asPerson, Some(body)).map(_.status)

    def query(asPerson: Option[Email]): IO[Status] =
      val body = Json.obj("args" -> CountArgs().asJson)
      request(Method.POST, s"/__marcel/queries/${MemberCountSpec.name.value}", asPerson, Some(body))
        .map(_.status)

    def visibleNotes(asPerson: Option[Email]): IO[Int] =
      request(Method.GET, "/__marcel/db", asPerson).flatMap(_.as[Json]).map { json =>
        json.hcursor
          .downField("db")
          .downField("note")
          .as[Map[String, Json]]
          .fold(_ => 0, _.size)
      }

    def sync(asPerson: Email, since: Option[EventId] = None): IO[DbSyncResponse] =
      tokenFor(asPerson).flatMap(token => syncWithToken(Some(token), since))

    def syncWithToken(token: Option[String], since: Option[EventId]): IO[DbSyncResponse] =
      val query = since.fold("")(cursor => s"?since=${cursor.value}")
      requestWithToken(Method.GET, s"/__marcel/db$query", token).flatMap(_.as[Json]).flatMap {
        json =>
          IO.fromEither(json.as[DbSyncResponse])
      }

    def status(path: String, asPerson: Option[Email]): IO[Status] =
      request(Method.GET, path, asPerson).map(_.status)

    def tokenFor(email: Email): IO[String] = signedToken(email, System.currentTimeMillis())

    def expiredTokenFor(email: Email): IO[String] =
      signedToken(email, System.currentTimeMillis() - 2.hours.toMillis)

    private def signedToken(email: Email, issuedAtMillis: Long): IO[String] =
      people.runtime.state.map { state =>
        val user = Users.findByEmail(email)(using TypedDb.detached[Any](state))
        JwtCodec.sign(secret, user.get.id, Instant.ofEpochMilli(issuedAtMillis), 1.hour)
      }

  private def world: Resource[IO, World] =
    for
      path <- Resource.eval(IO(Files.createTempFile("enforcement-", ".db")))
      clock = MovableClock(appliedAt)
      options = PeopleRuntime
        .options(path, DeclaredAccess(policy, builderRoles = Set.empty), clock)
        .copy(
          entities = List(MarcelEntity.of[Note]),
          readPolicy = ReadPolicyForNotes,
          handlers = List(MemberNote, OwnerNote, PublicNote),
          queries = List(MemberCount)
        )
      people <- PeopleRuntime.started(options, clock)
      webDir <- Resource.eval(IO(Files.createTempDirectory("enforcement-web-")))
      ws <- Resource.eval(WebSocketBuilder2[IO])
      appFor = (sockets: WebSocketBuilder2[IO]) =>
        AuthMiddleware(options.authConfig, people.runtime.currentDb)(
          MarcelServer.routes(
            people.runtime,
            MarcelServer.schemaDoc(options),
            options.readPolicy,
            io.circe.Encoder.encodeUnit,
            Runtime.entityDefsByName(options.entities),
            access = options.access,
            scopeRegistry = options.scopeRegistry,
            adminJobsEnabled = false,
            webDir = fs2.io.file.Path.fromNioPath(webDir),
            ws = sockets,
            servedIndex = TestServedIndex.of(webDir)
          )
        ).orNotFound
    yield World(people, appFor, appFor(ws))

  private def inEveryState: Resource[IO, World] =
    world.evalTap { world =>
      val people = world.people
      def applied(email: Email, at: Int): IO[Unit] =
        people.seed(email, isMember = false) >>
          people.requestAccess(email, appliedAt.plusSeconds(at.toLong)).void
      for
        _ <- people.seed(builder, isMember = true, owner)
        _ <- people.grant(builder, admin)
        _ <- people.seed(activeMember, isMember = true, member)
        _ <- people.seed(removed, isMember = true, owner, member)
        _ <- applied(awaiting, 1)
        _ <- applied(declined, 2)
        _ <- applied(blocked, 3)
        _ <- applied(invited, 4)
        _ <- people.manage(builder, removed, PeopleOperation.Remove)
        _ <- people.manage(builder, declined, PeopleOperation.Decline)
        _ <- people.manage(builder, blocked, PeopleOperation.Block)
        _ <- people.manage(builder, invited, PeopleOperation.Decline)
        _ <- people.manage(builder, invited, PeopleOperation.Invite(admissionRoles(member)))
      yield ()
    }

  private val noteEntity = MarcelEntity.of[Note].name

  private def notesOf(db: RawDb): Int = db.get(noteEntity).fold(0)(_.size)

  private def notesIn(response: DbSyncResponse): Int = response match
    case DbSyncResponse.Snapshot(db, _) => notesOf(db)
    case DbSyncResponse.Delta(_) => 0

  private def cursorOf(response: DbSyncResponse): EventId = response match
    case DbSyncResponse.Snapshot(_, cursor) => cursor
    case DbSyncResponse.Delta(patch) => patch.cursor

  private final class LiveSocket(frames: Queue[IO, String]):
    def next: IO[Json] = nextWithin(5.seconds)

    def nextWithin(limit: FiniteDuration): IO[Json] =
      frames.take.timeout(limit).flatMap(text => IO.fromEither(parse(text)))

    def nextWhere(isWanted: Json => Boolean): IO[Json] =
      next.flatMap(frame => if isWanted(frame) then IO.pure(frame) else nextWhere(isWanted))

    def drain: IO[Unit] =
      frames.tryTake.flatMap(_.fold(IO.unit)(_ => drain))

  private def notesUpserted(frame: Json): Int =
    frame.hcursor
      .downField("patch")
      .downField("upserts")
      .downField(noteEntity.value)
      .focus
      .flatMap(_.asObject)
      .fold(0)(_.size)

  private def notesDeleted(frame: Json): Int =
    frame.hcursor
      .downField("patch")
      .downField("deletes")
      .downField(noteEntity.value)
      .focus
      .flatMap(_.asArray)
      .fold(0)(_.size)

  private def liveSocket[A](world: World, asPerson: Email)(use: LiveSocket => IO[A]): IO[A] =
    (for
      token <- Resource.eval(world.tokenFor(asPerson))
      server <- NettyServer.serve(ipv4"127.0.0.1", port"0")(world.appFor)
      dispatcher <- Dispatcher.parallel[IO]
      frames <- Resource.eval(Queue.unbounded[IO, String])
      _ <- Resource.make(openSocket(server.baseUri, token, dispatcher, frames))(socket =>
        IO.fromCompletableFuture(IO(socket.sendClose(WebSocket.NORMAL_CLOSURE, "done")))
          .void
          .handleError(_ => ())
      )
    yield LiveSocket(frames)).use(use)

  private def openSocket(
      baseUri: Uri,
      token: String,
      dispatcher: Dispatcher[IO],
      frames: Queue[IO, String]
  ): IO[WebSocket] =
    val listener = new WebSocket.Listener:
      override def onOpen(webSocket: WebSocket): Unit = webSocket.request(1)

      override def onText(
          webSocket: WebSocket,
          data: CharSequence,
          last: Boolean
      ): CompletionStage[?] =
        if last then dispatcher.unsafeRunAndForget(frames.offer(data.toString))
        webSocket.request(1)
        CompletableFuture.completedFuture(())
    val uri = java.net.URI.create(
      s"ws://127.0.0.1:${baseUri.authority.flatMap(_.port).get}/__marcel/ws/commits"
    )
    IO.fromCompletableFuture(
      IO(
        HttpClient
          .newHttpClient()
          .newWebSocketBuilder()
          .header("Cookie", s"${AuthMiddleware.SessionCookieName}=$token")
          .buildAsync(uri, listener)
      )
    )

  /** The server subscribes after the handshake, so commit until a frame arrives. */
  private def publishUntilSubscribed(world: World, socket: LiveSocket): IO[Unit] =
    world.command(PublicNoteSpec.name, None) *>
      socket.nextWithin(200.millis).void.handleErrorWith(_ => publishUntilSubscribed(world, socket))

  private val notActive = List(invited, awaiting, removed, blocked, declined)

  test("the fixture reaches every membership state this spec relies on"):
    inEveryState.use { world =>
      List(builder, activeMember, invited, awaiting, removed, blocked, declined)
        .traverse(world.people.person(_).map(_.standing))
        .map(standings =>
          assertEquals(
            standings,
            List(
              AccessStanding.Active,
              AccessStanding.Active,
              AccessStanding.Invited,
              AccessStanding.AwaitingApproval,
              AccessStanding.Removed,
              AccessStanding.Blocked,
              AccessStanding.Declined
            )
          )
        )
    }

  test("an Active member runs authenticated and scoped commands and queries"):
    inEveryState.use { world =>
      for
        authenticated <- world.command(MemberNoteSpec.name, Some(activeMember))
        scoped <- world.command(OwnerNoteSpec.name, Some(builder))
        queried <- world.query(Some(activeMember))
        seen <- world.visibleNotes(Some(activeMember))
      yield
        assertEquals(authenticated, Status.Ok)
        assertEquals(scoped, Status.Ok)
        assertEquals(queried, Status.Ok)
        assertEquals(seen, 2)
    }

  test("a valid token of a person who is not Active is refused on every protected request"):
    inEveryState.use { world =>
      for
        _ <- world.command(MemberNoteSpec.name, Some(activeMember))
        results <- notActive.traverse { person =>
          (
            world.command(MemberNoteSpec.name, Some(person)),
            world.command(OwnerNoteSpec.name, Some(person)),
            world.query(Some(person)),
            world.visibleNotes(Some(person)),
            world.status("/__marcel/admin/stats", Some(person))
          ).tupled
        }
      yield results.foreach { case (command, scoped, query, notes, adminStats) =>
        assertEquals(command, Status.Unauthorized)
        assertEquals(scoped, Status.Unauthorized)
        assertEquals(query, Status.Unauthorized)
        assertEquals(notes, 0)
        assertEquals(adminStats, Status.Unauthorized)
      }
    }

  test("a Removed person keeps their scopes but they stop counting"):
    inEveryState.use { world =>
      for
        removedPerson <- world.people.person(removed)
        scoped <- world.command(OwnerNoteSpec.name, Some(removed))
      yield
        assertEquals(removedPerson.userScopes, Set(owner, member))
        assertEquals(scoped, Status.Unauthorized)
    }

  test("public commands answer every caller and create no membership"):
    inEveryState.use { world =>
      for
        before <- world.people.everyone.map(_.flatMap(_.membership).size)
        anonymous <- world.command(PublicNoteSpec.name, None)
        others <- notActive.traverse(person => world.command(PublicNoteSpec.name, Some(person)))
        after <- world.people.everyone.map(_.flatMap(_.membership).size)
      yield
        assertEquals(anonymous, Status.Ok)
        assertEquals(others, notActive.map(_ => Status.Ok))
        assertEquals(after, before)
    }

  test("a removed admin cannot make a fresh framework-admin request"):
    inEveryState.use { world =>
      for
        whileActive <- world.status("/__marcel/admin/stats", Some(builder))
        _ <- world.people.seed(Email.unsafe("zed@example.com"), isMember = true, owner)
        _ <- world.people.manage(builder, builder, PeopleOperation.Remove)
        afterRemoval <- world.status("/__marcel/admin/stats", Some(builder))
        anonymous <- world.status("/__marcel/admin/stats", None)
      yield
        assertEquals(whileActive, Status.Ok)
        assertEquals(afterRemoval, Status.Unauthorized)
        assertEquals(anonymous, Status.Unauthorized)
    }

  test("a person admitted later acts at once and a removed person stops at once"):
    inEveryState.use { world =>
      for
        waiting <- world.command(MemberNoteSpec.name, Some(awaiting))
        _ <- world.people.manage(builder, awaiting, PeopleOperation.Approve)
        admitted <- world.command(MemberNoteSpec.name, Some(awaiting))
        _ <- world.people.manage(builder, activeMember, PeopleOperation.Remove)
        removedNow <- world.command(MemberNoteSpec.name, Some(activeMember))
      yield
        assertEquals(waiting, Status.Unauthorized)
        assertEquals(admitted, Status.Ok)
        assertEquals(removedNow, Status.Unauthorized)
    }

  test("a role change and a removal count from the next request of someone already seen"):
    inEveryState.use { world =>
      def act = (
        world.command(OwnerNoteSpec.name, Some(activeMember)),
        world.command(MemberNoteSpec.name, Some(activeMember)),
        world.query(Some(activeMember))
      ).tupled
      def manage(operation: PeopleOperation) =
        world.people.manage(builder, activeMember, operation)
      for
        asMember <- act *> act
        _ <- manage(PeopleOperation.ChangeRoles(admissionRoles(owner, member)))
        asOwner <- act *> act
        _ <- manage(PeopleOperation.ChangeRoles(admissionRoles(member)))
        asMemberAgain <- act *> act
        _ <- manage(PeopleOperation.Remove)
        onceRemoved <- act *> act
        _ <- manage(PeopleOperation.Restore(admissionRoles(member)))
        onceRestored <- act
      yield
        val member = (Status.Forbidden, Status.Ok, Status.Ok)
        val refused = (Status.Unauthorized, Status.Unauthorized, Status.Unauthorized)
        assertEquals(asMember, member)
        assertEquals(asOwner, (Status.Ok, Status.Ok, Status.Ok))
        assertEquals(asMemberAgain, member)
        assertEquals(onceRemoved, refused)
        assertEquals(onceRestored, member)
    }

  test("a member removed while offline gets a snapshot without protected rows on reconnect"):
    inEveryState.use { world =>
      for
        _ <- world.command(MemberNoteSpec.name, Some(activeMember))
        connected <- world.sync(activeMember)
        _ <- world.people.manage(builder, activeMember, PeopleOperation.Remove)
        reconnected <- world.sync(activeMember, since = Some(cursorOf(connected)))
      yield
        assertEquals(notesIn(connected), 1)
        reconnected match
          case DbSyncResponse.Snapshot(db, _) => assertEquals(notesOf(db), 0)
          case DbSyncResponse.Delta(patch) => fail(s"expected a snapshot, got $patch")
    }

  test("a member who stays admitted gets a delta on reconnect"):
    inEveryState.use { world =>
      for
        connected <- world.sync(activeMember)
        _ <- world.command(MemberNoteSpec.name, Some(activeMember))
        reconnected <- world.sync(activeMember, since = Some(cursorOf(connected)))
      yield reconnected match
        case DbSyncResponse.Delta(patch) =>
          assertEquals(patch.upserts.get(noteEntity).map(_.size), Some(1))
        case DbSyncResponse.Snapshot(_, _) => fail("expected a delta")
    }

  test("ChangePassword runs for an Active member and is refused once they are removed"):
    inEveryState.use { world =>
      def change(person: Email) =
        world.people
          .invokeAs(
            person,
            ChangePasswordCommand.name,
            ChangePasswordCommand(SeededAccounts.passwordHash, SeededAccounts.passwordHash)
          )
          .attempt
          .map(_.isRight)
      for
        _ <- List(activeMember, declined).traverse_(email =>
          world.people.runtime
            .invoke(SeedCredentialHandler, SeedCredential(email), clientReqId = ClientReqId.fresh())
        )
        whileActive <- change(activeMember)
        _ <- world.people.manage(builder, activeMember, PeopleOperation.Remove)
        afterRemoval <- change(activeMember)
        neverAdmitted <- change(declined)
      yield assertEquals((whileActive, afterRemoval, neverAdmitted), (true, false, false))
    }

  test("password reset follows membership: Active, invited and waiting people only"):
    inEveryState.use { world =>
      val everyone = List(activeMember, invited, awaiting, declined, removed, blocked)
      for
        _ <- everyone.traverse_ { email =>
          world.people.runtime.invoke(
            SeedCredentialHandler,
            SeedCredential(email),
            clientReqId = ClientReqId.fresh()
          )
        }
        state <- world.people.runtime.state
      yield
        given TypedDb[Any] = TypedDb.detached[Any](state)
        assertEquals(
          everyone.map(email => email -> ResettableAccounts.findByEmail(email).isDefined),
          List(
            activeMember -> true,
            invited -> true,
            awaiting -> true,
            declined -> false,
            removed -> false,
            blocked -> false
          )
        )
    }

  test("a connection opened while waiting receives rows once approved"):
    inEveryState.use { world =>
      liveSocket(world, awaiting) { socket =>
        for
          _ <- publishUntilSubscribed(world, socket)
          _ <- socket.drain
          _ <- world.people.manage(builder, awaiting, PeopleOperation.Approve)
          approved <- socket.nextWhere(notesUpserted(_) > 0)
        yield assert(notesUpserted(approved) > 0)
      }
    }

  test("a connection that lost its membership has its protected rows deleted"):
    inEveryState.use { world =>
      liveSocket(world, activeMember) { socket =>
        for
          _ <- publishUntilSubscribed(world, socket)
          _ <- socket.drain
          _ <- world.people.manage(builder, activeMember, PeopleOperation.Remove)
          cleared <- socket.nextWhere(notesDeleted(_) > 0)
          _ <- world.command(PublicNoteSpec.name, None)
          afterwards <- socket.next
        yield
          assert(notesDeleted(cleared) > 0)
          assertEquals(notesUpserted(afterwards), 0)
      }
    }

  test("a connection whose member is restored receives rows again"):
    inEveryState.use { world =>
      liveSocket(world, removed) { socket =>
        for
          _ <- publishUntilSubscribed(world, socket)
          _ <- socket.drain
          _ <- world.people.manage(
            builder,
            removed,
            PeopleOperation.Restore(admissionRoles(member))
          )
          restored <- socket.nextWhere(notesUpserted(_) > 0)
        yield assert(notesUpserted(restored) > 0)
      }
    }

  test("anonymous catch-up with a cursor is a fresh snapshot, whatever the credentials"):
    inEveryState.use { world =>
      for
        _ <- world.command(MemberNoteSpec.name, Some(activeMember))
        connected <- world.sync(activeMember)
        _ <- world.people.manage(builder, activeMember, PeopleOperation.Remove)
        expired <- world.expiredTokenFor(activeMember)
        valid <- world.tokenFor(activeMember)
        since = Some(cursorOf(connected))
        withExpired <- world.syncWithToken(Some(expired), since)
        withAbsent <- world.syncWithToken(None, since)
        withRemovedToken <- world.syncWithToken(Some(valid), since)
      yield List(withExpired, withAbsent, withRemovedToken).foreach {
        case DbSyncResponse.Snapshot(db, _) => assertEquals(notesOf(db), 0)
        case DbSyncResponse.Delta(patch) => fail(s"expected a snapshot, got $patch")
      }
    }

  test("a reconnect after an offline approval or restoration gets a snapshot"):
    inEveryState.use { world =>
      for
        _ <- world.command(MemberNoteSpec.name, Some(activeMember))
        waitingBefore <- world.sync(awaiting)
        removedBefore <- world.sync(removed)
        _ <- world.people.manage(builder, awaiting, PeopleOperation.Approve)
        _ <- world.people.manage(
          builder,
          removed,
          PeopleOperation.Restore(admissionRoles(member))
        )
        approved <- world.sync(awaiting, since = Some(cursorOf(waitingBefore)))
        restored <- world.sync(removed, since = Some(cursorOf(removedBefore)))
      yield List(approved, restored).foreach {
        case DbSyncResponse.Snapshot(db, _) => assertEquals(notesOf(db), 1)
        case DbSyncResponse.Delta(patch) => fail(s"expected a snapshot, got $patch")
      }
    }

  test("lifecycle commands have no HTTP route, whoever calls them"):
    inEveryState.use { world =>
      def requestAccess(person: Email) =
        val body = CommandRequest(args = Json.obj(), clientReqId = ClientReqId.fresh().value).asJson
        world.request(
          Method.POST,
          "/__marcel/commands/MarcelRequestAccess",
          Some(person),
          Some(body)
        )
      (activeMember :: notActive)
        .traverse(person => requestAccess(person).map(_.status))
        .map(statuses =>
          assertEquals(statuses, (activeMember :: notActive).map(_ => Status.NotFound))
        )
    }
