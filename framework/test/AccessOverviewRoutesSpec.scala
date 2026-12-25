package marcel.test

import java.time.Instant

import cats.data.NonEmptySet
import cats.effect.IO
import io.circe.Json
import marcel.auth.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.runtime.*
import marcel.schema.*
import marcel.server.*
import marcel.values.*
import marcel.appaccess.*
import marcel.auth.{AuthConfig, AuthMiddleware, JwtCodec, LoginMethod}
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.circeEntityDecoder
import org.http4s.implicits.*
import org.http4s.server.websocket.WebSocketBuilder2
import org.typelevel.ci.CIString

import java.nio.file.Files as JFiles
import scala.concurrent.duration.*

import AppAccessFixtures.*

class AccessOverviewRoutesSpec extends CatsEffectSuite:

  private val accessUri = uri"/__marcel/admin/access"
  private val seededPasswordHash = "$2a$12$seeded-password-hash-value"
  private val newcomer = Email.unsafe("newcomer@example.com")

  private val stewardAuthority = PeopleAuthority(
    owner,
    PeopleGrants(
      canInvite = true,
      assignableRoles = admissionRoles(owner, member),
      management = ManagementReach.Everyone
    )
  )

  private val inviteOnly = DeclaredAccess(
    AccessPolicy(
      EntryPolicy.InviteOnly,
      ApprovalAuthority.DeclaredFor(NonEmptySet.one(owner)),
      List(stewardAuthority)
    ),
    builderRoles = Set(owner)
  )

  private def serve(stand: AccessRoutesStand, request: Request[IO]): IO[Response[IO]] =
    for
      webDir <- IO(JFiles.createTempDirectory("access-overview-web-"))
      sockets <- WebSocketBuilder2[IO]
      response <- AuthMiddleware(AuthConfig(AccessRoutesStand.authSecret), stand.runtime.currentDb)(
        MarcelServer.routes(
          stand.runtime,
          SchemaDoc(Nil, Nil, Nil),
          ReadPolicy.denyAll,
          io.circe.Encoder.encodeUnit,
          Runtime.entityDefsByName(Nil),
          access = inviteOnly,
          scopeRegistry = registry.erased,
          adminJobsEnabled = false,
          webDir = fs2.io.file.Path.fromNioPath(webDir),
          ws = sockets,
          servedIndex = TestServedIndex.of(webDir)
        )
      ).orNotFound.run(request)
    yield response

  private def bearer(token: String): Header.Raw =
    Header.Raw(CIString("Authorization"), s"Bearer $token")

  private def tokenFor(subject: RefTo[User]): String =
    JwtCodec.sign(
      AccessRoutesStand.authSecret,
      subject,
      Instant.now(),
      1.hour
    )

  private val supervisorToken: String =
    tokenFor(RefTo[User](AuthMiddleware.InternalAdminSubject))

  private def seededStand(use: AccessRoutesStand => IO[Unit]): IO[Unit] =
    AccessRoutesStand.resource(inviteOnly).use { stand =>
      for
        _ <- stand.runtime.invoke(
          GrantScopesHandler,
          GrantScopes(stewardEmail, Set(PermissionScope.MarcelAdmin)),
          clientReqId = ClientReqId.fresh()
        )
        _ <- stand.seedCredential(
          stewardEmail,
          seededPasswordHash,
          ExternalIdentity("google", "google-ana")
        )
        _ <- stand.manage(sam, PeopleOperation.Invite(admissionRoles(member)))
        _ <- stand.seed(SeedPerson(newcomer, Set(member), isMember = true, isActive = true))
        _ <- use(stand)
      yield ()
    }

  private def errorOf(response: Response[IO]): IO[Option[String]] =
    response.as[Json].map(_.hcursor.downField("error").as[String].toOption)

  test("App Supervision's token reads the people, the registry and the declared policy"):
    seededStand { stand =>
      serve(stand, Request[IO](Method.GET, accessUri).putHeaders(bearer(supervisorToken)))
        .flatMap { response =>
          assertEquals(response.status, Status.Ok)
          response.as[AppAccessOverview].map { overview =>
            val steward = overview.people.find(_.email == stewardEmail).get
            assertEquals(steward.standing, InspectedStanding.Active)
            assertEquals(steward.roles, List(owner))
            assertEquals(steward.heldScopes, List(owner, PermissionScope.MarcelAdmin))
            assertEquals(
              steward.signInMethods,
              List(
                SignInMethod.Recognized(LoginMethod.EmailPassword),
                SignInMethod.Recognized(LoginMethod.Google)
              )
            )
            val invitee = overview.people.find(_.email == sam).get
            assertEquals(invitee.standing, InspectedStanding.Invited(InvitationDelivery.Pending))
            assertEquals(invitee.roles, List(member))
            assertEquals(invitee.heldScopes, Nil)
            assertEquals(
              overview.scopes.map(scope => scope.scope -> scope.origin),
              List(
                lead -> ScopeOrigin.App,
                member -> ScopeOrigin.App,
                owner -> ScopeOrigin.App,
                PermissionScope.MarcelAdmin -> ScopeOrigin.Framework
              )
            )
            assertEquals(
              overview.policy,
              AccessPolicyOverview(
                entry = EntryOverview.InviteOnly,
                authorities = List(stewardAuthority),
                builderScopes = List(owner, PermissionScope.MarcelAdmin)
              )
            )
          }
        }
    }

  test("the overview carries no password hash, token or invitation link"):
    seededStand { stand =>
      serve(stand, Request[IO](Method.GET, accessUri).putHeaders(bearer(supervisorToken)))
        .flatMap(_.bodyText.compile.string)
        .map { responseText =>
          assert(!responseText.contains(seededPasswordHash), responseText)
          assert(!responseText.contains("google-ana"), responseText)
          assert(!responseText.contains("#token="), responseText)
          assert(!responseText.toLowerCase.contains("password\""), responseText)
        }
    }

  test("a request without a token is refused as not signed in"):
    seededStand { stand =>
      serve(stand, Request[IO](Method.GET, accessUri)).flatMap { response =>
        assertEquals(response.status, Status.Unauthorized)
        errorOf(response).map(assertEquals(_, Some(FrameworkErrors.RequiresLogin)))
      }
    }

  test("the builder's session is refused even though it holds marcel:admin"):
    seededStand { stand =>
      for
        builder <- stand.user(stewardEmail)
        _ = assert(builder.exists(_.scopes.has(PermissionScope.MarcelAdmin)))
        session <- stand.sessionOf(stewardEmail)
        response <- serve(
          stand,
          Request[IO](Method.GET, accessUri).addCookie(session.name, session.content)
        )
        error <- errorOf(response)
      yield
        assertEquals(response.status, Status.Forbidden)
        assertEquals(error, Some("SUPERVISOR_ONLY"))
    }

  test("an app user's bearer token without marcel:admin is refused"):
    seededStand { stand =>
      for
        member <- stand.user(newcomer).map(_.get)
        response <- serve(
          stand,
          Request[IO](Method.GET, accessUri).putHeaders(bearer(tokenFor(member.id)))
        )
        error <- errorOf(response)
      yield
        assertEquals(response.status, Status.Forbidden)
        assertEquals(error, Some("SUPERVISOR_ONLY"))
    }

  test("a token signed with another secret is refused as not signed in"):
    seededStand { stand =>
      val forged = JwtCodec.sign(
        Array.fill[Byte](32)(1),
        RefTo[User](AuthMiddleware.InternalAdminSubject),
        Instant.now(),
        1.hour
      )
      serve(stand, Request[IO](Method.GET, accessUri).putHeaders(bearer(forged)))
        .map(response => assertEquals(response.status, Status.Unauthorized))
    }
