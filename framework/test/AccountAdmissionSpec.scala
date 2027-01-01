package marcel.test

import cats.effect.IO
import cats.syntax.all.*
import io.circe.Encoder
import marcel.auth.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.values.*
import marcel.appaccess.*
import marcel.auth.{
  BootstrapFirstAdminCommand,
  LinkOrCreateOAuthUserCommand,
  RegisterUserCommand,
  SignUpCommand
}
import munit.CatsEffectSuite

import java.nio.file.Files
import java.time.Instant
import scala.concurrent.duration.*

import AppAccessFixtures.*
import PeopleRuntime.refusalOf

class AccountAdmissionSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val admin = PermissionScope.MarcelAdmin
  private val signedUpAt = Instant.parse("2026-10-03T09:00:00Z")
  private val openSignUp = EntryPolicy.OpenSignUp(admissionRoles(member))
  private val approvalRequired = EntryPolicy.ApprovalRequired(admissionRoles(member))

  private def withEntry[A](entry: EntryPolicy)(test: PeopleRuntime => IO[A]): IO[A] =
    PeopleRuntime
      .fresh(
        DeclaredAccess.inviteOnly
          .copy(policy = DeclaredAccess.inviteOnly.policy.copy(entry = entry))
      )
      .use(test)

  private def signUp(people: PeopleRuntime, email: Email): IO[List[Event]] =
    people.clockAt(signedUpAt) *>
      people.invokeAnonymously(
        SignUpCommand.name,
        SignUpCommand(email, PasswordHashes.labelled("signup"))
      )

  private def standingOf(people: PeopleRuntime, email: Email) =
    people.person(email).map(person => (person.membershipStatus, person.userScopes))

  private def hasPassword(people: PeopleRuntime, email: Email): IO[Boolean] =
    people.runtime.state.map { state =>
      given TypedDb[Any] = TypedDb.detached[Any](state)
      Users.findByEmail(email).flatMap(user => UserCredentials.passwordHashOf(user.id)).isDefined
    }

  private def withApprovalApp[A](test: Runtime[IO, ?, ?, ?] => IO[A]): IO[A] =
    IO(Files.createTempFile("approval-app-", ".db")).flatMap(path =>
      Runtime.create(ApprovalApp.opts.copy(dbPath = path, startJobWorker = false)).use(test)
    )

  test("password sign-up admits as the entry policy decides, with its credential"):
    for
      open <- withEntry(openSignUp)(people =>
        signUp(people, sam) >> (standingOf(people, sam), hasPassword(people, sam)).tupled
      )
      waiting <- withEntry(approvalRequired)(people =>
        (refusalOf(signUp(people, sam)), people.everyone).tupled
      )
      closed <- withEntry(EntryPolicy.InviteOnly)(people =>
        (refusalOf(signUp(people, sam)), people.everyone).tupled
      )
      duplicate <- withEntry(openSignUp)(people =>
        signUp(people, sam) >> refusalOf(signUp(people, sam))
      )
    yield
      assertEquals(open, ((Some(MembershipStatus.Active), Set(member)), true))
      assertEquals(waiting, ("REGISTRATION_CLOSED", Nil))
      assertEquals(closed, ("REGISTRATION_CLOSED", Nil))
      assertEquals(duplicate, "UNIQUENESS_VIOLATION")

  test("RegisterUser creates an Active member with no roles, outside the entry policy"):
    withEntry(EntryPolicy.InviteOnly)(people =>
      people.invokeAnonymously(RegisterUserCommand.name, RegisterUserCommand(sam, "bcrypt-hash")) >>
        (standingOf(people, sam), hasPassword(people, sam)).tupled
    ).map(registered =>
      assertEquals(registered, ((Some(MembershipStatus.Active), Set.empty), true))
    )

  test("a new provider sign-in admits through the entry policy"):
    withEntry(approvalRequired)(people =>
      val args = LinkOrCreateOAuthUserCommand(
        sam,
        provider = "google",
        subjectId = "google-sam"
      )
      people.clockAt(signedUpAt) >>
        people.invokeAnonymously(LinkOrCreateOAuthUserCommand.name, args) >>
        (standingOf(people, sam), hasPassword(people, sam)).tupled
    ).map(signedIn =>
      assertEquals(
        signedIn,
        ((Some(MembershipStatus.AwaitingApproval(signedUpAt)), Set.empty[PermissionScope]), false)
      )
    )

  test("a closed app refuses a new provider sign-in with the registration-closed code"):
    withEntry(EntryPolicy.InviteOnly)(people =>
      val args = LinkOrCreateOAuthUserCommand(sam, "google", "google-sam")
      (
        refusalOf(people.invokeAnonymously(LinkOrCreateOAuthUserCommand.name, args)),
        people.everyone
      ).tupled
    ).map(closed => assertEquals(closed, ("REGISTRATION_CLOSED", Nil)))

  test("the app's own approval-required options send a provider sign-in to the waiting list"):
    withApprovalApp { runtime =>
      val oauth = LinkOrCreateOAuthUserCommand(sam, "google", "google-sam")
      val password = SignUpCommand(sam, PasswordHashes.labelled("signup"))
      for
        refused <- refusalOf(
          runtime.invokeByName(
            SignUpCommand.name,
            Encoder[SignUpCommand].apply(password),
            clientReqId = ClientReqId.fresh()
          )
        )
        _ <- runtime.invokeByName(
          LinkOrCreateOAuthUserCommand.name,
          Encoder[LinkOrCreateOAuthUserCommand].apply(oauth),
          clientReqId = ClientReqId.fresh()
        )
        state <- runtime.state
      yield
        assertEquals(refused, "REGISTRATION_CLOSED")
        val person = AppPeople.access(sam)(using TypedDb.detached[Any](state))
        assert(
          person.membershipStatus.exists(_.isInstanceOf[MembershipStatus.AwaitingApproval]),
          s"${person.membershipStatus}"
        )
    }

  test("the builder bootstrap admits a new or existing email with the bootstrap scopes"):
    def bootstrap(people: PeopleRuntime, email: Email, isClaim: Boolean) =
      people.invokeAnonymously(
        BootstrapFirstAdminCommand.name,
        BootstrapFirstAdminCommand(
          email,
          hashedPassword = None,
          PermissionScopes(Set(admin, owner)),
          claimByScopes = isClaim
        )
      )
    for
      created <- withEntry(EntryPolicy.InviteOnly)(people =>
        bootstrap(people, stewardEmail, isClaim = false) >> standingOf(people, stewardEmail)
      )
      claimed <- withEntry(approvalRequired)(people =>
        people.seed(stewardEmail, isMember = false, member) >>
          people.requestAccess(stewardEmail, signedUpAt) >>
          bootstrap(people, stewardEmail, isClaim = true) >>
          standingOf(people, stewardEmail)
      )
    yield
      assertEquals(created, (Some(MembershipStatus.Active), Set(admin, owner)))
      assertEquals(claimed, (Some(MembershipStatus.Active), Set(admin, owner, member)))
