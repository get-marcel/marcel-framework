package marcel.test

import cats.data.NonEmptySet
import cats.effect.IO
import cats.syntax.all.*
import marcel.core.*
import marcel.jobs.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.values.*
import marcel.appaccess.*
import marcel.auth.{EmailOwnershipProofs, EmailProofToken, InvitationLinkError}
import marcel.effects.*
import marcel.jobs.EffectExecution
import munit.CatsEffectSuite
import scalatags.Text.Frag

import java.net.URI
import java.time.Instant
import java.nio.file.{Files, Path}
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import AppAccessFixtures.*

final class ScriptedInvitationSender(
    outcomes: List[Either[PortFailure[EmailError], EmailMessageId]] = Nil
) extends EmailSender derives Effect:
  private val remaining = new AtomicReference(outcomes)
  private val received = new ConcurrentLinkedQueue[SentEmail]()

  final def sent: List[SentEmail] = received.iterator.asScala.toList

  def send_!(
      to: Email,
      subject: String,
      html: Frag,
      text: String,
      from: Option[Email]
  )(using NonIdempotentWriteEffect): Either[PortFailure[EmailError], EmailMessageId] =
    received.add(SentEmail(Email.unsafe("platform@example.com"), to, subject, html.render, text))
    remaining.getAndUpdate(_.drop(1)).headOption.getOrElse(Right(EmailMessageId("accepted")))

class InvitationDeliverySpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val access = DeclaredAccess(
    AccessPolicy(
      EntryPolicy.InviteOnly,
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
    ),
    builderRoles = Set.empty
  )
  private val bia = Email.unsafe("bia@example.com")

  private final class Delivery(
      val people: PeopleRuntime,
      val clock: MovableClock,
      workers: Workers
  ):
    def deliver: IO[Unit] = AuthTestSupport.deliverQueuedEffects(workers)

    def effects: IO[List[TrackedEffect]] =
      people.runtime.state.map(state => TypedDb.detached[Any](state).view[TrackedEffect].all)

  private type Workers = Runtime.HandDrivenWorkers[Unit]

  private def delivering[A](path: Path, sender: EmailSender, startingAt: Instant = appliedAt)(
      use: Delivery => IO[A]
  ): IO[A] =
    val clock = MovableClock(startingAt)
    val options = PeopleRuntime.deliveringOptions(path, access, sender, clock)
    PeopleRuntime.started(options, clock).use { people =>
      val workers = Runtime.handDrivenWorkers(people.runtime, options, IO(clock.currentInstant))
      use(Delivery(people, clock, workers))
    }

  private def freshPath: IO[Path] = IO(Files.createTempFile("invitation-delivery-", ".db"))

  private def tokenIn(mail: SentEmail): EmailProofToken =
    val link = mail.text.split("\\s+").find(_.contains("#token=")).getOrElse(fail("no link"))
    EmailProofToken(URI.create(link).getRawFragment.stripPrefix("token="))

  private def currentTokenOf(membership: AppMembership): EmailProofToken =
    membership.status match
      case MembershipStatus.Invited(_, linkCounter, issuedAt) =>
        EmailOwnershipProofs.issue(membership.id, linkCounter, issuedAt, PeopleRuntime.linkKey)
      case other => fail(s"not invited: $other")

  private def invite(delivery: Delivery): IO[Unit] =
    for
      _ <- delivery.people.seed(stewardEmail, isMember = true, owner)
      _ <- delivery.people.manage(
        stewardEmail,
        bia,
        PeopleOperation.Invite(admissionRoles(member))
      )
    yield ()

  private def remove(delivery: Delivery): IO[List[Event]] =
    delivery.people.manage(stewardEmail, bia, PeopleOperation.Remove)

  private def crashAfterAttempt(delivery: Delivery): IO[Unit] =
    for
      state <- delivery.people.runtime.state
      job = state.trackedJobs.all
        .find(_.jobType == EffectExecution.jobType)
        .getOrElse(fail("no delivery job"))
      effect <- delivery.effects.map(_.head)
      openedAt = delivery.clock.currentInstant
      startedAt = openedAt.minusMillis(1L)
      _ <- delivery.people.runtime.appendInternalWithDrafts(
        builders = Nil,
        drafts = List(
          EventDraft.JobAttempted(job.id, 1, Some("crashed-worker"), startedAt, Some(openedAt)),
          EventDraft.EffectAttempted(effect.id, 1, job.id, 1, startedAt)
        ),
        principal = job.principal
      )
    yield ()

  test("the delivered link admits the invitee, expires after seven days, and is not logged"):
    val sender = new ScriptedInvitationSender
    for
      path <- freshPath
      outcome <- delivering(path, sender) { delivery =>
        val people = delivery.people
        for
          _ <- invite(delivery)
          _ <- delivery.deliver
          invited <- people.person(bia)
          loggedBeforeAccepting <- EventStore.readAll(path)
          token = tokenIn(sender.sent.head)
          membership = invited.membership.getOrElse(fail("no membership"))
          verifiedAt = (day: Long) =>
            EmailOwnershipProofs.verify(
              token,
              decidedAt.plusSeconds(day * 86400),
              id => Option.when(id == membership.id)(membership),
              PeopleRuntime.linkKey
            )
          _ <- people.acceptWith(token)
          admitted <- people.person(bia)
        yield (
          verifiedAt(6).isRight,
          verifiedAt(7).left.toOption,
          admitted.membershipStatus,
          loggedBeforeAccepting.toString.contains(token.value)
        )
      }
    yield
      assertEquals(
        outcome,
        (true, Some(InvitationLinkError.Expired), Some(MembershipStatus.Active), false)
      )
      assertEquals(sender.sent.map(_.to), List(bia))

  test("a retried delivery sends the same link"):
    val sender = new ScriptedInvitationSender(
      List(Left(PortFailure.NotSent("provider down")))
    )
    for
      path <- freshPath
      _ <- delivering(path, sender) { delivery =>
        for
          _ <- invite(delivery)
          _ <- delivery.deliver
          _ = delivery.clock.advanceBy(1.minute)
          _ <- delivery.deliver
        yield ()
      }
    yield
      assertEquals(sender.sent.size, 2)
      assertEquals(tokenIn(sender.sent.head), tokenIn(sender.sent(1)))

  test("a restart between commit and send resumes delivery without a new invitation"):
    val sender = new ScriptedInvitationSender
    for
      path <- freshPath
      _ <- delivering(path, sender)(invite)
      sentBeforeRestart = sender.sent
      memberships <- delivering(path, sender, startingAt = decidedAt) { delivery =>
        delivery.deliver *> delivery.people.everyone.map(_.count(_.membership.isDefined))
      }
    yield
      assertEquals(sentBeforeRestart, Nil)
      assertEquals(sender.sent.map(_.to), List(bia))
      assertEquals(memberships, 2)

  test("only the latest link of a resent invitation is delivered"):
    val sender = new ScriptedInvitationSender
    for
      path <- freshPath
      resent <- delivering(path, sender) { delivery =>
        for
          _ <- invite(delivery)
          _ <- delivery.people.manage(stewardEmail, bia, PeopleOperation.ResendInvitation)
          _ <- delivery.deliver
          person <- delivery.people.person(bia)
        yield person.membership.getOrElse(fail("no membership"))
      }
    yield assertEquals(sender.sent.map(tokenIn), List(currentTokenOf(resent)))

  test("an invitation ended before delivery sends nothing"):
    val sender = new ScriptedInvitationSender
    for
      path <- freshPath
      _ <- delivering(path, sender) { delivery =>
        invite(delivery) *> remove(delivery) *> delivery.deliver
      }
    yield assertEquals(sender.sent, Nil)

  test("a delivery recovered after a crash does not send an invitation removed meanwhile"):
    val sender = new ScriptedInvitationSender
    for
      path <- freshPath
      statuses <- delivering(path, sender) { delivery =>
        for
          _ <- invite(delivery)
          _ <- crashAfterAttempt(delivery)
          _ <- remove(delivery)
          _ <- delivery.deliver
          effects <- delivery.effects
        yield effects.map(effect => (effect.status, effect.attempts.map(_.outcome)))
      }
    yield
      assertEquals(sender.sent, Nil)
      statuses match
        case List(
              (EffectStatus.Failed(reason, _, _), List(Some(_: AttemptOutcome.OutcomeUnknown)))
            ) =>
          assert(reason.contains("accepted, replaced or ended"), reason)
        case other => fail(s"expected one failed delivery with an unknown attempt, got $other")

  test("a delivery recovered after a crash does not send a link replaced meanwhile"):
    val sender = new ScriptedInvitationSender
    for
      path <- freshPath
      resent <- delivering(path, sender) { delivery =>
        for
          _ <- invite(delivery)
          _ <- crashAfterAttempt(delivery)
          _ <- delivery.people.manage(stewardEmail, bia, PeopleOperation.ResendInvitation)
          _ <- delivery.deliver
          person <- delivery.people.person(bia)
        yield person.membership.getOrElse(fail("no membership"))
      }
    yield assertEquals(sender.sent.map(tokenIn), List(currentTokenOf(resent)))

  test("a delivery recovered after a crash still sends a link that is current"):
    val sender = new ScriptedInvitationSender
    for
      path <- freshPath
      _ <- delivering(path, sender) { delivery =>
        invite(delivery) *> crashAfterAttempt(delivery) *> delivery.deliver
      }
    yield assertEquals(sender.sent.map(_.to), List(bia))

  test("a link that expired before it could be sent is not sent and fails the delivery"):
    val sender = new ScriptedInvitationSender
    for
      path <- freshPath
      statuses <- delivering(path, sender) { delivery =>
        for
          _ <- invite(delivery)
          _ = delivery.clock.advanceBy(8.days)
          _ <- delivery.deliver
          effects <- delivery.effects
        yield effects.map(_.status)
      }
    yield
      assertEquals(sender.sent, Nil)
      statuses match
        case List(EffectStatus.Failed(_, _, Some(knownError))) =>
          assertEquals(knownError.as[FrameworkEmailError], Right(FrameworkEmailError.LinkExpired))
        case other => fail(s"expected one failed delivery, got $other")

  test("an unconfigured platform sender leaves a failed, visible delivery"):
    for
      path <- freshPath
      statuses <- delivering(path, PlatformEmailSender.Unconfigured) { delivery =>
        for
          _ <- invite(delivery)
          _ <- delivery.deliver
          effects <- delivery.effects
        yield effects.map(_.status)
      }
    yield statuses match
      case List(EffectStatus.Failed(_, _, Some(knownError))) =>
        assertEquals(
          knownError.as[FrameworkEmailError],
          Right(
            FrameworkEmailError.Email(
              EmailError.NotConfigured(PlatformEmailEnv.EnvApiKey, "it is not set")
            )
          )
        )
      case other => fail(s"expected one failed delivery, got $other")

  private def deliveryShown(delivery: Delivery): IO[Option[InvitationDelivery]] =
    delivery.people
      .directoryFor(stewardEmail)
      .map(
        _.flatMap(_.toOption)
          .flatMap(_.find(_.access.email == bia))
          .flatMap(_.delivery)
      )

  private def resend(delivery: Delivery, at: Instant = decidedAt): IO[List[Event]] =
    delivery.people.manage(stewardEmail, bia, PeopleOperation.ResendInvitation, at = at)

  private def exhaustRecipientBudget(delivery: Delivery): IO[Unit] =
    invite(delivery) *> resend(delivery) *> resend(delivery).void

  private val limitReached = "INVITATION_LIMIT_REACHED"

  test("people management sees the delivery pending, then delivered"):
    val sender = new ScriptedInvitationSender
    for
      path <- freshPath
      shown <- delivering(path, sender) { delivery =>
        for
          _ <- invite(delivery)
          queued <- deliveryShown(delivery)
          _ <- delivery.deliver
          sent <- deliveryShown(delivery)
        yield (queued, sent)
      }
    yield assertEquals(
      shown,
      (Some(InvitationDelivery.Pending), Some(InvitationDelivery.Sent))
    )

  test("a refused delivery shows as failed, keeps the person Invited and can be resent"):
    val sender = new ScriptedInvitationSender(
      List(Left(PortFailure.Known(EmailError.Other("validation_error", "refused"))))
    )
    for
      path <- freshPath
      shown <- delivering(path, sender) { delivery =>
        for
          _ <- invite(delivery)
          _ <- delivery.deliver
          failed <- deliveryShown(delivery)
          invitedAfterFailure <- delivery.people.person(bia).map(_.membershipStatus)
          _ <- resend(delivery)
          resending <- deliveryShown(delivery)
          _ <- delivery.deliver
          resent <- deliveryShown(delivery)
        yield (failed, invitedAfterFailure, resending, resent)
      }
    yield
      assertEquals(
        shown,
        (
          Some(InvitationDelivery.Failed),
          Some(MembershipStatus.Invited(admissionRoles(member), LinkCounter.first, decidedAt)),
          Some(InvitationDelivery.Pending),
          Some(InvitationDelivery.Sent)
        )
      )
      assertEquals(sender.sent.size, 2)

  test("a fourth invitation email to one person in a day is refused"):
    for
      path <- freshPath
      outcome <- delivering(path, new ScriptedInvitationSender) { delivery =>
        for
          _ <- exhaustRecipientBudget(delivery)
          refused <- PeopleRuntime.refusalOf(resend(delivery))
          emails <- delivery.people.invitationEmails
        yield (refused, emails.size)
      }
    yield assertEquals(outcome, (limitReached, 3))

  test("the limit lifts once the window has passed"):
    for
      path <- freshPath
      emails <- delivering(path, new ScriptedInvitationSender) { delivery =>
        for
          _ <- exhaustRecipientBudget(delivery)
          _ <- resend(delivery, at = decidedAt.plus(java.time.Duration.ofHours(25)))
          emails <- delivery.people.invitationEmails
        yield emails.size
      }
    yield assertEquals(emails, 4)

  test("an app-wide limit refuses an invitation to a new person"):
    val invitees = (1 to 30).map(index => Email.unsafe(s"invitee$index@example.com")).toList
    for
      path <- freshPath
      outcome <- delivering(path, new ScriptedInvitationSender) { delivery =>
        for
          _ <- delivery.people.seed(stewardEmail, isMember = true, owner)
          _ <- invitees.traverse_(email =>
            delivery.people.manage(
              stewardEmail,
              email,
              PeopleOperation.Invite(admissionRoles(member))
            )
          )
          refused <- PeopleRuntime.refusalOf(
            delivery.people.manage(
              stewardEmail,
              bia,
              PeopleOperation.Invite(admissionRoles(member))
            )
          )
          emails <- delivery.people.invitationEmails
        yield (refused, emails.size)
      }
    yield assertEquals(outcome, (limitReached, 30))

  test("an operation that sends no link is not limited"):
    for
      path <- freshPath
      status <- delivering(path, new ScriptedInvitationSender) { delivery =>
        exhaustRecipientBudget(delivery) *> remove(delivery) *>
          delivery.people.person(bia).map(_.membershipStatus)
      }
    yield assertEquals(
      status,
      Some(
        MembershipStatus.Removed(
          RemovedFrom.Invitation(admissionRoles(member), LinkCounter.first.next.next)
        )
      )
    )

  test("a caller without people authority gets the same refusal whatever the budget"):
    for
      path <- freshPath
      refusals <- delivering(path, new ScriptedInvitationSender) { delivery =>
        def asSam = PeopleRuntime.refusalOf(
          delivery.people.manage(sam, bia, PeopleOperation.ResendInvitation)
        )
        for
          _ <- delivery.people.seed(sam, isMember = true)
          _ <- invite(delivery)
          withBudget <- asSam
          _ <- resend(delivery)
          _ <- resend(delivery)
          exhausted <- asSam
        yield (withBudget, exhausted)
      }
    yield
      assertNotEquals(refusals._1, limitReached)
      assertEquals(refusals._2, refusals._1)

  test("a refusal about the person's standing wins over the limit"):
    for
      path <- freshPath
      refusals <- delivering(path, new ScriptedInvitationSender) { delivery =>
        def inviteAgain = PeopleRuntime.refusalOf(
          delivery.people.manage(
            stewardEmail,
            bia,
            PeopleOperation.Invite(admissionRoles(member))
          )
        )
        for
          _ <- invite(delivery)
          withBudget <- inviteAgain
          _ <- resend(delivery)
          _ <- resend(delivery)
          exhausted <- inviteAgain
        yield (withBudget, exhausted)
      }
    yield
      assertEquals(refusals._1, "PERSON_INVITED")
      assertEquals(refusals._2, "PERSON_INVITED")
