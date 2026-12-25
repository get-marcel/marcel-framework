package marcel.test

import io.circe.Json
import io.circe.syntax.*
import marcel.async.*
import marcel.core.*
import marcel.effects.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.server.*
import marcel.values.*
import marcel.write.*
import marcel.appaccess.{
  AdmissionRoles,
  AppMembership,
  EmailOwnershipEvidence,
  LinkCounter,
  MarcelInvitationEmailRequested,
  MembershipStatus,
  RemovedFrom
}
import marcel.auth.*
import marcel.auth.EmailOwnershipProofs.VerifiedInvitation
import marcel.testkit.{TestDb, row}
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.time.Instant

class EmailOwnershipProofSpec extends FunSuite:

  private def keyFor(secret: String): InvitationProofKey =
    InvitationProofKey
      .derive(secret.getBytes(StandardCharsets.UTF_8))
      .getOrElse(fail("key"))

  private val key = keyFor("app-secret")
  private val membershipId = RefTo[AppMembership]("membership-1")
  private val issuedAt = Instant.parse("2026-10-01T12:00:00Z")
  private val withinLifetime = Instant.parse("2026-10-05T00:00:00Z")
  private val expiry = Instant.parse("2026-10-08T12:00:00Z")

  private def membership(
      status: MembershipStatus,
      id: RefTo[AppMembership] = membershipId
  ): AppMembership =
    AppMembership(
      id,
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      Some(Email.unsafe("sam@example.com")),
      status,
      None
    )

  private def invitedAt(linkCounter: LinkCounter, at: Instant = issuedAt): AppMembership =
    membership(MembershipStatus.Invited(AdmissionRoles.none, linkCounter, at))

  private def issued(
      linkCounter: LinkCounter = LinkCounter.first,
      at: Instant = issuedAt,
      issuingKey: InvitationProofKey = key
  ): EmailProofToken =
    EmailOwnershipProofs.issue(membershipId, linkCounter, at, issuingKey)

  private def verified(
      token: EmailProofToken,
      current: AppMembership,
      now: Instant = withinLifetime
  ): Either[InvitationLinkError, VerifiedInvitation] =
    EmailOwnershipProofs.verify(token, now, id => Option.when(id == current.id)(current), key)

  test("an issued token verifies against the invitation it was issued for"):
    assertEquals(
      verified(issued(), invitedAt(LinkCounter.first)).map(_.membership),
      Right(membershipId)
    )

  test("current verification binds a link to its durable recipient and current User address"):
    val originalEmail = Email.unsafe("sam@example.com")
    val changedEmail = Email.unsafe("sam-changed@example.com")
    val user = User(
      RefTo("sam-user"),
      Instant.ofEpochMilli(1L),
      Instant.ofEpochMilli(1L),
      originalEmail,
      true,
      PermissionScopes.empty
    )
    val linked = invitedAt(LinkCounter.first).copy(email = None, userId = Some(user.id))
    val initial = TestDb.of[EmptyTuple](row(user), row(linked)).rawDb
    val request =
      MarcelInvitationEmailRequested(originalEmail, linked.id, LinkCounter.first, issuedAt)
    val meta = summon[EffectRequestedMeta[MarcelInvitationEmailRequested]]
    val intent = Event.EffectRequested(
      EventEnvelope(
        EventId("invitation-intent"),
        Instant.ofEpochMilli(1L),
        TxnId("invitation-intent")
      ),
      RefTo[TrackedEffect]("invitation-intent"),
      meta.effectType,
      meta.deliveryMode,
      Some("invitation-intent"),
      meta.encoder(request),
      meta.extractContext(request),
      JobPrincipal.unprivilegedSystem
    )
    val definitions = Map[EntityName, EntityDef[?]](
      MarcelEntity.of[TrackedEffect].name -> MarcelEntity.of[TrackedEffect]
    )
    val sent = Projection.applyEvent(initial, intent, definitions)
    def verifyIn(state: RawDb) =
      EmailOwnershipProofs.verifyCurrent(issued(), withinLifetime, key)(using
        TypedDb.detached[Any](state)
      )
    assertEquals(verifyIn(initial), Left(InvitationLinkError.Superseded))
    assertEquals(verifyIn(sent).map(_.membership), Right(membershipId))
    val successor = user.copy(id = RefTo("successor"))
    val changedUsers =
      TestDb.of[EmptyTuple](row(user.copy(email = changedEmail)), row(successor)).rawDb
    val changed = sent.updated(MarcelEntity.of[User].name, changedUsers(MarcelEntity.of[User].name))
    assertEquals(verifyIn(changed), Left(InvitationLinkError.Superseded))

  test("a retried delivery derives the same token"):
    assertEquals(issued(), issued())

  test("a token issued under another app's secret is invalid"):
    assertEquals(
      verified(issued(issuingKey = keyFor("other-secret")), invitedAt(LinkCounter.first)),
      Left(InvitationLinkError.Invalid)
    )

  test("a password reset token is never accepted as an invitation"):
    val resetKey = PasswordResetProofKey
      .derive("app-secret".getBytes(StandardCharsets.UTF_8))
      .getOrElse(fail("key"))
    val resetAsInvitation = EmailProof.sign(
      resetKey,
      membershipId.value,
      EmailProofMarker.of(LinkCounter.first.value.value.toString),
      expiry
    )
    assertEquals(
      verified(resetAsInvitation, invitedAt(LinkCounter.first)),
      Left(InvitationLinkError.Invalid)
    )

  test("changing the membership or expiry in a token breaks its MAC"):
    val token = issued()
    val tampered = EmailProof.sign(key, "membership-2", EmailProofMarker.of("1"), expiry)
    val sameMac = token.value.split('.')(1)
    val spliced = EmailProofToken(s"${tampered.value.split('.')(0)}.$sameMac")
    assertEquals(
      verified(spliced, invitedAt(LinkCounter.first)),
      Left(InvitationLinkError.Invalid)
    )

  test("a link superseded by a resend is reported only after its MAC verifies"):
    val first = issued()
    val resent = issued(LinkCounter.first.next, withinLifetime)
    val current = invitedAt(LinkCounter.first.next, withinLifetime)
    assertNotEquals(first, resent)
    assertEquals(verified(first, current).left.toOption, Some(InvitationLinkError.Superseded))
    assertEquals(verified(resent, current).map(_.membership), Right(membershipId))

  test("a link whose membership is gone or is another one is no longer invited"):
    val otherMembership = invitedAt(LinkCounter.first).copy(id = RefTo("membership-2"))
    assertEquals(
      verified(issued(), otherMembership).left.toOption,
      Some(InvitationLinkError.NoLongerInvited)
    )

  test("a link stops verifying once the membership is no longer Invited"):
    List(
      MembershipStatus.Active,
      MembershipStatus.AwaitingApproval(Instant.ofEpochMilli(1L)),
      MembershipStatus.Removed(RemovedFrom.Invitation(AdmissionRoles.none, LinkCounter.first))
    ).foreach(status =>
      assertEquals(
        verified(issued(), membership(status)).left.toOption,
        Some(InvitationLinkError.NoLongerInvited),
        status.toString
      )
    )

  test("a link is valid until seven days after issue and expired from then on"):
    val current = invitedAt(LinkCounter.first)
    assert(verified(issued(), current, expiry.minusSeconds(1)).isRight)
    assertEquals(verified(issued(), current, expiry), Left(InvitationLinkError.Expired))
    assertEquals(
      verified(issued(), current, expiry.plusSeconds(1)),
      Left(InvitationLinkError.Expired)
    )

  test("expiry derives from a fractional issue time at whole-second precision"):
    val fractionalIssue = issuedAt.plusMillis(700)
    val token = issued(at = fractionalIssue)
    val current = invitedAt(LinkCounter.first, fractionalIssue)
    assert(verified(token, current, expiry.minusNanos(1)).isRight)
    assertEquals(verified(token, current, expiry), Left(InvitationLinkError.Expired))

  test("a token round trips through JSON and still verifies"):
    val decoded = issued().asJson.as[EmailProofToken].getOrElse(fail("decode"))
    assertEquals(
      verified(decoded, invitedAt(LinkCounter.first)).map(_.membership),
      Right(membershipId)
    )

  test("garbage is invalid"):
    assertEquals(
      verified(EmailProofToken("not-a-token"), invitedAt(LinkCounter.first)),
      Left(InvitationLinkError.Invalid)
    )
    assertEquals(
      verified(EmailProofToken(""), invitedAt(LinkCounter.first)),
      Left(InvitationLinkError.Invalid)
    )

  test("invitation links need a non-empty auth secret and carry the public URL"):
    val publicUrl = AppPublicUrl.forScenarios
    assertEquals(InvitationLinks.derive(Array.emptyByteArray, publicUrl).isDefined, false)
    assertEquals(
      InvitationLinks
        .derive("app-secret".getBytes(StandardCharsets.UTF_8), publicUrl)
        .map(_.publicUrl),
      Some(publicUrl)
    )

  test("a verified invitation yields evidence bound to its membership"):
    val result = verified(issued(), invitedAt(LinkCounter.first))
    assertEquals(
      result.map(_.evidence),
      Right(EmailOwnershipEvidence.InvitationLink(membershipId))
    )
    assertEquals(result.map(_.membership), Right(membershipId))

  test("a decoded link token and its request never print the secret"):
    val token = issued()
    val body = Json.obj("token" -> token.value.asJson, "newPassword" -> "hunter2hunter2".asJson)
    val request = body.as[AuthRoutes.AcceptInvitationRequest].fold(throw _, identity)
    assert(!request.toString.contains(token.value), request.toString)
    assert(!request.toString.contains("hunter2hunter2"), request.toString)
    assertEquals(request.newPassword.map(_.value), Some("hunter2hunter2"))

  test("each link failure renders its own error code, kind and copy"):
    val rendered = InvitationLinkError.values.toList.map { error =>
      val kind = error.toOperationError match
        case _: OperationError.Permission => "permission"
        case _: OperationError.Conflict => "conflict"
        case other => fail(s"unexpected $other")
      val rendering = error.toOperationError
      error -> (OperationError.code(rendering), kind, OperationError.sourceText(rendering))
    }
    val invalid = "This invitation link is not valid. Ask for a new invitation."
    assertEquals(
      rendered,
      List(
        InvitationLinkError.Invalid -> ("INVITATION_LINK_INVALID", "permission", invalid),
        InvitationLinkError.Superseded -> (
          "INVITATION_LINK_STALE",
          "conflict",
          "This invitation link was replaced by a newer one. Use the latest email."
        ),
        InvitationLinkError.NoLongerInvited -> ("INVITATION_LINK_INVALID", "permission", invalid),
        InvitationLinkError.Expired -> (
          "INVITATION_LINK_EXPIRED",
          "permission",
          "This invitation link has expired. Ask for a new invitation."
        )
      )
    )
