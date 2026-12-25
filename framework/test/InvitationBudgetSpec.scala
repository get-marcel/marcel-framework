package marcel.test

import marcel.effects.{EffectStatus, ManualParkReason, ParkCause}
import marcel.appaccess.*
import munit.FunSuite

import java.time.{Duration, Instant}

import AppAccessFixtures.*

class InvitationBudgetSpec extends FunSuite:

  private val now = Instant.parse("2026-10-10T12:00:00Z")
  private val budget = InvitationBudget(perRecipient = 2, perApp = 3, window = Duration.ofHours(1))
  private val bia = marcel.values.Email.unsafe("bia@example.com")

  private val invitedSam = membershipRow(
    MembershipStatus.Invited(admissionRoles(member), LinkCounter.first.next, decidedAt)
  )

  private def email(
      to: marcel.values.Email,
      minutesAgo: Long,
      counter: LinkCounter = LinkCounter.first,
      delivery: InvitationDelivery = InvitationDelivery.Sent
  ) = IssuedEmail(invitedSam.id, counter, to, now.minusSeconds(minutesAgo * 60), delivery)

  private def issued(to: marcel.values.Email, minutesAgo: Long) = email(to, minutesAgo)

  test("a recipient may receive up to the per-recipient limit inside the window"):
    assert(budget.allows(bia, now, List(issued(bia, 5))))
    assert(!budget.allows(bia, now, List(issued(bia, 5), issued(bia, 10))))

  test("the per-app limit counts every recipient"):
    val others = List(issued(sam, 5), issued(stewardEmail, 6), issued(sam, 7))
    assert(!budget.allows(bia, now, others))
    assert(budget.allows(bia, now, others.take(2)))

  test("an email older than the window no longer counts"):
    val old = List(issued(bia, 61), issued(bia, 90), issued(sam, 120))
    assert(budget.allows(bia, now, old))

  test("the standard budget is three per recipient and thirty per app a day"):
    val standard = InvitationBudget.standard
    assert(standard.allows(bia, now, List.fill(2)(issued(bia, 1))))
    assert(!standard.allows(bia, now, List.fill(3)(issued(bia, 1))))
    assert(standard.allows(bia, now, List.fill(29)(issued(sam, 1))))
    assert(!standard.allows(bia, now, List.fill(30)(issued(sam, 1))))

  private def link(counter: LinkCounter) = (invitedSam.id, counter)

  test("an Invited person shows the delivery of the link they currently hold"):
    val deliveries = IssuedDeliveries(
      Map(
        link(LinkCounter.first) -> InvitationDelivery.Failed,
        link(LinkCounter.first.next) -> InvitationDelivery.Sent
      )
    )
    assertEquals(deliveries.forMembership(invitedSam), Some(InvitationDelivery.Sent))

  test("an Invited person whose current link has no tracked email shows a failed delivery"):
    val deliveries = IssuedDeliveries(Map(link(LinkCounter.first) -> InvitationDelivery.Sent))
    assertEquals(deliveries.forMembership(invitedSam), Some(InvitationDelivery.Failed))

  test("a person who is not Invited shows no delivery"):
    val deliveries = IssuedDeliveries(Map(link(LinkCounter.first.next) -> InvitationDelivery.Sent))
    assertEquals(deliveries.forMembership(membershipRow(MembershipStatus.Active)), None)

  test("the newest tracked email of a link decides its delivery"):
    val counter = LinkCounter.first.next
    val emails = List(
      email(bia, 5, counter, InvitationDelivery.Sent),
      email(bia, 30, counter, InvitationDelivery.Failed),
      email(bia, 1, LinkCounter.first, InvitationDelivery.Failed)
    )
    assertEquals(
      IssuedDeliveries.fromEmails(emails),
      IssuedDeliveries(
        Map(
          link(counter) -> InvitationDelivery.Sent,
          link(LinkCounter.first) -> InvitationDelivery.Failed
        )
      )
    )
    assertEquals(
      IssuedDeliveries.fromEmails(emails.reverse).forMembership(invitedSam),
      Some(InvitationDelivery.Sent)
    )

  test("a delivery reads as pending until the platform sender accepts or the effect gives up"):
    import InvitationDelivery.fromStatus
    assertEquals(fromStatus(EffectStatus.Queued), InvitationDelivery.Pending)
    assertEquals(fromStatus(EffectStatus.Attempting), InvitationDelivery.Pending)
    assertEquals(
      fromStatus(EffectStatus.Retrying(Instant.ofEpochMilli(5L))),
      InvitationDelivery.Pending
    )
    assertEquals(fromStatus(EffectStatus.Sent(Instant.ofEpochMilli(5L))), InvitationDelivery.Sent)
    assertEquals(
      fromStatus(EffectStatus.Failed("no", Instant.ofEpochMilli(5L))),
      InvitationDelivery.Failed
    )
    assertEquals(
      fromStatus(
        EffectStatus.NeedsManualReconciliation(
          ManualParkReason.Unconsultable(ParkCause.NoAnswer),
          "unknown",
          Instant.ofEpochMilli(5L)
        )
      ),
      InvitationDelivery.Failed
    )
    assertEquals(
      fromStatus(EffectStatus.Skipped("ended", Instant.ofEpochMilli(5L))),
      InvitationDelivery.Failed
    )
