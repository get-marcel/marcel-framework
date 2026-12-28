package marcel.appaccess

import marcel.entity.MarcelEntity
import marcel.read.{RowLookup, decodeInstance}

private[marcel] enum MembershipKey:
  case AwaitingApproval

private[marcel] object MembershipKey:
  val lookup: RowLookup[MembershipKey] =
    val membership = MarcelEntity.of[AppMembership]
    RowLookup(
      membership.name,
      row => decodeInstance(row)(using membership.decoder).toOption.map(keysOf)
    ) { case AwaitingApproval => List("awaitingApproval") }

  private def keysOf(membership: AppMembership): Set[MembershipKey] = membership.status match
    case _: MembershipStatus.AwaitingApproval => Set(AwaitingApproval)
    case _: MembershipStatus.Invited | MembershipStatus.Active | _: MembershipStatus.Removed =>
      Set.empty
