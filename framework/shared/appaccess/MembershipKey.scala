package marcel.appaccess

import marcel.read.RowLookup

private[marcel] enum MembershipKey:
  case AwaitingApproval

private[marcel] object MembershipKey:
  val lookup: RowLookup[MembershipKey] =
    RowLookup[AppMembership, MembershipKey](keysOf) { case AwaitingApproval =>
      List("awaitingApproval")
    }

  private def keysOf(membership: AppMembership): Set[MembershipKey] = membership.status match
    case _: MembershipStatus.AwaitingApproval => Set(AwaitingApproval)
    case _: MembershipStatus.Invited | MembershipStatus.Active | _: MembershipStatus.Removed =>
      Set.empty
