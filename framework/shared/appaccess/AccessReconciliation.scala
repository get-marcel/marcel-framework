package marcel.appaccess

import java.time.Instant

object AccessReconciliation:

  /** Resolves waiting applications under Open Sign-up or Invite-only. Returns no changes once the
    * decisions have been persisted and no applications are waiting.
    */
  def atBoot(people: => List[PersonAccess], entry: EntryPolicy, at: Instant): List[AccessChange] =
    if entry.mode == EntryMode.ApprovalRequired then Nil
    else
      // Only ApprovalRequired creates waiting applicants, so it was the mode.
      people
        .filter(_.standing == AccessStanding.AwaitingApproval)
        .map(Admission.reconcileEntryMode(_, EntryMode.ApprovalRequired, entry, at))
