---
status: accepted
---

# Framework-owned app access

App admission and membership are framework concepts. Generated apps declare
roles and entry policy, while the framework owns the membership lifecycle and
enforces it before an app user reaches authenticated app behavior. This avoids
parallel access models in generated code and gives Studio one vocabulary for
planning and explaining access.

Amended on 2026-10-15 for FEL-129 and on 2026-10-21 for the trusted
migration authority in FEL-257. The visual
companion is [`docs/app-access-model.html`](../app-access-model.html).

## Decision

### Membership and roles

The membership lifecycle distinguishes **Invited**, **Awaiting approval**,
**Active**, and **Removed**. These are domain terms, not a decision about the
internal persisted representation. Apart from the invitation roles described
below, membership holds admission state only. Awaiting approval describes an
unresolved access application. A person awaiting approval sees only a
waiting-for-approval screen, which polls its own status to learn the decision.
A caller whose membership is not Active is anonymous to the app: there is no
actor, and the only app operations available are declared public operations.
The framework's admission and authentication endpoints stay available to that
caller, including membership status, invitation acceptance, password setup,
and sign-in. Self-service entry, meaning Open sign-up and applying, depends on
the person's existing state in that app. An Invited person is directed to the
invitation. A Blocked or Removed person is refused, so restoring a Removed
person requires an explicit people operation. A Declined or never-admitted
person proceeds.

Roles stay in `User.scopes`, with one exception: an invitation records its
roles on the membership until acceptance applies them to `User.scopes`,
because an invitee may have no User before accepting. A restored invitee who
never accepted is the same case. There is no other role store and no role
snapshot on the membership. Scopes count only while the membership is Active.
`User.isActive` still gates login as on main; the membership gate is added to
it, not a replacement.

An invited person remains Invited until accepting the invitation, even if the
person has never logged in. Acceptance makes the membership Active. Decline
and block are access-application outcomes rather than additional membership
states.

App user identity and membership are local to one app. An app user has no
identity relationship with a user in another app, even when both use the same
email address. Within an app, a registered person's User ID owns membership,
roles, and application history. Changing the User's email preserves that
identity, and another account taking the old address inherits none of it.
An invitation for a person without an account keeps the normalized email until
account creation links the invitation to the new User in the same event batch.
An invitation for an existing account links its User immediately. Linked
memberships read the current contact address from User and cannot be reassigned.
The framework trims and lower-cases addresses but does not fold plus-tags or
dots. The emailed link proves control of the invited address, while its stable
membership ID determines which account accepts it. Acceptance also requires the
issued recipient to remain the membership's current contact address. An address
change preserves the invitation but requires a resend before a link can admit
that account; an old mailbox's proof cannot reset the account's password.

Framework 48 changes the persisted membership and application identity format.
Old event payloads remain decodable, but existing email-keyed memberships and
application records require an explicit conversion to User references before
the app upgrades. Boot and replay verification name records needing conversion.
Replay never silently adopts accounts by matching historical email addresses.

### Entry modes

Named entry modes replace `allowPublicRegistration`. Every app chooses
**Invite-only**, **Open sign-up**, or **Approval-required sign-up**. Anonymous
public operations remain a separate declaration because permission to call a
public operation does not create app membership.

Changing the entry mode does not requalify existing app users. Active
memberships keep their access. A change to Open sign-up leaves pending
invitations with the roles they recorded.

Changing from Approval-required sign-up to Open sign-up admits everyone still
awaiting approval. They receive the same access that a new user receives under
Open sign-up.

Changing from Approval-required sign-up to Invite-only declines every waiting
application. The application history records each decline.

The framework records each entry-mode reconciliation once as events. Replay
applies those events and never repeats the reconciliation, so nobody is
admitted twice.

### Authority

Apps have no default role. The Studio user defines whether members of each role
may invite people and, separately, which roles they may assign. Invitation
authority may permit an invitation without any role. App-defined commands for
granting roles remain available for business workflows. They operate within
the framework's membership model rather than creating another admission gate.
For Approval-required sign-up, the original prompt also determines who may
decide an application. Studio asks when that authority is missing or unclear.
When the contract declares no role with approval authority, holders of
`marcel:admin` may approve, decline, and block applications. That fallback
covers those decisions only. Invitation, role-assignment, and people-management
authority, which includes restore and unblock, exist only where the contract
declares them. An app with no people-management authority cannot unblock
inside the app, so the builder role must be given that authority.

The entry policy declares the initial roles: the roles it grants on admission
through approval or Open sign-up, taken from the original prompt. Admission
grants them even when they exceed the approver's own role-assignment authority,
because the policy chose them. If the prompt does not specify initial roles,
admission grants no role. `marcel:admin` is never an initial role; builder
bootstrap is the one place it is seeded.

Declining a request ends that application without granting access. The person
sees the declined result and may apply again. Blocking a person ends the
application and bars another application and Open sign-up until someone with
people-management authority unblocks the person. The append-only history
retains each application and decision.

### People management

The framework provides commands to invite a person, resend an invitation,
approve, decline, block, unblock, change roles, remove, restore, and list
people. Generated apps include a people interface for these operations. Each
person-management action stays within the actor's declared authority. An actor
cannot manage a person who holds a role outside the actor's role-assignment
authority, though the original prompt may grant broader management authority
explicitly.

Only an actor with invitation authority may invite people. An invitation
records its roles when it is created, and acceptance grants exactly those
roles. A recorded role that the app no longer declares is dropped, so the
person may be admitted with no role. An authorized invitation grants access
when the person accepts it, without a separate approval step. The invitation
stays until accepted or removed; only its emailed link expires.

The invitation operation refuses an email whose person in that app is Active,
Removed, Invited, Awaiting approval, or blocked. Each refusal names the
operation to use instead: change roles for an Active person, restore for a
Removed one, resend for an Invited one, a decision on the open application for
one Awaiting approval, and unblock for a blocked one. It accepts an email whose
person was declined or never admitted. An invitation is never an implicit role
change, restoration, resend, or application decision. A person with the same
email in another app has no bearing on these checks.

Removal leaves the person's scopes on the User. The framework rejects the
person's fresh protected requests. Membership changes join read-policy
invalidation for live connections. When a membership stops being Active,
protected WebSocket delivery stops, new protected subscriptions are rejected,
and the client clears protected state. Jobs and effects acting as the removed
person stop. An invitation email that was already committed still goes out.
Removing an invited person invalidates the invitation's acceptance proof.

Restore is an act of an actor with people-management authority on a Removed
person, including an invited person who never accepted. The people interface
shows the person's existing roles and requires confirmation of the roles to
grant. Restoration never reapplies those roles implicitly. It results in
Active, except for an invitee who never accepted: that person returns to
Invited with the proof counter advanced and a fresh emailed link, the link sent
before removal stays invalid, and the confirmed roles stay on the membership
until acceptance.

### Email proof

Acceptance requires proof of control of the invited email address. The person
proves control through the emailed invitation link or a verified provider
identity with the same email address. In email/password apps, the invitee sets
a first password on the accept-invitation page, which posts the link's token
and the password in one request. That request creates the User and credential
and makes the membership Active, so there is no separate reset step. In apps
without password login the same request admits the person with no credential,
and the first provider sign-in adopts the User. Reset eligibility follows
membership state, not `User.isActive` (FEL-188). The forgotten-password
request answers 202 for every address, so it does not reveal who has access.
A reset applies to a person who already has a User and credential. An Invited person whose link
expired or was used up recovers through Resend.

A person who is signed in but cannot act yet reads their own standing and, when
the entry policy allows it, requests access again through two routes the
framework serves to a verified session that is not admitted. A request under
Approval-required sign-up needs evidence that the email is the person's own.
The only evidence today is a linked provider identity, since password
registration never verifies the address, so it stays closed in that mode and
a password holder enters through an invitation.

One mechanism proves control of an email address for both flows: a token
carrying `HMAC(key, purpose ‖ subject id ‖ marker ‖ expiry)`. The key derives
from `authSecret` under a label per purpose, and the purpose is part of the
signed input, so an invitation link can never be replayed as a reset link or
the reverse. The expiry has whole-second precision. Each flow supplies its own
marker and lifetime:

| Flow           | Subject       | Marker                            | Lifetime                    |
| -------------- | ------------- | --------------------------------- | --------------------------- |
| Invitation     | Membership id | The membership's link counter     | Seven days after `issuedAt` |
| Password reset | User id       | The User's current password hash  | One hour                    |

The Invited status stores the counter and `issuedAt`, the time of the event
that advanced it. Resend, removal, and restore advance both, which supersedes
the earlier link. Setting the first password through the link uses it up in the
same way, and setting a password supersedes a reset link. An invitation
token is never stored or client-visible, so a retried delivery after a crash
re-derives the same token. A reset token is minted when the request is
accepted, and the persisted `MarcelPasswordResetEmailRequested` effect carries
the full link, fragment included, because that effect is what the handler
emails; only the command arguments redact it. Each flow checks the authentic claim against current state in its
own order and reports its own typed failure: an invitation link is Invalid,
NoLongerInvited, Superseded or Expired, and a reset link is Invalid, Expired or
Used.

The token travels in the URL fragment, and the page sends it in a POST body.
It never appears in a URL path or query.

### Authentication email

The framework owns authentication email. The app process sends it through the
existing `EmailSender` integration, with separate delivery budgets for
anonymous-triggered and authorized mail and per-recipient limits. Generated app
code does not send these messages.

An invitation remains valid when its email fails to send. The people interface
shows the delivery failure and offers the resend operation.

### Builder

Every new app starts with the builder inside it. At creation, Studio runs the
existing bootstrap channel through the controller to the app with the builder's
Studio email. It creates the User, an Active membership, the reserved
`marcel:admin` permission, and the builder roles declared in the app contract.
This membership is removable. The app creation prompt is the primary source for
the builder's app-defined roles. If the prompt does not say, Studio asks. If
Studio cannot obtain an answer, it declares the greatest access expressible by
the declared roles. Builder roles do not bypass business rules. This bootstrap
replaces `firstAdminScopes`, the claim banner, and the first-user claim flow.

The bootstrap never grants anything to an existing account that has only a
password. Password registration does not prove the email, so a stranger may
have registered the builder's address first. Neither that account's password
nor a password reset is accepted as proof: sessions already issued stay valid
after a reset, so the stranger would keep an administrator session. The builder
uses a different email. An active account linked to Google or GitHub, or one
with no credential, is granted when an enabled login method can reach it.

Studio infers the entry mode from the original prompt in almost all cases and
includes it in the proposed contract. It asks the Studio user only when the
prompt leaves the choice unclear.

### Trusted migrations

Boot-time migrations may directly create, update or delete AppMembership and
AccessApplication using the existing typed events, together with User,
credentials and explicit scope changes. These are privileged operations and
do not execute ordinary people-command authorization or last-manager policy.
The shared writer still rejects invalid identities, missing references,
non-unique records and reassignment of linked identities atomically.
Membership determines admission when present; application history determines
standing only without a membership. BuilderBootstrap remains framework-owned,
and admission writes cannot be scheduled.

A new account seed creates a User and an Active membership linked by User ID,
plus credentials appropriate to the login method. Its migration marker makes
later boots skip it even after removal or block. Repairing an applied seed
requires a new migration targeting existing IDs. Email is mutable and is not
a durable repair key. This introduces no provisioning helper API.

### Existing apps

Framework 94.0.0 removes automatic membership adoption at startup. A User
without a membership needs an explicit admission transition or a trusted
migration that grants admission by User ID. A direct upgrade from a release
before app access needs an explicit migration if existing accounts still
need membership. Valid memberships in the log retain their effect. Legacy
email-keyed records still need the User reference conversion described above.

Boot reconciles waiting applications when the entry mode changes. It records
the resulting membership and application changes as events.

## Rationale

Admission is a security boundary shared by every generated app. If an app
invented an entity or custom gate for admission, framework authentication and
app state could disagree about whether a person may enter. Role-only gating has
the same flaw for approval flows because it cannot represent a person who has
authenticated but must see only the waiting screen. One framework-owned
membership lifecycle keeps admission consistent across HTTP entry, live
updates, generated interfaces, and Studio changes.

Keeping roles in `User.scopes` leaves one role store. Removal and restoration
change admission without copying roles, so no snapshot can disagree with the
User. Invitation roles are the one exception because an invitee may have no
User to hold them; acceptance moves them to the User.

Refusing an invitation for a person Awaiting approval keeps one open admission
path per person. A later decision may relax that refusal.

Deriving the invitation proof from persisted ids keeps it out of the event log,
effect records, and client-visible state; the reset link is the exception and
lives in its effect record until the link's one-hour lifetime or the next
password change ends it. Binding the reset token to the
current password hash makes it single-use without stored state. The URL
fragment keeps the token out of server logs and request URLs.

## Deferred scope

This decision does not define tenancy, shareable links, or how app data refers
to people whose membership has not become Active. A general Studio path that
diagnoses access problems instead of changing generated app code also remains
future work.

Dedicated Studio controls for direct people management remain a separate
later story. Trusted migrations use the existing typed event constructors.

Session management beyond that live-connection invalidation, including session
invalidation after a password reset, belongs to separate session security
work. Brokering authentication email through App Supervision is a later
hardening.
