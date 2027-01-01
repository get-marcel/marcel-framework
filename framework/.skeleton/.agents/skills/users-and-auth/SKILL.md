---
name: "users-and-auth"
description: "App identity and access: use for authentication or sessions; membership, invitations, approval, or the framework People page; authenticated commands or current-user data; roles or `UserProfile`."
---

# Users and auth — using the built-in identity system

The framework ships a complete email+password identity layer so apps don't
have to invent one. You get:

- A `User` system entity (id, email, isActive, scopes). It carries no
  secret: the password hash and linked social identities live in a
  server-only `UserCredential` row the framework owns, so a `User` is safe to
  put in `AuthContext` or send to the browser as-is
- HTTP endpoints `/__marcel/auth/register`, `/__marcel/auth/login`, `/__marcel/auth/me`,
  `/__marcel/auth/change-password`, `/__marcel/auth/forgot-password`,
  `/__marcel/auth/reset-password`
- JWT-based sessions (HMAC-SHA256, 7-day TTL)
- HTTP middleware that resolves browser actors from the httpOnly `marcel-jwt` cookie and supports
  bearer credentials for non-browser clients
- Default Tyrian-free login + register pages at `/auth/login`, `/auth/register`, and
  forgot/reset-password pages at `/auth/forgot-password`, `/auth/reset-password`

Apps just **use** this. Read on for the patterns.

## `User` is a system entity — read-only from app handlers

<!-- compile-check -->
```scala
// Look up by ref (typically the actor):
def accountOf(userId: RefTo[User])(using db: Db): Option[User] = Users.find(userId)

// Look up by email, parsing user input first:
def accountByEmail(rawInput: String)(using db: Db): Option[User] =
  Email.parse(rawInput).toOption.flatMap(Users.findByEmail)

// Known-good literal (e.g. in a seed migration):
def seededAccount(using db: Db): Option[User] = Users.findByEmail(Email.unsafe("alice@x.com"))
```

`Email` is an opaque type around `String`. `Email.parse` validates, lowercases
and trims, and returns an `Either`; user input goes through it. `Email.unsafe`
applies the same validation but throws, so use it only for literals known good
at write time (tests, seed migrations). `User.email` is of type `Email`, not
`String`. Render with `user.email.value`
when you need the raw text (UI display, log lines, JSON serialization is
already handled by the framework codec).

App handlers **cannot** write to `User` directly. Apart from scope grants
through `ScopeGrant` (below), only framework system commands (registration,
password change and reset, first admin, social login) write `User`, and only
they write `UserCredential`. App code that tries
`EventDraft.createEntity[User](...)` or `user.update(...)` is rejected at
write-time with `SYSTEM_ENTITY_NOT_WRITABLE`.

If you need custom data per user (display name, avatar, role, etc.), declare
your own `UserProfile` entity (see "Custom user data" below).

## The authenticated handler receives the resolved `User` as the access proof

An authenticated command handler receives the proof produced by its access
rule. For `authenticated` / `sameUser` / `requireScope*` rules that proof is
the hydrated `User` row (non-optional — conventionally bound to `actor`). The
framework's HTTP middleware verifies the browser's httpOnly `marcel-jwt` cookie, or a supported
bearer credential from a non-browser client, resolves the user, and the access rule pre-verifies login BEFORE `handle` runs
— so the body never parses tokens and never deals with an `Option`. A
`REQUIRES_LOGIN` is emitted by the rule, not the handler. The refusal's
sentence is a `Copy` definition
(`val canOnlyEditOwnArticles = copy("You can only edit your own articles.")`):

<!-- compile-check -->
```scala
// jvm/Handlers.scala
object UpdateArticleHandler extends Handler(UpdateArticleCommand):
  def handle(args: UpdateArticleCommand, actor: User, ports: CommandPorts)(using db: Db) =
    db.articles.findOrReject(args.article.ref, "ARTICLE_NOT_FOUND").flatMap { article =>
      // Friendlier message only: the write rule still enforces NOT_OWNER.
      if article.authorId == actor.id then Right(List(EventDraft.updateEntity(args.article)))
      else Left(OperationError.Permission(FrameworkErrors.Forbidden, Copy.canOnlyEditOwnArticles))
    }
```

For per-user entities, prefer declaring ownership structurally instead of
hand-checking in every handler: `@ownedBy("ownerId")` on the entity (the
framework stamps the field from the actor on create — `New<E>` must not carry
it) + `WriteRule.ownedBy[<E>]` in `AppWritePolicy`. See the
`permissions-read-policy` skill.

The server stores the browser JWT in the httpOnly `marcel-jwt` cookie. The browser
sends it on same-origin HTTP requests and WebSocket upgrades. JavaScript reads
only the non-secret `localStorage["marcel-uid"]` hint that partitions its cache.
A valid credential identifies a person; current app membership determines
admission. `/__marcel/auth/me` remains available to HTTP clients.

Protected frontend pages declare `case Board(model: BoardPage.Model) extends
Page[BoardPage.Model], AuthedPage` in `js/App.scala`. The shell waits for the
first server-validated authorized view before rendering them. That view updates
visible rows, the admitted User and AuthContext together through HTTP or
WebSocket synchronization. The page receives `user: User` directly. Public
pages declare `extends Page[PageModel], PublicPage` and receive `viewer: Viewer`.
Forgetting the tier marker is a compile error.

An anonymous cache may paint historical public content while validation is
pending. Cached identity hints, viewers and rows never admit a protected page.
Page initialization, subscriptions and commands wait for the current validated
view. Admission loss closes protected pages and enters the native login flow
while preserving a valid credential for membership handling. A 401 clears the
session hint. App code uses the synchronized view rather than issuing its own
authentication refresh. See `frontend-tyrian`.

## Custom user data: app-declared `UserProfile`

When you need a name, role, avatar, theme preference, etc., declare a
`UserProfile` entity in the app's `Schema`. Link it to `User` via `userId:
RefTo[User]` with a uniqueness constraint so each User has exactly one profile,
and add `userProfiles: UserProfile` to `Schema`.

<!-- compile-check -->
```scala
// shared/Entities.scala
@uniqueKeys("userId")
case class UserProfile(
    id: RefTo[UserProfile],
    createdAt: Instant,
    updatedAt: Instant,
    userId: RefTo[User],
    name: String,
    isAdmin: Boolean,
    avatarUrl: Option[String]
) extends Entity[UserProfile] derives MarcelCodec, MarcelEntity:
  // Forward accessor required for every RefTo field. `User` is a system
  // entity — you never declare it in the Schema and never add a back-ref
  // to it; only this forward resolver on your own entity.
  def user(using db: Db): Option[User] = userId.resolve

object UserProfile extends MarcelEntityCompanion[UserProfile]

case class NewUserProfile(
    userId: RefTo[User],
    name: String,
    isAdmin: Boolean,
    avatarUrl: Option[String]
) derives MarcelCodec
```

**Why an `isAdmin` boolean instead of a role enum?** Frameworks shouldn't
opine on roles. If you want a richer model, use an enum field (`role: Role`
where `enum Role { case Admin, Editor, Viewer }`) — same pattern.

## Pattern: register → create profile

The framework's `RegisterUser` only creates the bare `User`. Custom data lands
through a follow-up app-declared command:

<!-- compile-check -->
```scala
// shared/Commands.scala
import marcel.effects.Clock

case class CreateMyProfileCommand(name: String) derives MarcelCodec

object CreateMyProfileCommand extends Authed[CreateMyProfileCommand]:
  def access = AccessRule.authenticated[Schema, CreateMyProfileCommand]
  def validate(args: CreateMyProfileCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: CreateMyProfileCommand, db: Db) = Nil

// shared/repositories/UserProfileRepository.scala
/** Root aggregate: UserProfile, one per user. */
object UserProfileRepository:
  def ofUser(userId: RefTo[User])(using db: Db): Option[UserProfile] =
    db.userProfiles.where(_.userId == userId).headOption

// jvm/Handlers.scala
object CreateMyProfileHandler extends Handler(CreateMyProfileCommand):
  def handle(args: CreateMyProfileCommand, actor: User, ports: CommandPorts)(using db: Db) =
    // Idempotent: if profile already exists, no-op.
    UserProfileRepository.ofUser(actor.id) match
      case Some(_) => Right(Nil)
      case None =>
        Right(List(
          UserProfile.create(NewUserProfile(
            userId = actor.id,
            name = args.name,
            isAdmin = false,
            avatarUrl = None
          )).draft
        ))
```

Most creates reject when the row exists. This one is an exception: the page
may repeat it to finish a registration, so a repeat succeeds and keeps the
existing profile, name included.

Frontend flow: POST `/__marcel/auth/register` → the server sets the httpOnly `marcel-jwt` cookie and the page
stores the non-secret user id hint → POST `/__marcel/commands/CreateMyProfileCommand` with the user's chosen display name. Two
round-trips, but each is well-typed and the user's email is already on the
returned User from /__marcel/auth/register.

## Login methods are OPERATOR config — never app code

Which sign-in methods the app offers (email/password, Google, GitHub) is
configuration of the running app: `MARCEL_ENABLED_LOGIN_METHODS`, a comma
list of `email`, `google` and `github`. Unset means email/password only.
Google and GitHub also need a login broker, a separate service that the Marcel
SDK does not include. The app reaches it through `MARCEL_BROKER_START_URL`,
`MARCEL_BROKER_ISSUER`, `MARCEL_BROKER_PUBLIC_KEY` and `MARCEL_APP_ID`: with
the start URL or the public key set, any of the four missing stops the boot.
Without a broker the app does not offer them, and an app that enables only
them falls back to email/password.

- For a new app, set AppContract `identity` to `public-only`, `logged-in`, or `mixed`.
  A `public-only` app needs no login method.
- Never hand-roll OAuth, add provider SDKs, or build social buttons. The
  framework serves the whole login surface (pages, routes, JWT, social
  buttons, forgot/reset password) from the chosen config.
- Password-reset and first-password links go out by email, which needs
  `MARCEL_PLATFORM_RESEND_API_KEY` and `MARCEL_PLATFORM_EMAIL_FROM` on the
  running app. `canResetPassword` in `GET /__marcel/auth/config` is false
  without them. Only the administrator link below needs no email.
- A shadowed `web/auth-login.html` must read `GET /__marcel/auth/config`, render ONLY
  the enabled methods, and show its `forgot-password` link only when
  `canResetPassword` is true. On a social-only app the password routes answer
  403 `METHOD_NOT_ENABLED` — don't build UI that calls them.
- Login codes (one-time-code / OTP sign-in) are not a framework login method,
  and an app cannot mint a session: build none, and tell the user it is not
  available.

## Who may join comes from the contract

The AppContract's `accessPolicy` decides who may join (`invite-only`,
`open-sign-up` or `approval-required`) and which roles the builder starts with
(`builderRoles`); see the `app-contract` skill. `marcel app scaffold` generates it
into `shared/ContractAccess.scala`, and `AppMain` receives it as a `given`, so
there is nothing to override. Change the contract, never the generated file.

- `open-sign-up` opens `POST /__marcel/auth/register`. `invite-only` and
  `approval-required` keep it closed (403 `REGISTRATION_CLOSED`).
- Admission belongs to the framework. Do not build an app entity, allowlist,
  invitation table or custom rule that decides who may use the app at all:
  declare the entry mode and roles in `accessPolicy`. Business rules about what
  a signed-in person may do (who closes a round, who approves an expense) stay
  app rules.
- `approval-required` is the framework's waiting and decision flow, not
  `open-sign-up` plus a custom role or flag. The person who applied sees only
  the framework's waiting page (`/auth/access-status`, see "Access to the app
  is the framework's too" below) until someone decides on the People page.
  Never mirror membership in an entity.
- A command that lets one role grant a business role (`ScopeGrant`) is a
  business workflow over people the framework already admitted. Keep it, and
  keep every business rule applying to the builder.
- Roles are optional. An invitation or approval may carry none, and a person
  with no role is an ordinary user of the app.

After a framework upgrade, if the app fails to compile on
`allowPublicRegistration`, `firstAdminScopes` or a missing `DeclaredAccess`
given, or `marcel app scaffold` rejects its contract for lacking an
`accessPolicy`, follow `UPGRADING-ACCESS-POLICY.md` beside this skill.

After a framework upgrade, if accounts from before app access need membership
to retain access, follow `UPGRADING-LEGACY-MEMBERSHIP.md` beside this skill.

## Bootstrapping the first user

An app needs its builder inside it: the person who asks for it and decides how
it works. One bootstrap call does that without app code: the builder's email
receives an Active membership, the contract's `builderRoles` and `marcel:admin`.

> **NEVER ask the user for a login email/password in conversation, and NEVER
> seed or hardcode an admin "to have it ready".** Collecting credentials
> conversationally, or guessing a value to seed, is wrong. This is enforced at
> compile time, not just by convention: `Password.hash("literal")` is a COMPILE
> ERROR (see "Don't do this" below).

### Default: the bootstrap call (no app code)

A platform that hosts the app may make this call for the builder; its
instructions say so. Otherwise the user makes it once, from their own
terminal, before sharing the app's address and before the builder registers
with a password in the app.

⚠️ On an `open-sign-up` app anyone can register the builder's email without
proving it is theirs, so the call never makes an existing password-only
account administrator. It answers `NO_LOGIN_METHOD`, even after a password
reset. Use a different email.

Give them the steps:

1. Start the app with `MARCEL_BOOTSTRAP_TOKEN` set to a long random value
   (`openssl rand -hex 32`), kept as secret as a password. Without a token the
   app refuses every bootstrap.
2. Ask for the link where the builder chooses their own password:

```bash
curl -X POST https://my-app.example.com/__marcel/auth/administrator-link \
  -H 'Content-Type: application/json' \
  -d '{"token":"<token>","email":"<email>"}'
```

3. Open the `link` of the answer, which works once, for an hour, and choose the
   password. The same call gives another link until the builder can sign in.
4. Remove the variable and restart.

The answer's `administrator` is `awaiting_password` with that link; `added` when
the builder already enters with Google or GitHub; `not_needed` when the app has
no sign-in, or its administrator can enter or left the app. No email service is
needed.

An app without email sign-in answers `METHOD_NOT_ENABLED`. Make the same call
to `/__marcel/auth/bootstrap` instead: the builder's first Google or GitHub
sign-in adopts the pre-authorized account.

The grant runs once: another email gets `ALREADY_BOOTSTRAPPED` while the
builder has yet to choose a password, and nobody is granted again, even if the
builder later removes themselves. `GET /__marcel/auth/bootstrap-status`
says whether it is still needed.

**Which scopes get granted** — the contract's `builderRoles` plus
`marcel:admin`, in every entry mode. A contract with no business roles is
valid: the builder then holds only `marcel:admin`. See "Open sign-up + a
privileged owner" below.

**Do NOT write a seed migration just to get an admin in.** The bootstrap call
needs zero app code.

### Open sign-up + a privileged owner

For "anyone can sign up, but there's one privileged owner" (e.g. a bolão:
participants register freely, the organizer manages rounds), declare
`open-sign-up` entry and put the organizer role in `builderRoles`. The bootstrap
grants it even after participants have already registered.

This is find-or-create: if the builder already signed in with Google or GitHub
as an ordinary participant, that account gets the builder roles; if the email
is new, the framework creates the account. An email registered with only a
password is refused, as above.

### Headless / CI: a seed migration

When nobody can make the bootstrap call, create the account and admission in one boot-time
migration using the existing typed constructors. A working account needs a
`User` with `isActive = true` and an `AppMembership` with `email = None`,
`userId = Some(user.id)`, and `status = MembershipStatus.Active`. Roles live
in `User.scopes`, not on an Active membership.

Match credentials to the enabled login methods. Email/password login needs a
`UserCredential` with a password hash. A provider-only account starts as a
shell with no credential row; the first verified provider sign-in for its
email adopts that User. A password-only account cannot be adopted through
Google/GitHub and returns `ACCOUNT_EXISTS`.

For email/password apps, declare `bootstrapAdminPassword` in `AppSecrets`
and bind it (`secrets` skill). Keep the migration in `jvm/`, since credentials
and hashing are server-only. `Password.hash` requires a non-constant secret
value, and its random salt is safe here because the hash is persisted once.

<!-- compile-check -->
```scala
import marcel.appaccess.{AppMembership, MembershipStatus, NewAppMembership}
import marcel.auth.{NewUserCredential, UserCredential}

object SeedAdminUser extends Migration[Schema]:
  val date = LocalDate.of(2026, 10, 21)
  val slug = "seed_admin_user"
  override def run(using
      db: TypedDb[Schema],
      clock: marcel.effects.Clock,
      random: marcel.effects.Random,
      cap: marcel.effects.ReadEffect
  ): List[EventDraft] =
    val plain = AppSecrets.bootstrapAdminPassword.value.fold(
      error => throw new IllegalStateException(error.toString),
      identity
    )
    val admin = User.create(NewUser(
      email = Email.unsafe("admin@example.com"), isActive = true
    ))
    val membership = AppMembership.create(NewAppMembership(
      email = None, status = MembershipStatus.Active, userId = Some(admin.entity.id)
    ))
    val credential = UserCredential.create(NewUserCredential(
      userId = admin.entity.id,
      hashedPassword = Some(marcel.auth.Password.hash(plain))
    ))
    List(admin.draft, membership.draft, credential.draft)
```

This account has no privileged scopes. Grant only the scopes the request
requires. For a privileged provider-only account, omit the credential and
grant against the created User preview in the same batch. The following
example deliberately grants the framework administration scope; add any
required app roles explicitly with `scopeGrant.grant(admin.entity, AppScope.YourRole)`.
A database lookup reads pre-migration state and cannot find a User that this
batch has not committed yet.

<!-- compile-check -->
```scala
import marcel.appaccess.{AppMembership, MembershipStatus, NewAppMembership}

object SeedProviderAdmin extends Migration[Schema]:
  val date = LocalDate.of(2026, 10, 21)
  val slug = "seed_provider_admin"
  override def run(using
      db: TypedDb[Schema],
      clock: marcel.effects.Clock,
      random: marcel.effects.Random,
      cap: marcel.effects.ReadEffect
  ): List[EventDraft] =
    val admin = User.create(NewUser(
      email = Email.unsafe("provider-admin@example.com"), isActive = true
    ))
    val membership = AppMembership.create(NewAppMembership(
      email = None, status = MembershipStatus.Active, userId = Some(admin.entity.id)
    ))
    val grant = scopeGrant.grantScopes(admin.entity, Set(PermissionScope.MarcelAdmin))
      .fold(error => throw new IllegalStateException(error.toString), identity)
    List(admin.draft, membership.draft, grant)
```

Emit the User before rows that reference it. Its preview ID resolves across
membership, credentials, scope grants and app-domain references in the same
batch. The writer rejects invalid identities, missing references, duplicate
memberships and reassignment of linked identities. All events and the migration
marker commit together.

Migrations run once per name through their framework marker. Subsequent
boots skip them, even after someone is Removed or Blocked. A seed creates
new accounts; an existing email fails uniqueness rather than silently
changing or restoring its account. Never use a retry to upsert admission.

For an already shipped incomplete seed, keep that migration unchanged and
write a NEW repair migration. Target the known app-local `RefTo[User]` and
membership/application IDs from the applied seed or persisted state. Email
is mutable and is not a durable repair key. Read those IDs with `db.view`,
fail if a required row is absent, and explicitly create or update the desired
membership and credentials. Preserve pre-existing credentials unless the
request authorizes replacing them. Any restoration or role change, including
`marcel:admin`, must be explicit. Membership determines admission when present;
application history determines standing only without a membership.

These are trusted framework-authority writes. Ordinary app commands cannot
write admission rows, and a migration cannot schedule admission writes or
change the framework-owned `BuilderBootstrap`. A User may legitimately have
no membership, for example after decline or block.

Runtime grants/revokes are capability-gated commands: extend
`ScopeGrantingHandler`, declare the exact `grantable` budget, mint drafts via
the `ScopeGrant` passed to `handleGrant`, and declare
`.userScopesGrantedBy(...)` on the write policy (the writer re-checks the
grantor inside the lock). Never write `user.update(_.copy(scopes = ...))` —
every `User` field update from app code is rejected.

The canonical granting command — a "promote to accountant" command is
structurally unable to grant anything else (`SCOPE_BUDGET_EXCEEDED`):

`AppWritePolicy` ends with
`.userScopesGrantedBy(AccessRule.requireScope(AppScope.ManageMembers))`,
`shared/Copy.scala` declares
`val couldNotFindPerson = copy("We could not find that person.")`, and:

<!-- compile-check -->
```scala
import AppAccess.AppScope
import marcel.effects.Clock

case class PromoteToAccountantCommand(userId: RefTo[User]) derives MarcelCodec

object PromoteToAccountantCommand extends Authed[PromoteToAccountantCommand]:
  def access = AccessRule.requireScope(AppScope.ManageMembers) // fail-fast, good error message
  def validate(args: PromoteToAccountantCommand, db: Db, clock: Clock) = Nil
  def optimisticHint(args: PromoteToAccountantCommand, db: Db) = Nil

object PromoteToAccountantHandler
    extends ScopeGrantingHandler[Schema, AuthContext, CommandPorts, PromoteToAccountantCommand, User](
      PromoteToAccountantCommand
    ):
  val grantable = Set(AppScope.Accountant.permission) // can NEVER grant anything else

  def handleGrant(args: PromoteToAccountantCommand, actor: User, ports: CommandPorts, scopes: ScopeGrant)(
      using db: Db
  ) =
    db.view[User].find(args.userId) match
      case None => Left(OperationError.Field("userId", "USER_NOT_FOUND", Copy.couldNotFindPerson))
      case Some(target) => scopes.grant(target, AppScope.Accountant).map(List(_))
```

Grants are native `UserScopesGranted/Revoked` events carrying the delta; the
writer validates registry membership (`UNKNOWN_SCOPE`) and the grant rule on
every append. Event/job handlers and scheduled drafts can never grant scopes
(no grantor to judge) — grants happen synchronously in the gated command,
period.

**Orphaned scopes** (a user still holds a scope whose enum case was deleted):
they are inert — no `requireScope` can reference a case that no longer exists
— and boot logs a WARN listing them. They are also unrevokable from handlers:
without the enum case you cannot name the scope, and the writer rejects
out-of-registry values (`UNKNOWN_SCOPE`). To actually clean one up, re-add the
enum case temporarily, ship a revoke migration (`scopeGrant.revoke(...)` runs
on the system path), then delete the case again — or just leave the orphan,
it does nothing.

## Default login UI

The framework serves bare login + register pages at `/auth/login` and
`/auth/register`. App pages link to them with `Link(NativePage.Login)` and
`Link(NativePage.Register)` (the
[Framework pages](../frontend-tyrian/references/navigation.md#framework-pages) recipe).
Apps can shadow either with their own page by writing
`web/auth-login.html` (resp. `web/auth-register.html`) in the app's webDir —
the route checks the app's webDir first, then falls back to the bundled
classpath resource. The forgot- and reset-password pages shadow the same way
(`web/auth-forgot-password.html`, `web/auth-reset-password.html`); prefer the
bundled pages unless the app's look demands otherwise.

Shadowed pages run under the app's Content-Security-Policy
(`script-src 'self'`), so inline `<script>` blocks DO NOT execute. Put the
page's JS in `web/auth-login.js` (resp. `web/auth-register.js`) and reference
it with `<script src="../__marcel/auth/login.js"></script>` — the framework serves
`/__marcel/auth/login.js` / `/__marcel/auth/register.js` (and the forgot/reset equivalents) with
the same webDir-first shadowing.

After a framework upgrade, if the app has a `web/auth-*.html` or
`web/auth-*.js` file, follow `UPGRADING-AUTH-PATHS.md` beside this skill.

The bundled pages POST to `../__marcel/auth/login` / `../__marcel/auth/register` (relative URL, so it
works under `/apps/<uuid>/...` proxying). The server sets the JWT as an
httpOnly `marcel-jwt` cookie (unreadable by JS, never in a URL); the page only
stores the non-secret user id as `localStorage["marcel-uid"]` (a session hint)
and opens the page sign-in returns to (see below). The browser then sends the cookie
automatically on every subsequent fetch + WS upgrade — the shell never handles
the raw token.

**Password reset is the framework's too.** An app has no reset command, token
entity, email or effect handler to write.

- `POST /__marcel/auth/forgot-password` answers `202` whether or not the email has an
  account, `429` when one client asks too often, and `403 METHOD_NOT_ENABLED`
  when the link cannot be offered. For a known email it sends a single-use
  link, valid 1 hour, to `/auth/reset-password`. The email comes from
  `<app name> <platform address>`, in the app's default language, with fixed
  wording.
- `POST /__marcel/auth/reset-password` sets the new password and answers `200`, signing the
  user in (same body and cookie as login). A bad, expired or spent link
  answers `400` (`RESET_LINK_INVALID`, `RESET_LINK_EXPIRED`,
  `RESET_LINK_USED`); a password under 8 characters, `422 PASSWORD_TOO_SHORT`.
- `GET /__marcel/auth/config` returns `canResetPassword: true` when email login is on,
  the platform can send email and the app's public URL is known. The bundled
  login page shows its "forgot password" link only then. Production meets
  these; local dev usually does not, so expect no link in a local preview.

A shadowed `web/auth-reset-password.html` reads `token` from the `#token=` URL
fragment and removes it from the address bar. It POSTs `{token, newPassword}`
to `../__marcel/auth/reset-password`, treats `200` as signed in (like login), and handles the
three `RESET_LINK_*` codes and `PASSWORD_TOO_SHORT`. A shadowed forgot page
POSTs `{email}` to `../__marcel/auth/forgot-password`.

The system commands `MarcelRequestPasswordReset` and `MarcelResetPassword` are
framework-reserved: boot refuses an app command with either name.
`tracked-effect` covers the reserved effect type names.

**Access to the app is the framework's too.** A person invited by email opens
the link at `/auth/accept-invitation` (token in the `#token=` fragment, posted
as `{token, newPassword}`), which sets their first password, admits them with
the invited roles and signs them in. A signed-in person who may not act yet
(waiting for approval, declined, blocked, removed) is anonymous to the app and
lands on `/auth/access-status`, which polls `GET /__marcel/auth/membership` and offers
`POST /__marcel/auth/request-access` when the entry mode allows it. Apps write none of
these pages; shadow them like the others (`web/auth-accept-invitation.html`,
`web/auth-access-status.html`) only when the look demands it.

Sign-in returns to the page that required it. When a protected page or an
expired session sends someone to `/auth/login`, the framework carries that page
through sign-in, registration, social login and approval, and opens it once
they may act. After an explicit sign-out, the next sign-in opens the app root.

The framework owns the People screen and its management workflow. It lists
everyone with their standing, roles, invitation delivery and history, and
offers only the actions the signed-in person's declared authority allows
(invite, send again, approve, decline, block, unblock, change roles, remove,
restore with the roles shown for confirmation). A person without people
authority gets a refusal, so the screen is safe to offer from anywhere.

When app UI opens People, follow the
[Framework pages](../frontend-tyrian/references/navigation.md#framework-pages) recipe. Shadow
its appearance with `web/auth-people.html` only when the look demands it.

After a framework upgrade, if the app has a `web/auth-people.js` file, follow
`UPGRADING-PEOPLE-ROLE-LABELS.md` beside this skill.

## Logout — REQUIRED in every authed app

If a user can log in, they MUST be able to log out. An authed app with no
visible way to sign out is a broken app — treat a missing logout control as a
bug, the same as a missing save button. Add it whenever the app has any
`AuthedPage` (or a logged-in `Viewer.LoggedIn` on a public page).

You do NOT hand-roll the teardown (POSTing `__marcel/auth/logout` to clear the cookie,
dropping the `marcel-uid` hint, wiping caches, redirecting). Emit
`PageEffect.Logout` and the shell does the canonical sequence — including the
server round-trip that expires the httpOnly cookie. One line:

<!-- compile-check-skip: Msg, update and view members of an app page object -->
```scala
// page enum:
enum Msg:
  case Logout
  // ...

// update:
case Msg.Logout => (m, PageEffect.Logout)

// view — shape is YOUR choice, the framework imposes no chrome. The LABEL is a
// definition (`val signOut = copy("Sign out")` in shared/Copy.scala), like every
// other word the user reads:
Button(variant = ButtonVariant.Ghost, size = ButtonSize.Sm, onClick = Some(Msg.Logout))(
  text(t(Copy.signOut))
)
```

**The framework deliberately ships NO default logout button** — where it lives
is a layout decision only the app can make (top bar, sidebar, account dropdown,
a plain link in a footer). Put it wherever the app's chrome naturally carries
account actions, usually next to the signed-in user's name/email. If the page
already shows "Signed in as …", the logout control belongs right there.

## Sending email (welcome, receipt, notification, …)

Every email send in Marcel is **async** — `EmailSender` lives in the
worker view (`Ports`), not in the command view (`CommandPorts`).
Calling `ports.emailSender.send_!(...)` inside a command handler does not
compile; the agent's nudge to do it the right way.

The right way for any user-touching email:

1. Declare a case class extending `EffectRequested[EmailError]` (e.g.
   `WelcomeEmailRequested(to: Email, displayName: NonEmptyString)` or
   `OrderReceiptEmailRequested(to: Email, orderNumber: NonEmptyString,
   total: MoneyCents["USD"])`): every fact the message renders rides in the
   payload, so a later edit cannot rewrite what the user was told.
2. Emit it from the command handler alongside the other event drafts.
3. Implement a captured/materialized effect handler in `jvm/effects/` that calls
   `ports.emailSender.send_!(...)` and returns its
   `Either[PortFailure[EmailError], _]` as is. The body is a ScalaTags `Frag` built
   in `execute` (`EmailLayout(locale, title)(content*)`), never an HTML string,
   and never stored in the prepared payload: the log holds typed inputs, and
   the body is built from them at send time.
4. Register the handler in `AppMain.effectHandlers`.

See the `tracked-effect` skill for the full pattern; `email-sender`
documents the port itself. There is no "user is staring at the screen"
carve-out: the user is reading their email client, not the HTTP response.

## Don't do this

- **Don't add `name`, `role`, `avatar`, etc. to `User`.** It's intentionally
  minimal so OAuth providers / SSO can slot in later without churning
  every app's projection.
- **Don't read or write `User` from app handlers without going through `Users`
  / the built-in commands.** Direct emit is rejected; direct read is fragile
  (system entities aren't in `db.<label>`).
- **Don't accept the `actor` field in `CommandRequest` body** — it's gone.
  The middleware is the only source of truth, which is what prevents
  spoofing.
- **Don't store the JWT secret in app code.** The host sets it in
  `MARCEL_AUTH_SECRET`; app code never reads it.
- **Don't roll your own bcrypt or JWT.** Use `marcel.auth.Password.hash` /
  `marcel.auth.JwtCodec.sign` if you genuinely need them inside an app
  handler (rare — usually the route layer handles all crypto).
- **Don't try to hardcode a password.** `Password.hash("literal")` is a
  COMPILE ERROR — `hash` is an `inline` macro that rejects a compile-time
  string constant. There is no seed/dev/demo exception: use `AppSecrets` for
  a real secret, or the bootstrap call (`builderRoles` above)
  for a first admin. The check is a tripwire against the obvious mistake, not
  full dataflow analysis (`val p = "literal"; Password.hash(p)` still
  compiles) — don't defeat it with an indirection either; if a credential is
  tempting you to route around the check, it doesn't belong in app code.
