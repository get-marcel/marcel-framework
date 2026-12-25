package marcel.entity

import marcel.codec.*
import marcel.core.*
import marcel.policy.*
import marcel.values.*

import java.time.Instant

/** Framework-owned app-local identity; email is a unique, mutable contact address.
  *
  * Apps never declare this entity in their own `Schema` — the framework injects it into
  * `RuntimeOptions.entities` at boot. App-defined `CommandHandler`s cannot emit events touching
  * `User` (the writer rejects them with `SystemEntityNotWritable`); only framework handlers that
  * set `override def system = true` can.
  *
  * **This row carries no secrets.** The password hash and the linked social identities live in the
  * JVM-only system entity `UserCredential`, so a `User` can cross to the browser as-is — inside an
  * app's `AuthContext`, in `/__marcel/auth/me`, in a `Viewer`, in query results — without
  * redaction.
  *
  * **Custom user data lives elsewhere.** Apps that need name/role/avatar/etc. declare their own
  * `UserProfile` entity with `userId: RefTo[User]` (1-1, `@uniqueKeys("userId")`).
  *
  * `isActive` lets the app soft-disable a user without deleting the row (e.g., banning). The login
  * handler should refuse `!isActive` users; auth middleware can still resolve the actor for audit,
  * but app handlers can gate behavior on `Users.find(actor).exists(_.isActive)`.
  */
@systemEntity
@uniqueKeys("email")
case class User(
    id: RefTo[User],
    createdAt: Instant,
    updatedAt: Instant,
    email: Email,
    isActive: Boolean,
    scopes: PermissionScopes
) extends Entity[User] derives MarcelCodec, MarcelEntity

object User extends MarcelEntityCompanion[User]

case class NewUser(
    email: Email,
    isActive: Boolean,
    scopes: PermissionScopes = PermissionScopes.empty
) derives MarcelCodec
