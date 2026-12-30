package marcel.entity

import marcel.core.*
import marcel.policy.*
import marcel.read.*
import marcel.values.*

/** Framework helper for reading the system `User` entity from any handler / page. The User entity
  * is injected into every app's projection but lives outside the app's `Schema`, so the structural
  * `db.users` accessor on `TypedDb[Schema]` doesn't typecheck — apps reach for `Users` instead.
  *
  * Read-only by design: app handlers MUST NOT write `User`. To create or rotate users, call the
  * built-in `RegisterUser` / `ChangePassword` commands (route layer in `framework/jvm/auth/`).
  */
object Users:
  def find(ref: RefTo[User])(using db: TypedDb[?]): Option[User] =
    db.view[User].find(ref)

  def findByEmail(email: Email)(using db: TypedDb[?]): Option[User] =
    db.view[User].where(_.email == email).headOption

  /** How many `User` rows the projection holds. Drives the first-admin bootstrap gate
    * (`needsFirstAdmin` is `0`) and the `BootstrapFirstAdmin` command's zero-user guard.
    */
  def count(using db: TypedDb[?]): Int =
    db.view[User].count

  def isEmpty(using db: TypedDb[?]): Boolean =
    count == 0

  /** True when some ACTIVE user already holds every scope in `scopes`. */
  def existsHoldingAll(scopes: PermissionScopes)(using db: TypedDb[?]): Boolean =
    activeHoldingAll(scopes).nonEmpty

  /** The ACTIVE users who hold every scope in `scopes`.
    *
    * Soft-disabled users don't count: every login surface refuses `!isActive`, so a disabled owner
    * is not a usable one.
    */
  def activeHoldingAll(scopes: PermissionScopes)(using db: TypedDb[?]): Iterator[User] =
    val candidates = scopes.values.headOption.fold(db.view[User].iterator)(scope =>
      db.view[User].foundBy(UserKey.lookup, UserKey.Holding(scope)).iterator
    )
    candidates.filter(user => user.isActive && user.scopes.hasAll(scopes.values.toSeq*))
