package marcel.policy

import marcel.core.*
import marcel.entity.*

import marcel.i18n.{FrameworkCopy, Message}

/** Capability to mint scope-granting drafts, handed to `ScopeGrantingHandler.handleGrant` by the
  * framework. The ONLY way app code can construct `EventDraft.ScopesGranted/Revoked`:
  *
  *   - the draft's `ScopeGrantProof` field is `private[marcel]`, so the draft cannot be hand-built;
  *   - the capability enforces the handler's declared budget (`grantable`) at mint time, so a
  *     "promote to accountant" command is structurally unable to hand out anything else;
  *   - the writer re-validates everything inside the lock regardless (registry membership + the
  *     app's `userScopesGrantedBy` rule judging the grantor) — the capability is the
  *     ergonomic/early-failure layer, the writer is the enforcement floor.
  *
  * Migrations receive an unrestricted instance (`Migration.scopeGrant`) — system path, used by
  * first-admin seeds.
  */
final class ScopeGrant private[marcel] (
    /** `None` = unrestricted (migration/system paths). `Some(budget)` = only these scopes. */
    private val budget: Option[Set[PermissionScope]]
):
  /** Mint a grant draft for the enum-declared scopes. At least one scope is required — a zero-scope
    * call compiles (varargs) but returns `SCOPE_GRANT_EMPTY`. Fails with `SCOPE_BUDGET_EXCEEDED`
    * when any scope is outside this command's declared budget.
    *
    * Takes the full `User` (not a `RefTo[User]`) on purpose, even though only `target.id` is used:
    * in command handlers, resolving the row first means a missing target surfaces as the handler's
    * own friendly error (e.g. USER_NOT_FOUND on the right field) instead of falling through to the
    * writer's generic MissingRef. Migrations can still construct a `User` value synthetically, so
    * there the writer's MissingRef check is the backstop, not this signature. Do not "simplify"
    * this to a ref.
    */
  def grant(target: User, scopes: MarcelScope*): Either[OperationError, EventDraft] =
    grantScopes(target, scopes.map(_.permission).toSet)

  /** Collection overload for dynamically-computed scope sets (`args.roles.map(roleToScope)`) —
    * keeps `PermissionScope` out of handler code.
    */
  @scala.annotation.targetName("grantAll")
  def grant(target: User, scopes: Set[MarcelScope]): Either[OperationError, EventDraft] =
    grantScopes(target, scopes.map(_.permission))

  /** Raw-scope variant for framework-reserved values (`PermissionScope.MarcelAdmin`) — app code
    * cannot construct other `PermissionScope`s, so this adds no surface beyond the reserved vals.
    */
  def grantScopes(target: User, scopes: Set[PermissionScope]): Either[OperationError, EventDraft] =
    mint(target, scopes, revoke = false)

  /** Mint a revoke draft. The budget governs revokes exactly like grants — a revoke-only command
    * still declares the scope in `grantable`. Revoking a scope the user does not hold is a silent
    * no-op (delta semantics: projection diffs the set; the event persists and replays to no net
    * change).
    */
  def revoke(target: User, scopes: MarcelScope*): Either[OperationError, EventDraft] =
    revokeScopes(target, scopes.map(_.permission).toSet)

  @scala.annotation.targetName("revokeAll")
  def revoke(target: User, scopes: Set[MarcelScope]): Either[OperationError, EventDraft] =
    revokeScopes(target, scopes.map(_.permission))

  def revokeScopes(target: User, scopes: Set[PermissionScope]): Either[OperationError, EventDraft] =
    mint(target, scopes, revoke = true)

  private def mint(
      target: User,
      scopes: Set[PermissionScope],
      revoke: Boolean
  ): Either[OperationError, EventDraft] =
    val outside = budget.fold(Set.empty[PermissionScope])(b => scopes.diff(b))
    if scopes.isEmpty then
      Left(
        OperationError.Form(FrameworkErrors.ScopeGrantEmpty, Message(FrameworkCopy.scopeGrantEmpty))
      )
    else if outside.nonEmpty then
      Left(
        OperationError.Permission(
          FrameworkErrors.ScopeBudgetExceeded,
          Message(
            FrameworkCopy.scopeBudgetExceeded,
            "scopes" -> outside.map(_.value).toList.sorted.mkString(", ")
          ),
          detail = Some(
            "declare the scope in `grantable` if the command is meant to hand out that privilege"
          )
        )
      )
    else if revoke then Right(EventDraft.ScopesRevoked(target.id, scopes, new ScopeGrantProof()))
    else Right(EventDraft.ScopesGranted(target.id, scopes, new ScopeGrantProof()))

object ScopeGrant:
  private[marcel] def withBudget(budget: Set[PermissionScope]): ScopeGrant =
    new ScopeGrant(Some(budget))

  /** Migration/system paths: no budget. */
  private[marcel] val unrestricted: ScopeGrant = new ScopeGrant(None)
