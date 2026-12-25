package marcel.handlers

import marcel.core.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*

/** Base class for the app's scope-granting commands — the only handler shape that can mint
  * grant/revoke drafts. Subclasses declare their privilege budget out loud and implement
  * `handleGrant`, which receives the `ScopeGrant` capability:
  *
  * {{{
  * object PromoteToAccountantHandler
  *     extends ScopeGrantingHandler[Schema, AuthContext, AppEffects, PromoteToAccountant, User](
  *       PromoteToAccountantCommand
  *     ):
  *   val grantable = Set(AppScope.Accountant.permission) // can NEVER grant anything else
  *   def handleGrant(args, actor, ports, scopes)(using db) =
  *     db.view[User].find(args.userId) ... // resolve target, then:
  *     scopes.grant(target, AppScope.Accountant).map(List(_))
  * }}}
  *
  * The command's `access` rule still gates who may INVOKE it; the app-global `userScopesGrantedBy`
  * rule is re-checked by the writer against the grantor inside the lock; the budget bounds WHAT it
  * can hand out. Boot validates every declared budget against the app's `ScopeRegistry`.
  */
abstract class ScopeGrantingHandler[-S, -AuthContext, -Ports, A, P](
    commandSpec: CommandSpec[S, AuthContext, A, P]
)(using argsValidator: MarcelValidator[A])
    extends CommandHandler[S, AuthContext, Ports, A, P](commandSpec):

  /** This command's privilege budget — the only scopes it may grant **or revoke**. The budget
    * governs BOTH directions: a revoke-only command ("demote from accountant") must still list
    * `AppScope.Accountant.permission` here, or `scopes.revoke` fails with `SCOPE_BUDGET_EXCEEDED`.
    * Make it as narrow as the command's purpose: `Set(AppScope.Accountant.permission)`, not the
    * whole catalog.
    *
    * A `val` on purpose, so the declared budget is a stable, inspectable constant: boot validates
    * it once, `handle` re-reads it per invocation, and a per-call-varying budget could diverge from
    * what boot validated. The compiler enforces stability — implementing an abstract `val` with a
    * `def` is rejected ("needs to be a stable, immutable value"). A `lazy val` override IS accepted
    * and memoizes on first read — in practice the boot check is the first reader, though nothing
    * enforces that ordering, so prefer a plain `val`. And even if a budget somehow diverged, the
    * writer floor re-validates registry membership and the grant rule on every append inside the
    * lock — a budget cannot escalate beyond the registry.
    */
  val grantable: Set[PermissionScope]

  def handleGrant(args: A, proof: P, ports: Ports, scopes: ScopeGrant)(using
      db: TypedDb[S]
  ): Either[OperationError, List[EventDraft]]

  final def handle(args: A, proof: P, ports: Ports)(using
      db: TypedDb[S]
  ): Either[OperationError, List[EventDraft]] =
    handleGrant(args, proof, ports, ScopeGrant.withBudget(grantable))
