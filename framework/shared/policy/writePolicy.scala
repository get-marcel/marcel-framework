package marcel.policy

import marcel.async.AsyncWriteScope
import marcel.core.{
  AppCodeFailure,
  EntityDef,
  EntityInstance,
  EntityName,
  FrameworkErrors,
  OperationError,
  RefTo,
  WriterError
}
import marcel.entity.User
import marcel.macros.WriteRulesMacro
import marcel.read.TypedDb

import io.circe.Json
import marcel.i18n.{FrameworkCopy, Message}

/** Which mutation a write rule is judging. `Create` authorizes against the CANDIDATE row (the row
  * as it will exist post-append, framework fields included); `Update` and `Delete` authorize
  * against the PRE-STATE row — you authorize what the row IS, not what the patch would make it, so
  * "reassign to me, then mutate" inside one batch cannot bypass the check.
  */
enum WriteVerb:
  case Create, Update, Delete

/** Per-entity row-level write authorization: one `AccessRule` per verb. Most entities use the same
  * rule for all three (`WriteRule.of` / the vocabulary constructors); `WriteRule.perVerb` refines
  * when create and mutate policies genuinely differ (e.g. anyone authenticated may create, only the
  * owner may update/delete).
  *
  * Mirror of `ReadRule` on the write side. Enforced by the writer — below all app code, after
  * cascade expansion, inside the lock — so a buggy, lazy, or malicious handler cannot emit an event
  * for a row outside the actor's write scope.
  */
final case class WriteRule[-S, -AuthContext, A](
    create: AccessRule[S, AuthContext, A, Any],
    update: AccessRule[S, AuthContext, A, Any],
    delete: AccessRule[S, AuthContext, A, Any]
):
  def forVerb(verb: WriteVerb): AccessRule[S, AuthContext, A, Any] = verb match
    case WriteVerb.Create => create
    case WriteVerb.Update => update
    case WriteVerb.Delete => delete

object WriteRule:

  /** One rule for all three verbs, from any `AccessRule` — the escape hatch for app-domain policies
    * (org membership, project roles): reuse the same helpers declared in the app's
    * `shared/Access.scala` that already drive read rules and command access.
    */
  def of[S, AuthContext, A](rule: AccessRule[S, AuthContext, A, Any])(using
      ed: EntityDef[A]
  ): WriteRuleEntry[S, AuthContext, A] =
    WriteRuleEntry(ed, WriteRule(rule, rule, rule))

  /** Per-verb refinement: distinct rules for create / update / delete. */
  def perVerb[S, AuthContext, A](
      create: AccessRule[S, AuthContext, A, Any],
      update: AccessRule[S, AuthContext, A, Any],
      delete: AccessRule[S, AuthContext, A, Any]
  )(using ed: EntityDef[A]): WriteRuleEntry[S, AuthContext, A] =
    WriteRuleEntry(ed, WriteRule(create, update, delete))

  /** Only the row's owner — the actor whose id equals the entity's `@ownedBy` field — may
    * create/update/delete it. Compile error when the entity has no `@ownedBy` annotation. On create
    * this also makes owner spoofing dead: the candidate row's owner is stamped from the actor, and
    * an explicitly-injected foreign owner fails this rule with `NOT_OWNER`.
    */
  inline def ownedBy[A](using ed: EntityDef[A]): WriteRuleEntry[Any, Any, A] =
    ${ WriteRulesMacro.ownedByImpl[A]('ed) }

  /** Only the user a row points at (via the given selector) may mutate it — the assignee-shaped
    * variant of ownership, for fields that are legitimate domain data (mutable, carried in args).
    */
  def assignedTo[A](userOf: A => RefTo[User])(using
      ed: EntityDef[A]
  ): WriteRuleEntry[Any, Any, A] =
    of(
      AccessRule
        .authenticated[Any, A]
        .and(
          AccessRule.when[Any, Any, A](
            (row, ctx) => ctx.actor.exists(_.id == userOf(row)),
            OperationError.Permission(
              "NOT_ASSIGNED",
              Message(FrameworkCopy.notAssigned, "entity" -> ed.name.value)
            )
          )
        )
    )

  /** Any logged-in user may mutate any row. The right rule for genuinely collaborative entities;
    * NOT a substitute for `ownedBy` on per-user data.
    */
  def authenticated[A](using ed: EntityDef[A]): WriteRuleEntry[Any, Any, A] =
    of(AccessRule.authenticated)

  /** Anyone — including anonymous visitors — may mutate rows. Deliberately loud and greppable; an
    * entity is world-writable only when this is written down.
    */
  def public[A](using ed: EntityDef[A]): WriteRuleEntry[Any, Any, A] =
    of(AccessRule.public)

  /** No command may ever touch rows of this entity — they are written exclusively by framework
    * paths (migrations, jobs, event handlers). For app-internal/derived state.
    */
  def frameworkOnly[A](using ed: EntityDef[A]): WriteRuleEntry[Any, Any, A] =
    of(
      AccessRule.deny(
        FrameworkErrors.WriteForbidden,
        Message(FrameworkCopy.writeForbidden, "entity" -> ed.name.value)
      )
    )

  /** Only actors holding the scope may mutate rows of this entity — through any COMMAND path,
    * including commands whose own `access` rule forgot to check.
    */
  def requireScope[A](scope: PermissionScope)(using
      ed: EntityDef[A]
  ): WriteRuleEntry[Any, Any, A] =
    of(AccessRule.requireScope(scope))

/** One entity's declared write rule, bound to its `EntityDef` so the writer can evaluate the typed
  * rule against raw `EntityInstance` rows (decode-then-judge, same shape as `ReadRuleEntry`).
  * Decode failure REJECTS the write (fail closed) — a row the rule cannot see is not a row the
  * actor may mutate.
  */
final case class WriteRuleEntry[-S, -AuthContext, A](
    entity: EntityDef[A],
    rule: WriteRule[S, AuthContext, A]
):
  def entityName: EntityName = entity.name

  def authorizeJson(
      verb: WriteVerb,
      row: EntityInstance,
      ctx: AccessCtx[S, AuthContext]
  ): List[OperationError] =
    AppCodeFailure.contained(entity.decoder.decodeJson(Json.fromFields(row))) match
      case Left(err) =>
        List(
          OperationError.Form(
            "WRITE_RULE_ROW_UNDECODABLE",
            Message(FrameworkCopy.writeRuleRowUndecodable, "entity" -> entity.name.value),
            detail = Some(err.getMessage)
          )
        )
      case Right(value) => rule.forVerb(verb).authorize(value, ctx)

/** The app's complete write-side authorization policy: one rule per schema entity (exhaustive — a
  * new entity without a write decision is a compile error, mirror of `ReadRules.exhaustive`), plus
  * the optional scopes-grant rule for the system `User` entity.
  *
  * `unguarded` exists for framework test fixtures only (`WriteRules.unguarded` — row checks off,
  * scopes carve-out open, same behavior as before write policies existed). Real apps always come
  * through `MarcelApp.writePolicy`, which requires a declared policy.
  */
final case class WriteRules[S, AuthContext] private[marcel] (
    entries: List[WriteRuleEntry[S, AuthContext, ?]],
    userScopesRule: Option[AccessRule[S, AuthContext, User, Any]],
    unguarded: Boolean
):
  private lazy val byName: Map[EntityName, WriteRuleEntry[S, AuthContext, ?]] =
    entries.map(e => e.entityName -> e).toMap

  def entry(entity: EntityName): Option[WriteRuleEntry[S, AuthContext, ?]] =
    byName.get(entity)

  /** Declare who may update `user.scopes` — the ONLY field of the system `User` entity writable
    * from app handlers, and the privilege-escalation surface. Without this declaration any
    * scopes-touching update from a non-system handler is rejected (`SCOPES_WRITE_FORBIDDEN`). The
    * rule's target is the user row BEING MODIFIED; `ctx.actor` is the would-be grantor:
    *
    * {{{
    * override val writePolicy = WriteRules
    *   .exhaustive[Schema, AuthContext](...)
    *   .userScopesGrantedBy(AccessRule.requireScope(AppScopes.ManageMembers))
    * }}}
    */
  def userScopesGrantedBy(rule: AccessRule[S, AuthContext, User, Any]): WriteRules[S, AuthContext] =
    copy(userScopesRule = Some(rule))

  /** Whether a scopes-grant rule is declared (or the policy is unguarded, where grants pass
    * unconditionally). Boot uses this to reject a registered `ScopeGrantingHandler` whose every
    * invocation would die with `SCOPES_WRITE_FORBIDDEN` at the writer floor.
    */
  def allowsScopeGrants: Boolean = unguarded || userScopesRule.isDefined

  /** Bind this policy to one command invocation's principal, producing the row gate the writer runs
    * per event. `skipRowChecks` is the `CommandSpec.overridesWritePolicy` escape hatch: row rules
    * and owner immutability are skipped, but the scopes-grant rule still applies — opting out of
    * row-level checks must not silently become a privilege-escalation path.
    */
  def gate(
      actor: Option[User],
      authContext: AuthContext,
      skipRowChecks: Boolean = false
  ): WriteRowGate =
    val rules = this
    new WriteRowGate:
      def check(
          verb: WriteVerb,
          ed: EntityDef[?],
          subjectRow: EntityInstance,
          state: TypedDb[Any]
      ): List[WriterError] =
        if rules.unguarded || skipRowChecks then Nil
        // System entities never reach row rules: creates/deletes are rejected upstream by the
        // system gate, and the one sanctioned update (user.scopes) routes through
        // `checkUserScopes` instead.
        else if ed.system then Nil
        else
          rules.entry(ed.name) match
            case None =>
              List(
                WriterError.PermissionDenied(
                  OperationError.Permission(
                    "WRITE_RULE_MISSING",
                    Message(FrameworkCopy.writeRuleMissing, "entity" -> ed.name.value),
                    detail = Some("add it to the app's WriteRules.exhaustive(...)")
                  )
                )
              )
            case Some(e) =>
              val ctx = AccessCtx(actor, state.as[S], authContext)
              e.authorizeJson(verb, subjectRow, ctx).map(WriterError.PermissionDenied.apply)

      def checkUserScopes(row: EntityInstance, state: TypedDb[Any]): List[WriterError] =
        if rules.unguarded then Nil
        else
          rules.userScopesRule match
            case None =>
              List(
                WriterError.PermissionDenied(
                  OperationError.Permission(
                    FrameworkErrors.ScopesWriteForbidden,
                    Message(FrameworkCopy.scopesWriteForbidden),
                    detail = Some("add .userScopesGrantedBy(...) to the app's WriteRules")
                  )
                )
              )
            case Some(rule) =>
              User.marcelEntity.entityDef.decoder.decodeJson(Json.fromFields(row)) match
                case Left(err) =>
                  List(
                    WriterError.PermissionDenied(
                      OperationError.Form(
                        "WRITE_RULE_ROW_UNDECODABLE",
                        Message(FrameworkCopy.scopesRuleRowUndecodable),
                        detail = Some(err.getMessage)
                      )
                    )
                  )
                case Right(user) =>
                  val ctx = AccessCtx(actor, state.as[S], authContext)
                  rule.authorize(user, ctx).map(WriterError.PermissionDenied.apply)

      def allowsOwnerReassignment: Boolean = rules.unguarded || skipRowChecks

      def enforcesRowPolicies: Boolean = !rules.unguarded && !skipRowChecks

object WriteRules:

  /** Exhaustive write policy over the app schema: every entity in `S`'s named tuple must appear
    * exactly once. Missing, duplicate, or non-schema entries are compile errors — adding an entity
    * without deciding who may mutate it does not build.
    */
  inline def exhaustive[S, AuthContext](
      inline entries: WriteRuleEntry[S, AuthContext, ?]*
  ): WriteRules[S, AuthContext] =
    ${ WriteRulesMacro.exhaustiveImpl[S, AuthContext]('entries) }

  /** Non-exhaustive constructor for framework tests and dynamic paths. App code uses `exhaustive`.
    */
  def unsafe[S, AuthContext](
      entries: WriteRuleEntry[S, AuthContext, ?]*
  ): WriteRules[S, AuthContext] =
    WriteRules(entries.toList, userScopesRule = None, unguarded = false)

  /** No write policy at all: row checks off, scopes carve-out open, owner reassignment allowed —
    * the pre-write-policy behavior. Default for framework test fixtures that construct
    * `RuntimeOptions` directly; real apps never see it (`MarcelApp.writePolicy` is abstract).
    */
  def unguarded[S, AuthContext]: WriteRules[S, AuthContext] =
    WriteRules(Nil, userScopesRule = None, unguarded = true)

/** The per-invocation principal the writer consults for row-level write authorization. Built by
  * `WriteRules.gate` for commands and actor-originated async work; `WriteRowGate.bounded` for
  * system-originated async work; and `WriteRowGate.system` only for fully trusted framework paths
  * such as boot reconciliation and system commands.
  */
trait WriteRowGate:
  /** Errors rejecting `verb` on this row. `subjectRow` is the candidate row for `Create`, the
    * pre-state row for `Update`/`Delete`. `state` is the projected db at this event's position in
    * the batch (cascade-expanded events included), so rules can consult related rows.
    */
  def check(
      verb: WriteVerb,
      ed: EntityDef[?],
      subjectRow: EntityInstance,
      state: TypedDb[Any]
  ): List[WriterError]

  /** Errors rejecting a `scopes`-only `FieldUpdated` on the system `User` entity — the declared
    * scopes-grant rule (`WriteRules.userScopesGrantedBy`), evaluated against the user row being
    * modified with the grantor as `ctx.actor`.
    */
  def checkUserScopes(row: EntityInstance, state: TypedDb[Any]): List[WriterError]

  /** Whether this principal may rewrite an entity's `@ownedBy` owner field via `FieldUpdated`.
    * False for ordinary command invocations (ownership is stamped on create, immutable after); true
    * for system paths and `overridesWritePolicy` commands (admin reassignment, migration backfill).
    */
  def allowsOwnerReassignment: Boolean

  /** Whether this principal's writes are bound by the declared row rules at all. True only for an
    * acting command principal with row checks on (`WriteRules.gate` without `skipRowChecks`, not
    * `unguarded`). The runtime uses it to decide whether command-scheduled drafts (delayed
    * emissions, crons) must be authorized at scheduling time — they later fire on a framework path
    * the row rules cannot see, so an enforcing principal must be judged before enqueueing.
    */
  def enforcesRowPolicies: Boolean

object WriteRowGate:
  /** Trusted direct runtime append. This path is not used by async handlers (which must supply a
    * causal principal), but it retains the existing ability to append app rows while keeping User
    * scope administration sealed.
    */
  val directAppend: WriteRowGate = new WriteRowGate:
    def check(
        verb: WriteVerb,
        ed: EntityDef[?],
        subjectRow: EntityInstance,
        state: TypedDb[Any]
    ): List[WriterError] = Nil
    def checkUserScopes(row: EntityInstance, state: TypedDb[Any]): List[WriterError] =
      List(
        WriterError.PermissionDenied(
          OperationError.Permission(
            FrameworkErrors.ScopesWriteForbidden,
            Message(FrameworkCopy.scopesWriteFromCommandOnly)
          )
        )
      )
    def allowsOwnerReassignment: Boolean = true
    def enforcesRowPolicies: Boolean = false

  /** Fail-closed gate for a durable actor reference whose User row no longer exists. Public write
    * rules must not accidentally resurrect authority for a deleted identity.
    */
  def missingActor(actor: RefTo[User]): WriteRowGate = new WriteRowGate:
    private def denied = List(
      WriterError.PermissionDenied(
        OperationError.Permission(
          "ASYNC_ACTOR_DELETED",
          Message(FrameworkCopy.asyncActorDeleted, "actor" -> actor.value)
        )
      )
    )
    def check(verb: WriteVerb, ed: EntityDef[?], subjectRow: EntityInstance, state: TypedDb[Any]) =
      denied
    def checkUserScopes(row: EntityInstance, state: TypedDb[Any]) = denied
    def allowsOwnerReassignment: Boolean = false
    def enforcesRowPolicies: Boolean = true

  def inactiveActor(actor: RefTo[User]): WriteRowGate = new WriteRowGate:
    private def denied = List(
      WriterError.PermissionDenied(
        OperationError.Permission(
          "ASYNC_ACTOR_INACTIVE",
          Message(FrameworkCopy.asyncActorInactive, "actor" -> actor.value)
        )
      )
    )
    def check(verb: WriteVerb, ed: EntityDef[?], subjectRow: EntityInstance, state: TypedDb[Any]) =
      denied
    def checkUserScopes(row: EntityInstance, state: TypedDb[Any]) = denied
    def allowsOwnerReassignment: Boolean = false
    def enforcesRowPolicies: Boolean = true

  def notAdmittedActor(actor: RefTo[User]): WriteRowGate = new WriteRowGate:
    private def denied = List(
      WriterError.PermissionDenied(
        OperationError.Permission(
          "ASYNC_ACTOR_NOT_ADMITTED",
          Message(FrameworkCopy.asyncActorNotAdmitted, "actor" -> actor.value)
        )
      )
    )
    def check(verb: WriteVerb, ed: EntityDef[?], subjectRow: EntityInstance, state: TypedDb[Any]) =
      denied
    def checkUserScopes(row: EntityInstance, state: TypedDb[Any]) = denied
    def allowsOwnerReassignment: Boolean = false
    def enforcesRowPolicies: Boolean = true

  /** System async work is constrained to its declared app-entity set. System entities remain sealed
    * by structural validation and are never made writable by this gate.
    */
  def bounded(scope: AsyncWriteScope): WriteRowGate = new WriteRowGate:
    def check(
        verb: WriteVerb,
        ed: EntityDef[?],
        subjectRow: EntityInstance,
        state: TypedDb[Any]
    ): List[WriterError] =
      if !ed.system && scope.permitsEntity(ed.name) then Nil
      else
        List(
          WriterError.PermissionDenied(
            OperationError.Permission(
              "ASYNC_WRITE_SCOPE_DENIED",
              Message(FrameworkCopy.asyncWriteScopeDenied, "entity" -> ed.name.value)
            )
          )
        )
    def checkUserScopes(row: EntityInstance, state: TypedDb[Any]): List[WriterError] =
      List(
        WriterError.PermissionDenied(
          OperationError.Permission(
            FrameworkErrors.ScopesWriteForbidden,
            Message(FrameworkCopy.scopesWriteBoundedAsync)
          )
        )
      )
    def allowsOwnerReassignment: Boolean = false
    def enforcesRowPolicies: Boolean = true

  /** Fully-trusted framework principal: everything allowed, scope grants included. Migrations and
    * boot-time reconciliation run under this gate — same category as `allowSystemEntities` (the
    * first-admin seed migration writes `User.scopes` directly).
    */
  val system: WriteRowGate = new WriteRowGate:
    def check(
        verb: WriteVerb,
        ed: EntityDef[?],
        subjectRow: EntityInstance,
        state: TypedDb[Any]
    ): List[WriterError] = Nil
    def checkUserScopes(row: EntityInstance, state: TypedDb[Any]): List[WriterError] = Nil
    def allowsOwnerReassignment: Boolean = true
    def enforcesRowPolicies: Boolean = false
