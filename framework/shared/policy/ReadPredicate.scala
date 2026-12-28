package marcel.policy

import marcel.core.*
import marcel.entity.*
import marcel.forms.FormPath
import marcel.read.{RowCondition, RowFilter}

/** Closed predicate AST for row visibility — the blessed way to write read rules.
  *
  * Why an AST instead of a lambda: `ReadPolicy.patchForCommit` re-evaluates only candidate rows on
  * each commit (touched rows + auth-sensitive rows + dependency-invalidated rows). A cross-row rule
  * written as an opaque `(A, AccessCtx) => Boolean` lambda can read other rows via `ctx.db` without
  * the framework knowing, so forgetting the matching `.invalidatedBy(...)` silently leaves live WS
  * connections stale — hidden rows stay visible until a full reload. `ReadPredicate` makes that
  * mistake inexpressible: every cross-row hop goes through `viaRef`, and the framework derives the
  * `DependencyPath` edges (including nested hops) mechanically.
  *
  * Two channels for non-local facts, no third one:
  *   - viewer-side facts (org memberships, roles) belong in `AuthContext` — rebuilt and
  *     value-compared on every commit, so they are always correctly invalidated; read them with
  *     [[ReadPredicate.auth]];
  *   - row-side joins (task → its project) go through [[ReadPredicate.viaRef]] and friends.
  *
  * A verdict must depend on nothing else: a session keeps no earlier verdict, so a `where` that
  * reads the clock never tells a client that its row expired. Facts that change with time belong in
  * the row, written by a temporal rule.
  *
  * There is deliberately no combinator that exposes `ctx.db`. Genuinely irreducible logic uses
  * `ReadRule.unsafeOpaque`, which forces an explicit invalidation declaration.
  *
  * The AST is data (field names are macro-captured from `_.field` selectors), which is what makes
  * the boot-time effective-visibility report legible and keeps future compilation targets (SQL
  * WHERE clauses, frontend filters) reachable.
  */
sealed trait ReadPredicate[S, AC, A]:
  def and(other: ReadPredicate[S, AC, A]): ReadPredicate[S, AC, A] =
    ReadPredicate.And(this, other)
  def or(other: ReadPredicate[S, AC, A]): ReadPredicate[S, AC, A] =
    ReadPredicate.Or(this, other)

object ReadPredicate:

  /** How a `viaRef` hop reads its ref — only affects rendering; evaluation is uniformly "some
    * target ref resolves to a row that satisfies the inner predicate". (A `Multi` arity for
    * `List[RefTo[B]]` fields arrives together with `FieldDef.RefList` — entities cannot model
    * multi-ref fields today, so a `viaRefs` combinator would be dead API.)
    *
    * The node case classes below are public only because the inline combinators expand at app call
    * sites (a private constructor would be inaccessible there). The combinators are the API; never
    * construct nodes directly.
    */
  enum RefArity:
    case Required, Optional

  final case class Always[S, AC, A]() extends ReadPredicate[S, AC, A]
  final case class Never[S, AC, A]() extends ReadPredicate[S, AC, A]
  final case class Authenticated[S, AC, A]() extends ReadPredicate[S, AC, A]
  final case class SameUser[S, AC, A](field: String, userOf: A => RefTo[User])
      extends ReadPredicate[S, AC, A]
  final case class Where[S, AC, A](condition: RowCondition[A]) extends ReadPredicate[S, AC, A]
  final case class Auth[S, AC, A](f: (A, AC) => Boolean) extends ReadPredicate[S, AC, A]
  final case class HasScope[S, AC, A](scope: PermissionScope) extends ReadPredicate[S, AC, A]
  final case class ViaRef[S, AC, A, B](
      field: String,
      refsOf: A => List[Ref],
      target: EntityDef[B],
      inner: ReadPredicate[S, AC, B],
      arity: RefArity
  ) extends ReadPredicate[S, AC, A]
  final case class And[S, AC, A](
      left: ReadPredicate[S, AC, A],
      right: ReadPredicate[S, AC, A]
  ) extends ReadPredicate[S, AC, A]
  final case class Or[S, AC, A](
      left: ReadPredicate[S, AC, A],
      right: ReadPredicate[S, AC, A]
  ) extends ReadPredicate[S, AC, A]

  /** Every row visible to every viewer (the entity is genuinely public). */
  def always[S, AC, A]: ReadPredicate[S, AC, A] = Always()

  /** No row ever reaches a client (internal/backoffice entities). */
  def never[S, AC, A]: ReadPredicate[S, AC, A] = Never()

  /** Visible to any logged-in user. */
  def authenticated[S, AC, A]: ReadPredicate[S, AC, A] = Authenticated()

  /** Visible to the user the row points at. The selector must be a direct `_.field` access — the
    * captured name feeds the visibility report.
    */
  inline def sameUser[S, AC, A](inline userOf: A => RefTo[User]): ReadPredicate[S, AC, A] =
    SameUser(FormPath.select(userOf).name, userOf)

  /** Row-local condition — may read only the row itself (`_.published`, `_.status == Open`). Never
    * causes staleness: the row is always a candidate when it changes. The condition compares stored
    * fields with the operations of [[RowTerm]]; [[auth]] takes any other test of the row. A value
    * from outside the row is read once, when the rule is built.
    */
  def where[S, AC, A](filter: RowFilter[A]): ReadPredicate[S, AC, A] =
    Where(RowFilter.condition(filter))

  /** Row + precomputed viewer facts. `AuthContext` is rebuilt and value-compared on every commit,
    * so facts read here are always correctly invalidated. This is where reverse joins belong
    * ("visible if a Membership row links the actor to this row's org" → put the actor's org ids in
    * the AuthContext).
    */
  def auth[S, AC, A](f: (A, AC) => Boolean): ReadPredicate[S, AC, A] = Auth(f)

  /** Visible to users holding the scope (anonymous viewers never qualify). */
  def requireScope[S, AC, A](scope: PermissionScope): ReadPredicate[S, AC, A] = HasScope(scope)

  /** Enum-case overload — app code passes `AppScope.ManageProjects` directly. */
  def requireScope[S, AC, A](scope: MarcelScope): ReadPredicate[S, AC, A] =
    HasScope(scope.permission)

  /** Visibility delegated through a required ref: the row is visible iff its `refOf` target row
    * exists and satisfies `inner`. The framework derives the invalidation edge (and the edges of
    * any `viaRef` nested inside `inner`) automatically — this is the combinator that kills the
    * forgotten-`invalidatedBy` staleness class.
    */
  inline def viaRef[S, AC, A, B](inline refOf: A => RefTo[B])(
      inner: ReadPredicate[S, AC, B]
  )(using target: EntityDef[B]): ReadPredicate[S, AC, A] =
    ViaRef(
      FormPath.select(refOf).name,
      a => List(refOf(a).toRef),
      target,
      inner,
      RefArity.Required
    )

  /** Like `viaRef` for an `Option[RefTo[B]]` field. An absent ref means NOT visible — compose
    * `.or(...)` when unparented rows should be open (e.g. `viaRefOptional(_.projectId)(...)
    * .or(where(_.projectId.isEmpty))`).
    */
  inline def viaRefOptional[S, AC, A, B](inline refOf: A => Option[RefTo[B]])(
      inner: ReadPredicate[S, AC, B]
  )(using target: EntityDef[B]): ReadPredicate[S, AC, A] =
    ViaRef(
      FormPath.select(refOf).name,
      a => refOf(a).toList.map(_.toRef),
      target,
      inner,
      RefArity.Optional
    )

  /** Structural evaluation. `ViaRef` resolves target rows through the ctx's db snapshot — missing
    * target row evaluates to false.
    */
  // complexity-allow: one flat case per ReadPredicate variant.
  private[marcel] def eval[S, AC, A](
      pred: ReadPredicate[S, AC, A],
      row: A,
      ctx: AccessCtx[S, AC],
      verdicts: TargetVerdicts
  ): Boolean =
    pred match
      case Always() => true
      case Never() => false
      case Authenticated() => ctx.actor.isDefined
      case SameUser(_, userOf) => ctx.actor.exists(_.id == userOf(row))
      case Where(f) => f(row)
      case Auth(f) => f(row, ctx.authContext)
      case HasScope(scope) => ctx.actor.exists(_.scopes.has(scope))
      case node: ViaRef[S, AC, A, b] => allowsTarget(node, row, ctx, verdicts)
      case And(l, r) => eval(l, row, ctx, verdicts) && eval(r, row, ctx, verdicts)
      case Or(l, r) => eval(l, row, ctx, verdicts) || eval(r, row, ctx, verdicts)

  private def allowsTarget[S, AC, A, B](
      rule: ViaRef[S, AC, A, B],
      row: A,
      ctx: AccessCtx[S, AC],
      verdicts: TargetVerdicts
  ): Boolean =
    val targets = ctx.db.view[B](using rule.target)
    rule.refsOf(row).exists { ref =>
      verdicts.of(rule, ref)(
        targets.findByRef(ref).exists(target => eval(rule.inner, target, ctx, verdicts))
      )
    }

  /** Does the verdict need a full rescan when the viewer's state changes? Inferred, never hand-set.
    * The flag puts the rule's rows in the rescan set whenever `patchForCommit` detects an auth
    * change — which fires both on AuthContext value changes AND when the actor's own user row is
    * touched.
    *
    * `Auth` reads the AuthContext directly. `HasScope` reads `actor.scopes`, which lives ON the
    * actor's user row — a scope grant/revoke touches that row, and without this flag the rows it
    * newly reveals/hides would stay stale on live connections until a reload (exactly the staleness
    * class this AST exists to kill).
    *
    * `Authenticated`/`SameUser` stay false on purpose, matching the `ReadRule` presets: their
    * verdict depends only on the actor's identity, which is fixed for the lifetime of a connection.
    * (The actor's row being deleted mid-connection flips hydration to `None`; that pre-existing
    * edge is handled by the 401/STALE_TOKEN path on the next request, not by row rescans.)
    */
  private[marcel] def usesAuth[S, AC, A](pred: ReadPredicate[S, AC, A]): Boolean =
    pred match
      case Auth(_) => true
      case HasScope(_) => true
      case node: ViaRef[S, AC, A, ?] => usesAuth(node.inner)
      case And(l, r) => usesAuth(l) || usesAuth(r)
      case Or(l, r) => usesAuth(l) || usesAuth(r)
      case _ => false

  /** Collect every invalidation edge: one `DependencyPath` per `viaRef` node, with nested nodes
    * contributing the longer paths too (`[task→project]`, `[task→project→org]`).
    */
  private[marcel] def dependencies[S, AC, A](
      pred: ReadPredicate[S, AC, A]
  ): List[DependencyPath[A]] =
    pred match
      case node: ViaRef[S, AC, A, b] =>
        val direct =
          new DependencyPath[A](Some(node.field), node.refsOf, node.target.name, Nil)
        val lifted = dependencies(node.inner).map { innerPath =>
          new DependencyPath[A](
            Some(node.field),
            node.refsOf,
            node.target.name,
            new DependencyHop[b](
              node.target,
              innerPath.headField,
              innerPath.headRefsOf,
              innerPath.headTarget
            )
              :: innerPath.tail
          )
        }
        direct :: lifted
      case And(l, r) => dependencies(l) ++ dependencies(r)
      case Or(l, r) => dependencies(l) ++ dependencies(r)
      case _ => Nil

  /** One-line human rendering for the boot-time effective-visibility report and `/__marcel/schema`.
    */
  def render[S, AC, A](pred: ReadPredicate[S, AC, A]): String =
    pred match
      case Always() => "public"
      case Never() => "hidden"
      case Authenticated() => "authenticated"
      case SameUser(field, _) => s"sameUser($field)"
      case Where(_) => "where(<row condition>)"
      case Auth(_) => "auth(<row + auth-context condition>)"
      case HasScope(scope) => s"requireScope(${scope.value})"
      case node: ViaRef[S, AC, A, ?] =>
        val marker = node.arity match
          case RefArity.Required => ""
          case RefArity.Optional => "?"
        s"via ${node.field}$marker -> ${node.target.name.value}[${render(node.inner)}]"
      case And(l, r) => s"${render(l)} AND ${render(r)}"
      case Or(l, r) => s"(${render(l)} OR ${render(r)})"
