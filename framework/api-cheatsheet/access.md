# Framework API cheat-sheet: access (GENERATED — do not edit by hand)

_Access rules, read policy and ReadPredicate (scopes, row visibility), write policy (ownedBy)_

Import: `import marcel.policy.*`

Public signatures extracted by `framework/scripts/gen-api-cheatsheet.py`; private
implementation aliases are expanded to their public types. The index of every area is
`../API-CHEATSHEET.md`.

## `framework/shared/policy/access.scala`
_Access rules (authenticated/public/sameUser/requireScope/deny)_

```scala
package marcel.policy

final case class AccessCtx[+S, +AuthContext](
    actor: Option[User],
    db: TypedDb[S],
    authContext: AuthContext
)
type CommandAccessCtx[+S] = AccessCtx[S, Unit]
final class AccessRule[-S, -AuthContext, -Target, +P] private[marcel] (...):
  def requiresAuth: Boolean
  def prove(target: Target, ctx: AccessCtx[S, AuthContext]): Either[List[OperationError], P]
  def authorize(target: Target, ctx: AccessCtx[S, AuthContext]): List[OperationError]
  def allows(target: Target, ctx: AccessCtx[S, AuthContext]): Boolean
  def and[S1 <: S, A1 <: AuthContext, Target1 <: Target](
      other: AccessRule[S1, A1, Target1, Any]
  ): AccessRule[S1, A1, Target1, P]
  def or[S1 <: S, A1 <: AuthContext, Target1 <: Target, P2](
      other: AccessRule[S1, A1, Target1, P2]
  ): AccessRule[S1, A1, Target1, P | P2]
object AccessRule:
  def apply[S, AuthContext, Target](
      check: (Target, AccessCtx[S, AuthContext]) => List[OperationError]
  ): AccessRule[S, AuthContext, Target, Unit]
  def proving[S, AuthContext, Target, P](
      check: (Target, AccessCtx[S, AuthContext]) => Either[List[OperationError], P]
  ): AccessRule[S, AuthContext, Target, P]
  def public[S, Target]: AccessRule[S, Any, Target, Unit]
  def publicWithOptionalActor[S, Target]: AccessRule[S, Any, Target, Option[User]]
  def authenticated[S, Target]: AccessRule[S, Any, Target, User]
  def deny[S, Target](
      code: String = FrameworkErrors.Forbidden,
      message: Message = Message(FrameworkCopy.forbidden)
  ): AccessRule[S, Any, Target, Nothing]
  def deny[S, Target](
      code: String,
      message: CopyText[EmptyTuple]
  ): AccessRule[S, Any, Target, Nothing]
  def when[S, AuthContext, Target](
      predicate: (Target, AccessCtx[S, AuthContext]) => Boolean,
      error: OperationError = permissionDenied
  ): AccessRule[S, AuthContext, Target, Unit]
  def sameUser[S, Target](
      userOf: Target => RefTo[User]
  ): AccessRule[S, Any, Target, User]
  def requireScope[S, Target](
      scope: PermissionScope
  ): AccessRule[S, Any, Target, User]
  def requireScope[S, Target](
      scope: MarcelScope
  ): AccessRule[S, Any, Target, User]
  def requireAnyScope[S, Target](
      scopes: PermissionScope*
  ): AccessRule[S, Any, Target, User]
  def requireAnyScope[S, Target](
      scopes: MarcelScope*
  ): AccessRule[S, Any, Target, User]
  def requireAllScopes[S, Target](
      scopes: PermissionScope*
  ): AccessRule[S, Any, Target, User]
  def requireAllScopes[S, Target](
      scopes: MarcelScope*
  ): AccessRule[S, Any, Target, User]
```

## `framework/shared/policy/ReadPolicy.scala`
_Read policy DSL (scopes, row visibility)_

```scala
package marcel.policy

final case class RowKey(entity: EntityName, ref: Ref)
final case class VisibleState(rows: Map[RowKey, EntityInstance]):
  def toRawDb: RawDb
object VisibleState:
  val empty: VisibleState
final case class DbPatch(
    baseCursor: EventId,
    cursor: EventId,
    upserts: DbRows,
    deletes: Map[EntityName, Set[Ref]],
    clientReqIds: List[ClientReqId] = Nil
) derives MarcelCodec:
  def isEmpty: Boolean
object DbPatch:
  def empty(cursor: EventId, clientReqIds: List[ClientReqId] = Nil): DbPatch
  def applyTo(db: RawDb, patch: DbPatch): RawDb
final class ReadDependency[A](
    val target: EntityName,
    refsOf: A => Iterable[Ref]
):
  def affectedSourceRefs(
      targetRefs: Set[Ref],
      beforeRows: Map[Ref, EntityInstance],
      afterRows: Map[Ref, EntityInstance],
      decoder: io.circe.Decoder[A]
  ): Set[Ref]
final class DependencyHop[X] private[marcel] (...)
final class DependencyPath[A] private[marcel] (...):
  def target: EntityName
object DependencyPath:
  def direct[A](targetName: EntityName, refsOf: A => Iterable[Ref]): DependencyPath[A]
final class ReadRule[S, AuthContext, A] private[marcel] (...):
  val allows: (A, AccessCtx[S, AuthContext]) => Boolean
  def and(other: ReadRule[S, AuthContext, A]): ReadRule[S, AuthContext, A]
  def or(other: ReadRule[S, AuthContext, A]): ReadRule[S, AuthContext, A]
  def invalidatedBy[B](
      refOf: A => RefTo[B]
  )(using target: EntityDef[B]): ReadRule[S, AuthContext, A]
  def invalidatedByOptional[B](
      refOf: A => Option[RefTo[B]]
  )(using target: EntityDef[B]): ReadRule[S, AuthContext, A]
  def invalidatedByRefs[B](
      refsOf: A => Iterable[Ref]
  )(using target: EntityDef[B]): ReadRule[S, AuthContext, A]
final class Invalidation[A] private (...):
  def and(other: Invalidation[A]): Invalidation[A]
object Invalidation:
  def selfRowOnly[A]: Invalidation[A]
  def byRef[A, B](refOf: A => RefTo[B])(using target: EntityDef[B]): Invalidation[A]
  def byOptionalRef[A, B](refOf: A => Option[RefTo[B]])(using
      target: EntityDef[B]
  ): Invalidation[A]
  def byRefs[A, B](refsOf: A => Iterable[Ref])(using target: EntityDef[B]): Invalidation[A]
object ReadRule:
  def fromAccess[S, AuthContext, A](
      access: AccessRule[S, AuthContext, A, Any],
      dependencies: List[DependencyPath[A]] = Nil,
      dependsOnAuthContext: Boolean = true,
      rendered: String = "opaque access rule"
  ): ReadRule[S, AuthContext, A]
  def unsafeOpaque[S, AuthContext, A](
      invalidation: Invalidation[A],
      dependsOnAuthContext: Boolean
  )(
      f: (A, AccessCtx[S, AuthContext]) => Boolean
  ): ReadRule[S, AuthContext, A]
  def fromPredicate[S, AuthContext, A](
      pred: ReadPredicate[S, AuthContext, A]
  ): ReadRule[S, AuthContext, A]
  def public[S, AuthContext, A]: ReadRule[S, AuthContext, A]
  def hidden[S, AuthContext, A]: ReadRule[S, AuthContext, A]
  def authenticated[S, AuthContext, A]: ReadRule[S, AuthContext, A]
  inline def sameUser[S, AuthContext, A](
      inline userOf: A => RefTo[User]
  ): ReadRule[S, AuthContext, A]
final case class ReadRuleEntry[S, AuthContext, A](
    entity: EntityDef[A],
    rule: ReadRule[S, AuthContext, A]
):
  def entityName: EntityName
  def allowsJson(row: EntityInstance, ctx: AccessCtx[S, AuthContext]): Boolean
  def affectedByDependencies(
      touched: Map[EntityName, Set[Ref]],
      before: RawDb,
      after: RawDb
  ): Set[RowKey]
object ReadRuleEntry:
  def of[S, AuthContext, A](rule: ReadRule[S, AuthContext, A])(using
      entity: EntityDef[A]
  ): ReadRuleEntry[S, AuthContext, A]
  def of[S, AuthContext, A](access: AccessRule[S, AuthContext, A, Any])(using
      entity: EntityDef[A]
  ): ReadRuleEntry[S, AuthContext, A]
  def of[S, AuthContext, A](predicate: ReadPredicate[S, AuthContext, A])(using
      entity: EntityDef[A]
  ): ReadRuleEntry[S, AuthContext, A]
final case class ReadRules[S, AuthContext] private[marcel] (...):
  def entry(entity: EntityName): Option[ReadRuleEntry[S, AuthContext, ?]]
  def describeVisibility(entity: EntityName): String
  def visible(
      entity: EntityName,
      row: EntityInstance,
      ctx: AccessCtx[S, AuthContext],
      defs: Map[EntityName, EntityDef[?]]
  ): Boolean
object ReadRules:
  inline def exhaustive[S, AuthContext](
      inline entries: ReadRuleEntry[S, AuthContext, ?]*
  ): ReadRules[S, AuthContext]
  def unsafePartial[S, AuthContext](
      entries: ReadRuleEntry[S, AuthContext, ?]*
  ): ReadRules[S, AuthContext]
  def unsafeAllowAll[S, AuthContext]: ReadRules[S, AuthContext]
trait ReadPolicy[S]:
  type AuthContext
  def buildAuthContext(actor: Option[User])(using db: TypedDb[S]): AuthContext
  def rules: ReadRules[S, AuthContext]
  final def buildAuthContextFor(actor: Option[RefTo[User]], db: TypedDb[Any]): AuthContext
  final def buildAuthContextForAdmitted(admitted: Option[User], db: TypedDb[Any]): AuthContext
  final def visibleState(
      actor: Option[RefTo[User]],
      db: TypedDb[Any],
      defs: Map[EntityName, EntityDef[?]]
  ): (AuthContext, VisibleState)
  final def visibleDb(
      actor: Option[RefTo[User]],
      db: TypedDb[Any],
      defs: Map[EntityName, EntityDef[?]]
  ): RawDb
  final def patchForCommit(
      actor: Option[RefTo[User]],
      previousAuthContext: AuthContext,
      previous: VisibleState,
      commit: Commit,
      defs: Map[EntityName, EntityDef[?]]
  ): (DbPatch, AuthContext, VisibleState)
object ReadPolicy:
  type Aux[S, AuthContext0] = ReadPolicy[S] { type AuthContext = AuthContext0 }
  val denyAll: ReadPolicy.Aux[Any, Unit]
  val unsafeUnfiltered: ReadPolicy.Aux[Any, Unit]
```

## `framework/shared/policy/ReadPredicate.scala`
_ReadPredicate — the row-visibility predicates of a read policy_

```scala
package marcel.policy

sealed trait ReadPredicate[S, AC, A]:
  def and(other: ReadPredicate[S, AC, A]): ReadPredicate[S, AC, A] = …
  def or(other: ReadPredicate[S, AC, A]): ReadPredicate[S, AC, A] = …
object ReadPredicate:
  enum RefArity:
    case Required, Optional
  final case class Always[S, AC, A]() extends ReadPredicate[S, AC, A]
  final case class Never[S, AC, A]() extends ReadPredicate[S, AC, A]
  final case class Authenticated[S, AC, A]() extends ReadPredicate[S, AC, A]
  final case class SameUser[S, AC, A](field: String, userOf: A => RefTo[User])
      extends ReadPredicate[S, AC, A]
  final case class Where[S, AC, A](filter: RowFilter[A]) extends ReadPredicate[S, AC, A]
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
  def always[S, AC, A]: ReadPredicate[S, AC, A]
  def never[S, AC, A]: ReadPredicate[S, AC, A]
  def authenticated[S, AC, A]: ReadPredicate[S, AC, A]
  inline def sameUser[S, AC, A](inline userOf: A => RefTo[User]): ReadPredicate[S, AC, A]
  inline def where[S, AC, A](inline f: A => Boolean): ReadPredicate[S, AC, A]
  def auth[S, AC, A](f: (A, AC) => Boolean): ReadPredicate[S, AC, A]
  def requireScope[S, AC, A](scope: PermissionScope): ReadPredicate[S, AC, A]
  def requireScope[S, AC, A](scope: MarcelScope): ReadPredicate[S, AC, A]
  inline def viaRef[S, AC, A, B](inline refOf: A => RefTo[B])(
      inner: ReadPredicate[S, AC, B]
  )(using target: EntityDef[B]): ReadPredicate[S, AC, A]
  inline def viaRefOptional[S, AC, A, B](inline refOf: A => Option[RefTo[B]])(
      inner: ReadPredicate[S, AC, B]
  )(using target: EntityDef[B]): ReadPredicate[S, AC, A]
  def render[S, AC, A](pred: ReadPredicate[S, AC, A]): String
```

## `framework/shared/policy/writePolicy.scala`
_Write policy DSL (WriteRule.ownedBy, per-verb rules)_

```scala
package marcel.policy

enum WriteVerb:
  case Create, Update, Delete
final case class WriteRule[-S, -AuthContext, A](
    create: AccessRule[S, AuthContext, A, Any],
    update: AccessRule[S, AuthContext, A, Any],
    delete: AccessRule[S, AuthContext, A, Any]
):
  def forVerb(verb: WriteVerb): AccessRule[S, AuthContext, A, Any]
object WriteRule:
  def of[S, AuthContext, A](rule: AccessRule[S, AuthContext, A, Any])(using
      ed: EntityDef[A]
  ): WriteRuleEntry[S, AuthContext, A]
  def perVerb[S, AuthContext, A](
      create: AccessRule[S, AuthContext, A, Any],
      update: AccessRule[S, AuthContext, A, Any],
      delete: AccessRule[S, AuthContext, A, Any]
  )(using ed: EntityDef[A]): WriteRuleEntry[S, AuthContext, A]
  inline def ownedBy[A](using ed: EntityDef[A]): WriteRuleEntry[Any, Any, A]
  def assignedTo[A](userOf: A => RefTo[User])(using
      ed: EntityDef[A]
  ): WriteRuleEntry[Any, Any, A]
  def authenticated[A](using ed: EntityDef[A]): WriteRuleEntry[Any, Any, A]
  def public[A](using ed: EntityDef[A]): WriteRuleEntry[Any, Any, A]
  def frameworkOnly[A](using ed: EntityDef[A]): WriteRuleEntry[Any, Any, A]
  def requireScope[A](scope: PermissionScope)(using
      ed: EntityDef[A]
  ): WriteRuleEntry[Any, Any, A]
final case class WriteRuleEntry[-S, -AuthContext, A](
    entity: EntityDef[A],
    rule: WriteRule[S, AuthContext, A]
):
  def entityName: EntityName
  def authorizeJson(
      verb: WriteVerb,
      row: EntityInstance,
      ctx: AccessCtx[S, AuthContext]
  ): List[OperationError]
final case class WriteRules[S, AuthContext] private[marcel] (...):
  def entry(entity: EntityName): Option[WriteRuleEntry[S, AuthContext, ?]]
  def userScopesGrantedBy(rule: AccessRule[S, AuthContext, User, Any]): WriteRules[S, AuthContext]
  def allowsScopeGrants: Boolean
  def gate(
      actor: Option[User],
      authContext: AuthContext,
      skipRowChecks: Boolean = false
  ): WriteRowGate
object WriteRules:
  inline def exhaustive[S, AuthContext](
      inline entries: WriteRuleEntry[S, AuthContext, ?]*
  ): WriteRules[S, AuthContext]
  def unsafe[S, AuthContext](
      entries: WriteRuleEntry[S, AuthContext, ?]*
  ): WriteRules[S, AuthContext]
  def unguarded[S, AuthContext]: WriteRules[S, AuthContext]
trait WriteRowGate:
  def check(
      verb: WriteVerb,
      ed: EntityDef[?],
      subjectRow: EntityInstance,
      state: TypedDb[Any]
  ): List[WriterError]
  def checkUserScopes(row: EntityInstance, state: TypedDb[Any]): List[WriterError]
  def allowsOwnerReassignment: Boolean
  def enforcesRowPolicies: Boolean
object WriteRowGate:
  val directAppend: WriteRowGate
  def missingActor(actor: RefTo[User]): WriteRowGate
  def inactiveActor(actor: RefTo[User]): WriteRowGate
  def notAdmittedActor(actor: RefTo[User]): WriteRowGate
  def bounded(scope: AsyncWriteScope): WriteRowGate
  val system: WriteRowGate
```

