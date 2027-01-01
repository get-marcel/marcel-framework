# Framework API cheat-sheet: rules (GENERATED — do not edit by hand)

_Writer rules: invariants, write constraints, workflows, temporal rules_

Import: `import marcel.rules.*`

Public signatures extracted by `framework/scripts/gen-api-cheatsheet.py`; private
implementation aliases are expanded to their public types. The index of every area is
`../API-CHEATSHEET.md`.

## `framework/shared/rules/Invariants.scala`
_Cross-entity invariants DSL_

```scala
package marcel.rules

sealed trait GroupKey[K]:
  type B
  def encode(k: K): Option[Json]
  def parent: Option[EntityName]
  def hydrate(key: Json, state: RawDb): Option[B]
object GroupKey:
  type Aux[K, B0] = GroupKey[K] { type B = B0 }
  given refKey[P](using ed: EntityDef[P]): GroupKey.Aux[RefTo[P], P]
  given optRefKey[P](using ed: EntityDef[P]): GroupKey.Aux[Option[RefTo[P]], P]
final class CompiledInvariant[A] private[marcel] (...)
sealed trait InvariantEntry[A]:
  val entity: EntityDef[A]
  val invariants: List[CompiledInvariant[A]]
  type Self <: InvariantEntry[A]
  def message(msg: CopyText[EmptyTuple]): Self = …
  def message(msg: Message): Self = …
  def code(code: String): Self = …
  inline def dependsOn[T](inline ref: A => RefTo[T])(using t: EntityDef[T]): Self
  inline def dependsOnOptional[T](inline ref: A => Option[RefTo[T]])(using
      t: EntityDef[T]
  ): Self
  def dependsOnAll[T](using t: EntityDef[T]): Self = …
final case class AggregateViolation[B](group: B, limit: Long, measured: Long)
final class AggregateEntry[A, B] private[marcel] (...) extends InvariantEntry[A]:
  type Self = AggregateEntry[A, B]
  def message(messageOf: AggregateViolation[B] => Message): AggregateEntry[A, B]
final class InvariantSet private[marcel] (...):
  val isEmpty: Boolean
object InvariantSet:
  val empty: InvariantSet
  def clientSafe(set: InvariantSet, defs: Map[EntityName, EntityDef[?]]): InvariantSet
object Invariant:
  def count[E](using ed: EntityDef[E]): CountPartial[E]
  def sum[E](using ed: EntityDef[E]): SumPartial[E]
  def noOverlap[E](using ed: EntityDef[E]): NoOverlapPartial[E]
  def row[E](message: CopyText[EmptyTuple])(check: (E, TypedDb[Any]) => Boolean)(using
      ed: EntityDef[E]
  ): InvariantEntry[E]
  def row[E](message: Message)(check: (E, TypedDb[Any]) => Boolean)(using
      ed: EntityDef[E]
  ): InvariantEntry[E]
  inline def sameParent[E, P, G](
      inline child: E => Option[RefTo[P]],
      via: P => RefTo[G],
      mustEqual: E => RefTo[G]
  )(using ed: EntityDef[E], pd: EntityDef[P]): InvariantEntry[E]
  inline def sameParent[E, P, G](
      inline child: E => RefTo[P],
      via: P => RefTo[G],
      mustEqual: E => RefTo[G]
  )(using ed: EntityDef[E], pd: EntityDef[P]): InvariantEntry[E]
  def none[E](using ed: EntityDef[E]): InvariantEntry[E]
  final class CountPartial[E] private[marcel] (...):
    def apply[K](groupBy: E => K)(using gk: GroupKey[K]): AggregateBuilder[E, gk.B]
  final class SumPartial[E] private[marcel] (...):
    def apply[K](groupBy: E => K, of: E => Long)(using gk: GroupKey[K]): AggregateBuilder[E, gk.B]
  final class NoOverlapPartial[E] private[marcel] (...):
    def apply[K](key: E => K)(using gk: GroupKey[K]): NoOverlapBuilder[E]
final class AggregateBuilder[E, B] private (...):
  def where(p: E => Boolean): AggregateBuilder[E, B]
  def atMost(limit: Long): AggregateEntry[E, B]
  def atMost(limit: (B, TypedDb[Any]) => Long): AggregateEntry[E, B]
  def atLeast(limit: Long): AggregateEntry[E, B]
  def atLeast(limit: (B, TypedDb[Any]) => Long): AggregateEntry[E, B]
final class NoOverlapBuilder[E] private[marcel] (...):
  def where(p: E => Boolean): NoOverlapBuilder[E]
  def range(intervalOf: E => DateInterval): InvariantEntry[E]
  def range(intervalOf: E => DateTimeInterval): InvariantEntry[E]
object Invariants:
  inline def exhaustive[S](inline entries: InvariantEntry[?]*): InvariantSet
  def unsafe(entries: InvariantEntry[?]*): InvariantSet
  def validate(
      set: InvariantSet,
      defs: Map[EntityName, EntityDef[?]],
      before: TypedDb[Any],
      events: List[Event]
  ): Either[OperationError, Unit]
  def validateState(
      set: InvariantSet,
      db: TypedDb[Any]
  ): Either[OperationError, Unit]
```

## `framework/shared/rules/WriteConstraints.scala`
_Mutation-time domain constraints_

```scala
package marcel.rules

enum MutationVerb:
  case Create, Update, Delete
final case class WriteConstraintMetadata(
    ruleId: String,
    code: String,
    entity: EntityName,
    verbs: Set[MutationVerb],
    fields: Set[String] = Set.empty
)
final case class WriteConstraintContext(
    before: TypedDb[Any],
    after: TypedDb[Any],
    events: List[Event],
    instant: Instant
):
  def touchedRefs[E](
      verbs: Set[MutationVerb] = Set(
        MutationVerb.Create,
        MutationVerb.Update,
        MutationVerb.Delete
      ),
      fields: Set[String] = Set.empty
  )(using entity: EntityDef[E]): Set[RefTo[E]]
  def touchedAfter[E](fields: Set[String] = Set.empty)(using entity: EntityDef[E]): List[E]
final class WriteConstraint private[marcel] (...)
object WriteConstraint:
  def on[E](
      ruleId: String,
      code: String,
      verbs: Set[MutationVerb] = Set(
        MutationVerb.Create,
        MutationVerb.Update,
        MutationVerb.Delete
      ),
      fields: Set[String] = Set.empty
  )(
      check: WriteConstraintContext => Option[Message]
  )(using entity: EntityDef[E]): WriteConstraint
  val accept: Option[Message]
  def reject(message: CopyText[EmptyTuple]): Option[Message]
  def reject(message: Message): Option[Message]
  def rejectFirst[V](violations: IterableOnce[V])(message: V => Message): Option[Message]
  def rejectWhen(condition: Boolean)(message: => Message): Option[Message]
  def rejectUnless(condition: Boolean)(message: => Message): Option[Message]
final class WriteConstraintSet private[marcel] (...):
  def isEmpty: Boolean
object WriteConstraintSet:
  val empty: WriteConstraintSet
  def apply(entries: WriteConstraint*): WriteConstraintSet
object WriteConstraints:
  def registrationErrors(
      set: WriteConstraintSet,
      defs: Map[EntityName, EntityDef[?]]
  ): List[String]
  def validate(
      set: WriteConstraintSet,
      defs: Map[EntityName, EntityDef[?]],
      before: TypedDb[Any],
      events: List[Event]
  ): Either[List[OperationError], Unit]
```

## `framework/shared/rules/workflow.scala`
_Lifecycle state machines_

```scala
package marcel.rules

final case class TransitionDef(name: String, from: String, to: String)
final case class WorkflowDef(
    field: String,
    initial: String,
    transitions: List[TransitionDef],
    terminal: Set[String],
    deletableFrom: Option[Set[String]] = None
):
  lazy val states: Set[String]
  def edgesFor(from: String, to: String): List[TransitionDef]
  def edgeNamed(from: String, to: String, name: String): Option[TransitionDef]
  def endpointsOf(name: String): (Set[String], Set[String])
sealed trait EntityWorkflow[E]:
  def workflowDef: WorkflowDef
  def typed: Transitions[E, ?]
final case class WorkflowTransition[E, Status](
    name: String,
    from: List[Status],
    to: Status,
    access: AccessRule[Any, Any, E, Any],
    guard: (E, AccessCtx[Any, Any]) => Boolean
)
def transition[E, Status](
    name: String,
    from: Status,
    to: Status,
    access: AccessRule[Any, Any, E, Any] = AccessRule.authenticated[Any, E],
    guard: (E, AccessCtx[Any, Any]) => Boolean = Transitions.noGuard[E]
): WorkflowTransition[E, Status]
def transition[E, Status](
    name: String,
    from: List[Status],
    to: Status
): WorkflowTransition[E, Status]
def transition[E, Status](
    name: String,
    from: List[Status],
    to: Status,
    access: AccessRule[Any, Any, E, Any],
    guard: (E, AccessCtx[Any, Any]) => Boolean
): WorkflowTransition[E, Status]
final class Transitions[E, Status] private[marcel] (...) extends EntityWorkflow[E]:
  def typed: Transitions[E, ?]
  def named(name: String): Option[WorkflowTransition[E, Status]]
  def enabled(
      row: E,
      actor: Option[User],
      db: TypedDb[Any]
  ): List[WorkflowTransition[E, Status]]
  def command(name: String)(using
      m: MarcelEntity[E]
  ): CommandSpec[Any, Any, TransitionArgs[E], Unit]
  val workflowDef: WorkflowDef
object Transitions:
  def noGuard[E]: (E, AccessCtx[Any, Any]) => Boolean
  inline def apply[E, Status <: scala.reflect.Enum](inline field: E => Status)(
      initial: Status,
      transitions: WorkflowTransition[E, Status]*
  )(
      terminal: Set[Status] = Set.empty,
      deletableFrom: Option[Set[Status]] = None
  )(using m: Mirror.SumOf[Status]): Transitions[E, Status]
object Workflow:
  def validateState(
      defs: Map[EntityName, EntityDef[?]],
      state: RawDb
  ): Either[String, Unit]
```

## `framework/shared/rules/WorkflowCommands.scala`
_transition.command / transition.draft(id) for a declared transition_

```scala
package marcel.rules

final case class TransitionArgs[E](id: RefTo[E])
object TransitionArgs:
  given [E]: Encoder[TransitionArgs[E]]
  given [E]: Decoder[TransitionArgs[E]]
object WorkflowCommands:
  def draftFor[E, S0](
      ed: EntityDef[E],
      stateMachine: Transitions[E, S0],
      transition: WorkflowTransition[E, S0],
      id: RefTo[E]
  ): EventDraft
  def commandName(entity: EntityName, transitionName: String): CommandName
  def specFor[E, S0](
      ed: EntityDef[E],
      stateMachine: Transitions[E, S0],
      transition: WorkflowTransition[E, S0]
  ): CommandSpec[Any, Any, TransitionArgs[E], Unit]
  def declarationError(
      entity: EntityName,
      workflow: Option[WorkflowDef],
      name: String,
      from: List[String],
      to: String
  ): Option[String]
extension [E, S0](t: WorkflowTransition[E, S0])
  def draft(id: RefTo[E])(using
      m: MarcelEntity[E],
      wf: EntityWorkflow[E]
  ): EventDraft
  def command(using
      m: MarcelEntity[E],
      wf: EntityWorkflow[E]
  ): CommandSpec[Any, Any, TransitionArgs[E], Unit]
```

## `framework/shared/rules/TemporalRules.scala`
_Temporal rules: row-derived timers, offsets, escalation, registration_

```scala
package marcel.rules

trait TemporalField[T]:
  def toInstant(value: T): Option[Instant]
object TemporalField:
  given TemporalField[Instant] with
    def toInstant(value: Instant): Option[Instant]
  given TemporalField[Option[Instant]] with
    def toInstant(value: Option[Instant]): Option[Instant]
final case class TemporalStep[E](offsetMs: Long, drafts: E => List[EventDraft])
object Step:
  def before[E](d: FiniteDuration)(drafts: E => List[EventDraft]): TemporalStep[E]
  def atDeadline[E](drafts: E => List[EventDraft]): TemporalStep[E]
  def after[E](d: FiniteDuration)(drafts: E => List[EventDraft]): TemporalStep[E]
enum AlreadyPast:
  case Skip, FireNow
final class TemporalRule[E] private[marcel] (...):
  def entityName: EntityName
  def desiredRunAt(ref: Ref, inst: EntityInstance): Option[Instant]
  def fire(ref: Ref, inst: EntityInstance): Option[(Instant, List[EventDraft])]
object TemporalRule:
  def at[E](using m: MarcelEntity[E]): AtBuilder[E]
final class AtBuilder[E] private[marcel] (...):
  def apply[T](field: E => T, key: String)(using tf: TemporalField[T]): TemporalRuleBuilder[E]
final class TemporalRuleBuilder[E] private[marcel] (...):
  def minus(d: FiniteDuration): TemporalRuleBuilder[E]
  def plus(d: FiniteDuration): TemporalRuleBuilder[E]
  def onlyWhile(p: E => Boolean): TemporalRuleBuilder[E]
  def withSystemWriteScope(scope: AsyncWriteScope): TemporalRuleBuilder[E]
  def ifAlreadyPast(policy: AlreadyPast): TemporalRuleTerminal[E]
final class TemporalRuleTerminal[E] private[marcel] (...):
  def emit(drafts: E => List[EventDraft]): TemporalRuleGroup
  def escalate(steps: (String, TemporalStep[E])*): TemporalRuleGroup
final class TemporalRuleGroup private[marcel] (...)
final case class TemporalRuleSet[S](rules: List[TemporalRule[?]]):
  def isEmpty: Boolean
  def ruleFor(entity: EntityName, key: String): Option[TemporalRule[?]]
object TemporalRules:
  def empty[S]: TemporalRuleSet[S]
  def of[S](groups: TemporalRuleGroup*): TemporalRuleSet[S]
  def groupKey(entity: EntityName, rowId: String, ruleKey: String): String
  final case class DesiredTimer(
      groupKey: String,
      runAt: Instant,
      ref: Ref,
      ruleKey: String,
      entity: EntityName,
      systemWriteScope: AsyncWriteScope
  )
  def desired(
      rules: TemporalRuleSet[?],
      db: RawDb,
      onlyRefs: Option[Set[Ref]]
  ): List[DesiredTimer]
  def diff(
      desired: List[DesiredTimer],
      jobs: List[TrackedJob]
  ): (List[DesiredTimer], List[TrackedJob])
```

