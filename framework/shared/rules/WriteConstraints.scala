package marcel.rules

import marcel.core.*
import marcel.read.*
import marcel.write.*

import java.time.Instant
import marcel.i18n.{CopyText, FrameworkCopy, Message}

/** Mutation kinds a [[WriteConstraint]] can own. They are metadata as well as an evaluation filter:
  * a constraint is skipped when its target entity was not touched by one of these mutations.
  */
enum MutationVerb:
  case Create, Update, Delete

/** Stable, inspectable ownership metadata for a writer-level domain rule. Predicate bodies remain
  * ordinary app code; the contract synchronizer only needs these constants.
  */
final case class WriteConstraintMetadata(
    ruleId: String,
    code: String,
    entity: EntityName,
    verbs: Set[MutationVerb],
    fields: Set[String] = Set.empty
):
  require(ruleId.nonEmpty, "write constraint ruleId must not be empty")
  require(code.nonEmpty, "write constraint code must not be empty")
  require(verbs.nonEmpty, "write constraint verbs must not be empty")

/** The authoritative view supplied to a write constraint for one candidate transaction.
  *
  * `before` and `after` are the projections immediately around the whole atomic batch. `instant` is
  * captured once by the origin and is the same timestamp stored in every event envelope in the
  * batch. Constraints are evaluated only for new appends — never while replaying historical events
  * and never by boot-state validation.
  */
final case class WriteConstraintContext(
    before: TypedDb[Any],
    after: TypedDb[Any],
    events: List[Event],
    instant: Instant
):
  /** Refs of `E` touched by the selected mutation kinds in this candidate batch. */
  def touchedRefs[E](
      verbs: Set[MutationVerb] = Set(
        MutationVerb.Create,
        MutationVerb.Update,
        MutationVerb.Delete
      ),
      fields: Set[String] = Set.empty
  )(using entity: EntityDef[E]): Set[RefTo[E]] =
    events.iterator.flatMap {
      case Event.EntityCreated(_, name, ref, _, _)
          if name == entity.name && verbs(MutationVerb.Create) =>
        Some(RefTo[E](ref.value))
      case Event.FieldUpdated(_, name, ref, data, _, _)
          if name == entity.name && verbs(MutationVerb.Update) &&
            (fields.isEmpty || data.keySet.exists(fields)) =>
        Some(RefTo[E](ref.value))
      case Event.EntityDeleted(_, name, ref, _)
          if name == entity.name && verbs(MutationVerb.Delete) =>
        Some(RefTo[E](ref.value))
      case _ => None
    }.toSet

  /** Post-batch rows of `E` that this transaction created or updated. Deleted rows are absent. */
  def touchedAfter[E](fields: Set[String] = Set.empty)(using entity: EntityDef[E]): List[E] =
    touchedRefs[E](Set(MutationVerb.Create, MutationVerb.Update), fields).toList.flatMap(
      after.view[E].find
    )

/** One non-bypassable mutation-time domain rule. Construct with [[WriteConstraint.on]]. */
final class WriteConstraint private[marcel] (
    val metadata: WriteConstraintMetadata,
    private[marcel] val evaluate: WriteConstraintContext => Option[Message]
)

object WriteConstraint:

  /** Declare a rule for one entity. Return [[reject]] / [[rejectFirst]] / [[rejectWhen]] /
    * [[rejectUnless]] to reject the whole candidate batch, or [[accept]] to let it through. The
    * sentence is a definition from the app's copy manifest; the framework supplies the stable error
    * code from `metadata`.
    */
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
  )(using entity: EntityDef[E]): WriteConstraint =
    new WriteConstraint(
      WriteConstraintMetadata(ruleId, code, entity.name, verbs, fields),
      check
    )

  /** The batch is fine. Spelled out rather than `None` so a check reads as a decision. */
  val accept: Option[Message] = None

  /** Reject the batch with this sentence, declared in the app's copy manifest. */
  def reject(message: CopyText[EmptyTuple]): Option[Message] = Some(Message(message))

  def reject(message: Message): Option[Message] = Some(message)

  /** Reject the batch when there is any violation, with a sentence filled from the first one in the
    * order given. Accept it when there is none. A violation is whatever the sentence needs, such as
    * a limit and the amount over it. Whoever is refused reads the sentence, so take from the
    * violation only what they may see.
    */
  def rejectFirst[V](violations: IterableOnce[V])(message: V => Message): Option[Message] =
    violations.iterator.nextOption().map(message)

  /** Reject the batch when `condition` holds, accept it otherwise. */
  def rejectWhen(condition: Boolean)(message: => Message): Option[Message] =
    Option.when(condition)(message)

  /** Reject the batch unless `condition` holds. */
  def rejectUnless(condition: Boolean)(message: => Message): Option[Message] =
    Option.unless(condition)(message)

/** JVM apps register a literal set from `MarcelApp.writeConstraints`. The type lives in shared so
  * the writer chokepoint remains one cross-built implementation; app constraint declarations stay
  * under `jvm/` and are therefore not shipped to Scala.js.
  */
final class WriteConstraintSet private[marcel] (val entries: List[WriteConstraint]):
  def isEmpty: Boolean = entries.isEmpty

object WriteConstraintSet:
  val empty: WriteConstraintSet = new WriteConstraintSet(Nil)

  def apply(entries: WriteConstraint*): WriteConstraintSet =
    val values = entries.toList
    val duplicateIds = values.groupBy(_.metadata.ruleId).collect {
      case (id, found) if found.sizeIs > 1 => id
    }
    require(
      duplicateIds.isEmpty,
      s"duplicate write constraint rule id(s): ${duplicateIds.toList.sorted.mkString(", ")}"
    )
    new WriteConstraintSet(values)

object WriteConstraints:

  /** Boot-time registry validation. Constraint metadata must target an app-owned registered entity;
    * otherwise a typo silently disables the rule, while a system target can veto framework-owned
    * job/auth bookkeeping and deadlock the runtime.
    */
  def registrationErrors(
      set: WriteConstraintSet,
      defs: Map[EntityName, EntityDef[?]]
  ): List[String] =
    set.entries.flatMap { entry =>
      val metadata = entry.metadata
      defs.get(metadata.entity) match
        case None =>
          Some(
            s"write constraint '${metadata.ruleId}' targets unknown entity " +
              s"'${metadata.entity.value}'"
          )
        case Some(entity) if entity.system =>
          Some(
            s"write constraint '${metadata.ruleId}' targets system entity " +
              s"'${metadata.entity.value}'"
          )
        case Some(_) => None
    }.distinct

  /** Evaluate relevant constraints against the candidate post-state. Throws from app predicates are
    * converted to a deterministic rejection; they never escape as an unpersisted runtime 500.
    */
  def validate(
      set: WriteConstraintSet,
      defs: Map[EntityName, EntityDef[?]],
      before: TypedDb[Any],
      events: List[Event]
  ): Either[List[OperationError], Unit] =
    if set.isEmpty || events.isEmpty then Right(())
    else
      val relevant = set.entries.filter(entry => events.exists(touches(entry.metadata, _)))
      if relevant.isEmpty then Right(())
      else
        val after = events.foldLeft(before.rawDb)(Projection.applyEvent(_, _, defs))
        val instant = events.head.envelope.t
        val context = WriteConstraintContext(before, before.withRows(after), events, instant)
        val errors = relevant.flatMap(entry => evaluate(entry, context))
        Either.cond(errors.isEmpty, (), errors)

  private def touches(metadata: WriteConstraintMetadata, event: Event): Boolean = event match
    case Event.EntityCreated(_, entity, _, _, _) =>
      entity == metadata.entity && metadata.verbs(MutationVerb.Create)
    case Event.FieldUpdated(_, entity, _, data, _, _) =>
      entity == metadata.entity && metadata.verbs(MutationVerb.Update) &&
      (metadata.fields.isEmpty || data.keySet.exists(metadata.fields))
    case Event.EntityDeleted(_, entity, _, _) =>
      entity == metadata.entity && metadata.verbs(MutationVerb.Delete)
    case _ => false

  private def evaluate(
      entry: WriteConstraint,
      context: WriteConstraintContext
  ): Option[OperationError] =
    AppCodeFailure.caught(entry.evaluate(context)) match
      case Right(rejection) =>
        rejection.map(message =>
          OperationError.Conflict(
            field = None,
            code = entry.metadata.code,
            message = message,
            detail = Some(s"write constraint '${entry.metadata.ruleId}' rejected the batch")
          )
        )
      case Left(error) =>
        Some(
          OperationError.Conflict(
            field = None,
            code = FrameworkErrors.WriteConstraintThrew,
            message = Message(FrameworkCopy.writeConstraintThrew),
            detail = Some(
              s"${entry.metadata.ruleId}: ${error.getClass.getSimpleName}: " +
                Option(error.getMessage).getOrElse("-")
            )
          )
        )
