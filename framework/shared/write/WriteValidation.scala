package marcel.write

import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.*

/** The one batch validation every write path runs: structure and row-level write authorization
  * (`gate`), uniqueness, invariants, then write constraints. A rejection carries the errors of the
  * first stage that fails. Every db a rule receives sits at `state`'s basis.
  */
object WriteValidation:

  def validateAll(
      defs: Map[EntityName, EntityDef[?]],
      invariants: InvariantSet,
      constraints: WriteConstraintSet,
      state: TypedDb[Any],
      events: List[Event],
      gate: WriteRowGate,
      allowSystemEntities: Boolean = false,
      registry: ScopeRegistry[Any] = ScopeRegistry.empty
  ): Either[List[OperationError], Unit] =
    Writer
      .validateBatchErrors(defs, state, events, allowSystemEntities, gate, registry)
      .left
      .map(_.map(_.toOperationError))
      .flatMap(_ => Uniqueness.validate(defs, state.rawDb, events).left.map(List(_)))
      .flatMap(_ => Invariants.validate(invariants, defs, state, events).left.map(List(_)))
      .flatMap(_ => WriteConstraints.validate(constraints, defs, state, events))
