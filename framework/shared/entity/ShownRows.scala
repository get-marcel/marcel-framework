package marcel.entity

import marcel.core.{EntityDef, EntityInstance, Ref}
import marcel.policy.RowReader

/** The rows at the positions that a form sent for its `Patch` fields. */
private[marcel] trait ShownRows:
  /** A path without a position is absent; `None` is a row nothing tells of. */
  def rowsAtPositions[E](
      paths: Set[String],
      entityDef: EntityDef[E],
      ref: Ref,
      current: EntityInstance,
      reader: RowReader
  ): Map[String, Option[EntityInstance]]

private[marcel] object ShownRows:
  object Unplaced extends ShownRows:
    def rowsAtPositions[E](
        paths: Set[String],
        entityDef: EntityDef[E],
        ref: Ref,
        current: EntityInstance,
        reader: RowReader
    ): Map[String, Option[EntityInstance]] = Map.empty
