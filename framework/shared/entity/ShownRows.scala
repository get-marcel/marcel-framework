package marcel.entity

import marcel.core.{EntityDef, EntityInstance, Ref}
import marcel.policy.RowReader

/** What the log tells of a row at the position where a form showed it. */
private[marcel] enum ShownRow:
  case Found(row: EntityInstance)
  case Untold

private[marcel] trait ShownRows:
  /** Leaves out each path that has no position, whose patch must say what it saw. */
  def rowsShown[E](
      paths: Set[String],
      entityDef: EntityDef[E],
      ref: Ref,
      current: EntityInstance,
      reader: RowReader
  ): Map[String, ShownRow]

private[marcel] object ShownRows:
  object Unplaced extends ShownRows:
    def rowsShown[E](
        paths: Set[String],
        entityDef: EntityDef[E],
        ref: Ref,
        current: EntityInstance,
        reader: RowReader
    ): Map[String, ShownRow] = Map.empty
