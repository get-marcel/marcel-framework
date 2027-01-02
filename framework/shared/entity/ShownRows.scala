package marcel.entity

import marcel.core.{EntityDef, EntityInstance, Ref}
import marcel.policy.RowReader

/** Finds the row that a form field showed from the position the form sent. */
private[marcel] trait ShownRows:
  /** `None` when `path` has no position, `Some(None)` when its row cannot be told. */
  def lastShown[E](
      path: String,
      entityDef: EntityDef[E],
      ref: Ref,
      current: EntityInstance,
      reader: RowReader
  ): Option[Option[EntityInstance]]

private[marcel] object ShownRows:
  object Unplaced extends ShownRows:
    def lastShown[E](
        path: String,
        entityDef: EntityDef[E],
        ref: Ref,
        current: EntityInstance,
        reader: RowReader
    ): Option[Option[EntityInstance]] = None
