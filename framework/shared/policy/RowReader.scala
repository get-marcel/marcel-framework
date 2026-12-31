package marcel.policy

import marcel.core.EntityDef

private[marcel] trait RowReader:
  def canRead[E](entityDef: EntityDef[E], row: E): Boolean

private[marcel] object RowReader:
  /** For a db that already holds only what its viewer may read. */
  object EveryRow extends RowReader:
    def canRead[E](entityDef: EntityDef[E], row: E): Boolean = true
