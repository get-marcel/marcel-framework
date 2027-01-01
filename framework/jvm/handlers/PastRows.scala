package marcel.handlers

import marcel.core.*

import cats.data.NonEmptyList

/** Rows as the sender's tab showed them. */
private[marcel] trait PastRows:
  /** The row at `position`, then after each later change the tab made to it. `current` is the row
    * now. `None` when the log does not hold `position` or cannot rebuild the row.
    */
  def shownSince(
      entityDef: EntityDef[?],
      ref: Ref,
      position: EventId,
      current: Option[EntityInstance]
  ): Option[NonEmptyList[Option[EntityInstance]]]

  /** Rows deleted since `position` that may hold a unique key of `row`. */
  def deletedLike(entityDef: EntityDef[?], row: EntityInstance, position: EventId): List[Ref]
