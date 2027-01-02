package marcel.handlers

import marcel.core.*

import cats.data.NonEmptyList

/** Rows as the sender's tab showed them. */
private[marcel] trait PastRows:
  /** `None` when the log has no such row at `position`, or cannot tell. */
  def rowAt(
      entityDef: EntityDef[?],
      ref: Ref,
      position: EventId,
      current: EntityInstance
  ): Option[EntityInstance]

  /** At `position`, then after each later change by the tab, if the log tells. */
  def shownSince(
      entityDef: EntityDef[?],
      ref: Ref,
      position: EventId,
      current: Option[EntityInstance]
  ): Option[NonEmptyList[Option[EntityInstance]]]

  /** Rows the tab showed, deleted since, that may hold a key of `row`. */
  def deletedLike(entityDef: EntityDef[?], row: EntityInstance, position: EventId): List[Ref]
