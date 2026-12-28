package marcel.read

import marcel.core.{EntityDef, EntityInstance, EntityRecord, Ref, UniqueKey}

import io.circe.Json

/** The rows of one entity, when they can find some of them without visiting them all. Only
  * [[EntityRows]] looks for this type.
  */
private[marcel] trait IndexedRows extends Map[Ref, EntityInstance]:

  /** Every row that meets `condition`, and perhaps others: the caller tests each one. */
  def candidates(condition: RowCondition[?]): List[(Ref, EntityInstance)]

  /** Every row that holds `values` in the fields of `key`, compared as [[UniqueKey]] says. */
  def holding(key: UniqueKey, values: List[Json]): List[(Ref, EntityInstance)]

  def isReference(field: String): Boolean

  /** The rows whose reference `field` points at `target`. */
  def referencing(field: String, target: Ref): List[(Ref, EntityInstance)]

  /** The rows that do not decode, as [[encodedInstance]] tells. Boot refuses a state with any. */
  def undecoded: List[(Ref, EntityInstance)]

  def decodedCount: Int

  /** Two rows that hold the same values in the fields of `key`. Without an index over exactly these
    * rows, it is the result of `visitAll`.
    */
  def sharing(key: UniqueKey)(visitAll: => Option[(Ref, Ref)]): Option[(Ref, Ref)]

  /** The result of an earlier `decode` of these rows with `definition`, or of this one. */
  def decoded[A](definition: EntityDef[A])(
      decode: => List[EntityRecord[A]]
  ): List[EntityRecord[A]]

  /** Whether the rows are indexed by the groups of `grouping`, as the methods below need. */
  def isGrouped(grouping: RowGrouping[?]): Boolean

  /** Every group with a row. */
  def groups(grouping: RowGrouping[?]): Set[Json]

  /** The sum of what the rows give each of `groups`; one that is absent has a sum of zero. */
  def totals(grouping: RowGrouping.Measured, groups: Set[Json]): Map[Json, Long]

  def periods(grouping: RowGrouping.Timed, groups: Set[Json]): Map[Json, List[RowPeriod]]
