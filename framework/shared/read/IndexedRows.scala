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

  /** Every ref whose row is not the same in `other`, and perhaps others: the caller compares the
    * rows of each one. `None` when only a visit of every row can tell.
    */
  def mayDifferFrom(other: Map[Ref, EntityInstance]): Option[Set[Ref]]

  /** Those of `refs` that no row has. */
  def absent(refs: Set[Ref]): Set[Ref]

  /** The rows that `key` finds. Throws when no index holds the keys of `lookup`. */
  def foundBy[K](lookup: RowLookup[K], key: K): List[(Ref, EntityInstance)]

  /** The rows in [[latestWindowOrder]], read as the iterator goes on; `None` when no index holds
    * that order.
    */
  def newestFirst: Option[Iterator[(Ref, EntityInstance)]]

  /** The rows that do not decode, or whose fields do not fit their columns, as [[StoredField]]
    * tells. Boot refuses a state with any.
    */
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

  /** The groups of these rows, when an index holds them. */
  def grouped[A](grouping: RowGrouping[A]): Option[GroupedRows[A]]
