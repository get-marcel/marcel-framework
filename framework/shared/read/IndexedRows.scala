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

  /** The rows that do not decode. Only a migration that is still to run can leave any. */
  def undecoded: List[(Ref, EntityInstance)]

  /** Two rows that hold the same values in the fields of `key`. Raises for a version that its table
    * does not hold yet.
    */
  def sharing(key: UniqueKey): Option[(Ref, Ref)]

  /** The result of an earlier `decode` of these rows with `definition`, or of this one. */
  def decoded[A](definition: EntityDef[A])(
      decode: => List[EntityRecord[A]]
  ): List[EntityRecord[A]]
