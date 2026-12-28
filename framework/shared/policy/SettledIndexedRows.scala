package marcel.policy

import marcel.core.{EntityDef, EntityInstance, EntityRecord, Ref, UniqueKey}
import marcel.read.{EntityRows, GroupedRows, IndexedRows, RowCondition, RowGrouping}

import io.circe.Json

import scala.collection.immutable.AbstractMap
import scala.collection.mutable

/** The rows that `isReadable` lets through. A row is checked when first found and keeps that
  * verdict. A read of every row settles them all, and holds the readable ones in memory.
  */
private[policy] final class SettledIndexedRows(
    rows: IndexedRows,
    isReadable: EntityInstance => Boolean
) extends AbstractMap[Ref, EntityInstance]
    with IndexedRows:
  // Both change under the lock of this object, as reads may race.
  private val verdicts = mutable.HashMap.empty[Ref, Boolean]
  private var settled = Option.empty[Map[Ref, EntityInstance]]

  private def whole: Map[Ref, EntityInstance] = synchronized {
    settled.getOrElse {
      val readable =
        rows.filter((ref, row) => verdicts.get(ref).fold(isReadable(row))(identity))
      settled = Some(readable)
      verdicts.clear()
      readable
    }
  }

  private def isLetThrough(ref: Ref, row: EntityInstance): Boolean = synchronized {
    settled.fold(verdicts.getOrElseUpdate(ref, isReadable(row)))(_.contains(ref))
  }

  private def letThrough(found: List[(Ref, EntityInstance)]): List[(Ref, EntityInstance)] =
    found.filter(isLetThrough(_, _))

  def get(ref: Ref): Option[EntityInstance] = rows.get(ref).filter(isLetThrough(ref, _))

  def iterator: Iterator[(Ref, EntityInstance)] = whole.iterator

  override def size: Int = whole.size

  override def knownSize: Int = -1

  override def isEmpty: Boolean = whole.isEmpty

  def updated[V >: EntityInstance](ref: Ref, row: V): Map[Ref, V] = whole.updated(ref, row)

  def removed(ref: Ref): Map[Ref, EntityInstance] = whole.removed(ref)

  def candidates(condition: RowCondition[?]): List[(Ref, EntityInstance)] =
    letThrough(rows.candidates(condition))

  def holding(key: UniqueKey, values: List[Json]): List[(Ref, EntityInstance)] =
    letThrough(rows.holding(key, values))

  def isReference(field: String): Boolean = rows.isReference(field)

  def referencing(field: String, target: Ref): List[(Ref, EntityInstance)] =
    letThrough(rows.referencing(field, target))

  def newestFirst: Option[Iterator[(Ref, EntityInstance)]] =
    rows.newestFirst.map(_.filter(isLetThrough(_, _)))

  def undecoded: List[(Ref, EntityInstance)] = letThrough(rows.undecoded)

  def decodedCount: Int = size - undecoded.size

  def sharing(key: UniqueKey)(visitAll: => Option[(Ref, Ref)]): Option[(Ref, Ref)] = visitAll

  def decoded[A](definition: EntityDef[A])(
      decode: => List[EntityRecord[A]]
  ): List[EntityRecord[A]] = EntityRows.all(definition, whole)

  def grouped[A](grouping: RowGrouping[A]): Option[GroupedRows[A]] = None
