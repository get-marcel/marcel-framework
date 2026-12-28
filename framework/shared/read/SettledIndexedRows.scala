package marcel.read

import marcel.core.{EntityDef, EntityInstance, EntityRecord, Ref, UniqueKey}

import io.circe.Json

import scala.collection.immutable.{AbstractMap, HashMap}

/** The rows that `isReadable` lets through. A row is checked when first found and keeps that
  * verdict. A read of every row settles them all, and holds the readable ones in memory.
  */
private[read] final class SettledIndexedRows(
    rows: IndexedRows,
    isReadable: EntityInstance => Boolean
) extends AbstractMap[Ref, EntityInstance]
    with IndexedRows:
  import SettledIndexedRows.Progress

  // Mutable, as verdicts come with the reads; locked, as reads may race.
  private var progress: Progress = Progress.Checked(HashMap.empty)

  /** The readable rows, once a read has settled them all. */
  def settled: Option[Map[Ref, EntityInstance]] = synchronized {
    progress match
      case Progress.Whole(readable) => Some(readable)
      case Progress.Checked(_) => None
  }

  private def whole: Map[Ref, EntityInstance] = synchronized {
    progress match
      case Progress.Whole(readable) => readable
      case Progress.Checked(verdicts) =>
        val readable = rows.filter((ref, row) => verdicts.getOrElse(ref, isReadable(row)))
        progress = Progress.Whole(readable)
        readable
  }

  private def isLetThrough(ref: Ref, row: EntityInstance): Boolean = synchronized {
    progress match
      case Progress.Whole(readable) => readable.contains(ref)
      case Progress.Checked(verdicts) =>
        verdicts.getOrElse(
          ref, {
            val verdict = isReadable(row)
            progress = Progress.Checked(verdicts.updated(ref, verdict))
            verdict
          }
        )
  }

  private def letThrough(found: List[(Ref, EntityInstance)]): List[(Ref, EntityInstance)] =
    found.filter(isLetThrough(_, _))

  def get(ref: Ref): Option[EntityInstance] =
    settled.fold(rows.get(ref).filter(isLetThrough(ref, _)))(_.get(ref))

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

  def mayDifferFrom(other: Map[Ref, EntityInstance]): Option[Set[Ref]] = None

  def absent(refs: Set[Ref]): Set[Ref] = refs.filterNot(contains)

  def foundBy[K](lookup: RowLookup[K], key: K): Option[List[(Ref, EntityInstance)]] =
    rows.foundBy(lookup, key).map(letThrough)

  def newestFirst: Option[Iterator[(Ref, EntityInstance)]] =
    rows.newestFirst.map(_.filter(isLetThrough(_, _)))

  def undecoded: List[(Ref, EntityInstance)] = letThrough(rows.undecoded)

  def decodedCount: Int = size - undecoded.size

  def sharing(key: UniqueKey)(visitAll: => Option[(Ref, Ref)]): Option[(Ref, Ref)] = visitAll

  def decoded[A](definition: EntityDef[A])(
      decode: => List[EntityRecord[A]]
  ): List[EntityRecord[A]] = EntityRows.all(definition, whole)

  def grouped[A](grouping: RowGrouping[A]): Option[GroupedRows[A]] = None

private object SettledIndexedRows:
  enum Progress:
    /** The verdicts of the rows found so far. */
    case Checked(verdicts: HashMap[Ref, Boolean])
    case Whole(readable: Map[Ref, EntityInstance])
