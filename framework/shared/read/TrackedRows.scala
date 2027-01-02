package marcel.read

import marcel.core.{EntityInstance, Ref}

import scala.collection.immutable.AbstractMap

/** The `rows` of one entity, reporting what is read from them: `onRow` for a lookup by ref, found
  * or not, and `onEveryRow` for any other read. Only [[EntityRows]] looks for this type.
  */
private[marcel] final class TrackedRows(
    rows: Map[Ref, EntityInstance],
    onRow: Ref => Unit,
    onEveryRow: () => Unit
) extends AbstractMap[Ref, EntityInstance]:

  /** The rows themselves. Reads of them are not reported, so this counts as reading every row. */
  def everyRow: Map[Ref, EntityInstance] =
    onEveryRow()
    rows

  /** The rows themselves. Reads of them are not reported, so this is only for an answer that
    * depends on the row at `ref` alone.
    */
  def rowsReadAt(ref: Ref): Map[Ref, EntityInstance] =
    onRow(ref)
    rows

  def get(ref: Ref): Option[EntityInstance] =
    onRow(ref)
    rows.get(ref)

  def absent(refs: Set[Ref]): Set[Ref] =
    refs.foreach(onRow)
    EntityRows.absent(rows, refs)

  def iterator: Iterator[(Ref, EntityInstance)] = everyRow.iterator

  override def keysIterator: Iterator[Ref] = everyRow.keysIterator

  override def keySet: Set[Ref] = everyRow.keySet

  override def size: Int = everyRow.size

  override def knownSize: Int = -1

  override def isEmpty: Boolean = everyRow.isEmpty

  def updated[V >: EntityInstance](ref: Ref, row: V): Map[Ref, V] = everyRow.updated(ref, row)

  def removed(ref: Ref): Map[Ref, EntityInstance] = everyRow.removed(ref)
