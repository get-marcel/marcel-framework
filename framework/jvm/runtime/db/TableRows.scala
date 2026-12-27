package marcel.runtime.db

import marcel.core.*
import marcel.read.{IndexedRows, RowCondition}

import io.circe.Json

import java.nio.charset.StandardCharsets.UTF_8
import java.util.Arrays
import scala.annotation.tailrec
import scala.collection.immutable.AbstractMap

/** One version of an entity's rows. The entity's table holds the newest published version, and
  * every other version holds its difference from a neighbor: an unpublished one the rows it
  * changed, and an old one the rows as they were before the table moved on. So a version stays
  * readable for as long as something refers to it, with no database transaction held open between
  * two reads.
  *
  * Every change makes a new object, and a version never changes what it reads as.
  */
private[marcel] final class TableRows private (
    table: EntityTableReader,
    @volatile private var place: TableRows.Place,
    val isCommitted: Boolean
) extends AbstractMap[Ref, EntityInstance]
    with IndexedRows:
  import TableRows.*

  @tailrec def get(ref: Ref): Option[EntityInstance] =
    nearestTo(ref) match
      case Right(row) => row
      case Left((rows, rowsPlace)) =>
        val stored = table.find(ref)
        // The table may have moved on before it was read.
        if rows.place eq rowsPlace then stored else get(ref)

  /** The row, when a version holds it, or else the version whose table row answers. */
  @tailrec private def nearestTo(ref: Ref): Either[(TableRows, Place), Option[EntityInstance]] =
    val current = place
    current.changes.get(ref) match
      case Some(row) => Right(row)
      case None =>
        current match
          case Place.Beside(neighbor, _) => neighbor.nearestTo(ref)
          case Place.InTable | Place.Moving(_) => Left((this, current))

  override def contains(ref: Ref): Boolean = get(ref).isDefined

  def updated[V >: EntityInstance](ref: Ref, instance: V): Map[Ref, V] =
    changedBy(ref, Some(instance.asInstanceOf[EntityInstance]))

  def removed(ref: Ref): Map[Ref, EntityInstance] =
    if contains(ref) then changedBy(ref, None) else this

  private def changedBy(ref: Ref, row: Option[EntityInstance]): TableRows =
    place match
      case Place.Beside(neighbor, changes) if !isCommitted =>
        version(Place.Beside(neighbor, changes.updated(ref, row)), isCommitted = false)
      case _ => version(Place.Beside(this, Map(ref -> row)), isCommitted = false)

  private def version(place: Place, isCommitted: Boolean): TableRows =
    TableRows(table, place, isCommitted)

  /** The same rows, for a committed state: later changes make their own version beside it. */
  def committed: TableRows = if isCommitted then this else version(place, isCommitted = true)

  /** The rows in ref order, read a page at a time. */
  def iterator: Iterator[(Ref, EntityInstance)] = pages(_.page(_, _))(identity)

  override def keysIterator: Iterator[Ref] = pages(_.refPage(_, _))(_ => ()).map(_._1)

  override def keySet: Set[Ref] = keysIterator.toSet

  private def pages[A](
      readPage: (EntityTableReader.Snapshot, Option[Ref], Int) => List[(Ref, A)]
  )(valueOf: EntityInstance => A): Iterator[(Ref, A)] =
    Iterator
      .unfold(Option(Option.empty[Ref])) {
        _.map { after =>
          inTable { (snapshot, changes) =>
            val stored = readPage(snapshot, after, RowsPerPage)
            val last = Option.when(stored.size == RowsPerPage)(stored.last._1)
            val changed = changes.toList.collect {
              case (ref, Some(row))
                  if after.forall(refOrder.lt(_, ref)) && last.forall(refOrder.lteq(ref, _)) =>
                ref -> valueOf(row)
            }
            val page =
              (stored.filterNot((ref, _) => changes.contains(ref)) ++ changed)
                .sortBy(_._1)(using refOrder)
            (page, last.map(Some(_)))
          }
        }
      }
      .flatten

  override def isEmpty: Boolean = size == 0

  override lazy val size: Int =
    inTable { (snapshot, changes) =>
      snapshot.count + changes.iterator.map((ref, row) => row.size - snapshot.find(ref).size).sum
    }

  override def knownSize: Int = -1

  def candidates(condition: RowCondition[?]): List[(Ref, EntityInstance)] =
    selected(_.meeting(condition))(_ => true)

  def referencing(field: String, target: Ref): List[(Ref, EntityInstance)] =
    if !table.isReference(field) then Nil
    else
      selected(_.referencing(field, target))(
        _.get(field).flatMap(_.asString).contains(target.value)
      )

  def holding(key: UniqueKey, values: List[Json]): List[(Ref, EntityInstance)] =
    selected(_.holding(key, values))(_ => true)

  private def selected(select: EntityTableReader.Snapshot => List[(Ref, EntityInstance)])(
      isChangedRowSelected: EntityInstance => Boolean
  ): List[(Ref, EntityInstance)] =
    inTable { (snapshot, changes) =>
      select(snapshot).filterNot((ref, _) => changes.contains(ref)) ++
        changes.collect { case (ref, Some(row)) if isChangedRowSelected(row) => ref -> row }
    }

  /** Runs `read` on one snapshot of the table, with the changes that turn it into this version. */
  @tailrec private def inTable[A](read: (EntityTableReader.Snapshot, Changes) => A): A =
    val (rows, rowsPlace, changes) = distance(Map.empty)
    // A move marks its version before it writes, so a snapshot taken here precedes a later one.
    val found =
      table.inSnapshot(snapshot => Option.when(rows.place eq rowsPlace)(read(snapshot, changes)))
    found match
      case Some(result) => result
      case None => inTable(read)

  /** The nearest version the table can answer for, and the changes from it to this one. */
  @tailrec private def distance(nearer: Changes): (TableRows, Place, Changes) =
    val current = place
    val changes = if nearer.isEmpty then current.changes else current.changes ++ nearer
    current match
      case Place.Beside(neighbor, _) => neighbor.distance(changes)
      case Place.InTable | Place.Moving(_) => (this, current, changes)

  /** Whether the table still has to be moved to this version. */
  def isAhead: Boolean = place match
    case Place.Beside(_, _) => true
    case Place.InTable | Place.Moving(_) => false

  /** Marks the start of the write that makes the table hold this version, and returns the rows to
    * write. Every version reads the same before the write, after it, and when it fails.
    */
  def startMove(): Changes = place match
    case Place.Beside(previous, changes) if previous.place == Place.InTable =>
      val undone = changes.keysIterator.map(ref => ref -> previous.get(ref)).toMap
      place = Place.Moving(changes)
      previous.place = Place.Beside(this, undone)
      changes
    case _ =>
      throw IllegalStateException(s"${table.name} does not hold the version before this one")

  /** Call once the write that [[startMove]] announced is committed. */
  def finishMove(): Unit = place = Place.InTable

private[marcel] object TableRows:
  type Changes = Map[Ref, Option[EntityInstance]]

  private val RowsPerPage = 500

  // SQLite orders text by its UTF-8 bytes.
  private val refOrder: Ordering[Ref] = (left, right) =>
    Arrays.compareUnsigned(left.value.getBytes(UTF_8), right.value.getBytes(UTF_8))

  private enum Place:
    case InTable

    /** The table may or may not hold `written` already. */
    case Moving(written: Changes)
    case Beside(neighbor: TableRows, difference: Changes)

    def changes: Changes = this match
      case InTable => Map.empty
      case Moving(written) => written
      case Beside(_, difference) => difference

  /** The rows the table holds now. */
  def stored(table: EntityTableReader): TableRows =
    TableRows(table, Place.InTable, isCommitted = true)

  /** A committed version of an entity whose table is still empty. */
  def first(table: EntityTableReader, rows: Map[Ref, EntityInstance]): TableRows =
    TableRows(
      table,
      Place.Beside(stored(table), rows.view.mapValues(Some(_)).toMap),
      isCommitted = true
    )
