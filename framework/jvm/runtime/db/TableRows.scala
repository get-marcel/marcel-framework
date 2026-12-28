package marcel.runtime.db

import marcel.core.*
import marcel.read.{IndexedRows, RowCondition, RowGrouping, RowPeriod, RowPlace}

import io.circe.Json

import java.lang.ref.{ReferenceQueue, WeakReference}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.Arrays
import scala.annotation.tailrec
import scala.collection.immutable.{AbstractMap, HashMap}
import scala.util.Try

/** One immutable version of an entity's rows, read from the entity's table. While something holds a
  * version it reads the same, and it keeps in memory at most one row for each ref that differs from
  * the table.
  */
private[marcel] final class TableRows private (
    private val source: TableRows.Source,
    initial: TableRows.Place
) extends AbstractMap[Ref, EntityInstance]
    with IndexedRows:
  import TableRows.*

  private val link = Link(this, source.unheld, initial)

  // Memos: a race computes them twice, and a lock here could stall a read.
  @volatile private var countedSize = Option.empty[Int]
  @volatile private var countedDecoded = Option.empty[Int]
  @volatile private var decodedRows =
    Map.empty[EntityDef[?], WeakReference[List[EntityRecord[?]]]]

  def get(ref: Ref): Option[EntityInstance] = link.find(ref, source.table)

  override def contains(ref: Ref): Boolean = get(ref).isDefined

  def updated[V >: EntityInstance](ref: Ref, instance: V): Map[Ref, V] = instance match
    case EntityRow(row) => changedBy(ref, Some(row))
    case other => HashMap.from[Ref, V](this).updated(ref, other)

  // The inherited one copies every row into a plain map.
  override def concat[V >: EntityInstance](suffix: IterableOnce[(Ref, V)]): Map[Ref, V] =
    suffix.iterator.foldLeft[Map[Ref, V]](this)(_ + _)

  def removed(ref: Ref): Map[Ref, EntityInstance] =
    if contains(ref) then changedBy(ref, None) else this

  private def changedBy(ref: Ref, row: Option[EntityInstance]): TableRows =
    val place = link.place match
      case Place.Ahead(base, changes, false) =>
        Place.Ahead(base, changes.updated(ref, row), isCommitted = false)
      case _ => Place.Ahead(this, HashMap(ref -> row), isCommitted = false)
    TableRows(source, place)

  def isCommitted: Boolean = link.place match
    case Place.Ahead(_, _, isCommitted) => isCommitted
    case Place.InTable | Place.Moving(_) | Place.Behind(_, _) => true

  /** The same rows, for a committed state: later changes make a version of their own. */
  def asCommitted: TableRows = link.place match
    case Place.Ahead(base, changes, false) =>
      TableRows(source, Place.Ahead(base, changes, isCommitted = true))
    case _ => this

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

  override def size: Int = countedSize.getOrElse {
    val counted = inTable { (snapshot, changes) =>
      snapshot.count + changes.iterator.map((ref, row) => row.size - snapshot.find(ref).size).sum
    }
    countedSize = Some(counted)
    counted
  }

  override def knownSize: Int = -1

  def candidates(condition: RowCondition[?]): List[(Ref, EntityInstance)] =
    selected(_.meeting(condition))(_ => true)

  def referencing(field: String, target: Ref): List[(Ref, EntityInstance)] =
    selected(_.referencing(field, target))(
      _.get(field).flatMap(_.asString).contains(target.value)
    )

  def holding(key: UniqueKey, values: List[Json]): List[(Ref, EntityInstance)] =
    selected(_.holding(key, values))(_ => true)

  def undecoded: List[(Ref, EntityInstance)] =
    selected(_.undecoded)(!source.table.decodes(_))

  def decodedCount: Int = countedDecoded.getOrElse {
    val counted = size - undecoded.size
    countedDecoded = Some(counted)
    counted
  }

  def sharing(key: UniqueKey)(visitAll: => Option[(Ref, Ref)]): Option[(Ref, Ref)] =
    inTable((snapshot, changes) => Option.when(changes.isEmpty)(snapshot.sharing(key)))
      .getOrElse(visitAll)

  def isGrouped(grouping: RowGrouping[?]): Boolean = source.table.isGrouped(grouping)

  def groups(grouping: RowGrouping[?]): Set[Json] =
    val (stored, changed) = grouped(grouping)(_.groupSizes(grouping))
    changed
      .foldLeft(stored) { (sizes, change) =>
        val left = change.replaced.fold(sizes)(place => added(sizes, place.group, -1))
        change.current.fold(left)(place => added(left, place.group, 1))
      }
      .collect { case (text, size) if size > 0 => EntityTable.groupOf(text) }
      .toSet

  def totals(grouping: RowGrouping.Measured, groups: Set[Json]): Map[Json, Long] =
    val byText = groups.map(group => EntityTable.groupText(group) -> group).toMap
    val (stored, changed) = grouped(grouping)(_.totals(grouping, byText.keySet))
    def withPlace(totals: Map[String, Long], place: Option[RowPlace[Long]], sign: Int) =
      val measured = place.flatMap(row => row.contribution.map(row.group -> _))
      measured.fold(totals)((group, measure) => added(totals, group, sign * measure))
    changed
      .foldLeft(stored)((totals, change) =>
        withPlace(withPlace(totals, change.replaced, -1), change.current, 1)
      )
      .flatMap((text, total) => byText.get(text).map(_ -> total))

  def periods(grouping: RowGrouping.Timed, groups: Set[Json]): Map[Json, List[RowPeriod]] =
    val byText = groups.map(group => EntityTable.groupText(group) -> group).toMap
    val (stored, changed) = grouped(grouping)(_.periods(grouping, byText.keySet))
    val changedRefs = changed.map(_.ref).toSet
    val unchanged = stored.collect {
      case (text, (ref, period)) if !changedRefs(ref) => text -> period
    }
    val current =
      for
        place <- changed.flatMap(_.current)
        period <- place.contribution
      yield EntityTable.groupText(place.group) -> period
    (unchanged ++ current)
      .flatMap((text, period) => byText.get(text).map(_ -> period))
      .groupMap(_._1)(_._2)

  /** What `read` finds in the table, and the places of the rows that this version changed. */
  private def grouped[A, B](grouping: RowGrouping[A])(
      read: EntityTableReader.Snapshot => B
  ): (B, List[ChangedPlace[A]]) =
    val (found, unplaced, changed) = inTable { (snapshot, changes) =>
      (
        read(snapshot),
        snapshot.unplaced(grouping).filterNot((ref, _) => changes.contains(ref)),
        changes.toList.map((ref, row) => (ref, snapshot.find(ref), row))
      )
    }
    // The app's function raises here: in a read, it would pass for a broken table.
    unplaced.foreach((_, row) => grouping.placeOf(row))
    val places = changed.map((ref, replaced, current) =>
      // The table counts a row that raises in no group.
      val left = replaced.flatMap(row => Try(grouping.placeOf(row)).toOption.flatten)
      ChangedPlace(ref, left, current.flatMap(grouping.placeOf))
    )
    (found, places)

  private def selected(select: EntityTableReader.Snapshot => List[(Ref, EntityInstance)])(
      isChangedRowSelected: EntityInstance => Boolean
  ): List[(Ref, EntityInstance)] =
    inTable { (snapshot, changes) =>
      (select(snapshot).filterNot((ref, _) => changes.contains(ref)) ++
        changes.collect { case (ref, Some(row)) if isChangedRowSelected(row) => ref -> row })
        .sortBy((ref, _) => ref.value)
    }

  def decoded[A](definition: EntityDef[A])(
      decode: => List[EntityRecord[A]]
  ): List[EntityRecord[A]] =
    decodedRows.get(definition).flatMap(rows => Option(rows.get)) match
      // The definition in the key fixes the type of the rows.
      case Some(rows) => rows.asInstanceOf[List[EntityRecord[A]]]
      case None =>
        val rows = decode
        if rows.sizeIs <= MaxDecodedRowsKept then
          decodedRows = decodedRows.updated(definition, WeakReference(rows))
        rows

  def isReference(field: String): Boolean = source.table.isReference(field)

  @tailrec private def inTable[A](read: (EntityTableReader.Snapshot, Changes) => A): A =
    val (nearest, place, changes) = link.distance(HashMap.empty)
    // A move changes the place before it writes, so this snapshot precedes it.
    val found = source.table.inSnapshot(snapshot =>
      Option.when(nearest.place eq place)(read(snapshot, changes))
    )
    found match
      case Some(result) => result
      case None => inTable(read)

  def isAhead: Boolean = link.place match
    case Place.Ahead(_, _, _) => true
    case Place.InTable | Place.Moving(_) | Place.Behind(_, _) => false

  /** Marks the start of the write that makes the table hold this version, and returns the rows to
    * write. Only the table's one writer may call it.
    */
  def startMove(): Changes =
    source.dropUnheld()
    link.place match
      case Place.Ahead(base, changes, true) if base.link.place eq Place.InTable =>
        val undone = changes.map((ref, _) => ref -> base.get(ref))
        link.place = Place.Moving(changes)
        link.older = Some(base.link)
        base.link.place = Place.Behind(link, undone)
        changes
      case _ =>
        throw IllegalStateException(s"${source.table.name} does not hold the version before this")

  /** Call once the write that [[startMove]] announced is committed. */
  def finishMove(): Unit = link.place = Place.InTable

  /** How many rows in memory a read of this version may go through. */
  def heldRowCount: Int = link.heldRowCount(0)

private[marcel] object TableRows:
  type Changes = HashMap[Ref, Option[EntityInstance]]

  private val RowsPerPage = 500

  /** Where a row that differs from the table belongs, there and in a version. */
  private final case class ChangedPlace[A](
      ref: Ref,
      replaced: Option[RowPlace[A]],
      current: Option[RowPlace[A]]
  )

  /** `totals`, by the text of each group, with `difference` more for `group`. */
  private def added[N](totals: Map[String, N], group: Json, difference: N)(using
      number: Numeric[N]
  ): Map[String, N] =
    val text = EntityTable.groupText(group)
    totals.updated(text, number.plus(totals.getOrElse(text, number.zero), difference))

  // Decoded rows of a large table would take the memory the table saves.
  private val MaxDecodedRowsKept = 1_000

  // SQLite orders text by its UTF-8 bytes.
  private val refOrder: Ordering[Ref] = (left, right) =>
    Arrays.compareUnsigned(left.value.getBytes(UTF_8), right.value.getBytes(UTF_8))

  private object EntityRow:
    def unapply(value: Any): Option[EntityInstance] = value match
      case fields: Map[?, ?] if fields.forall {
            case (_: String, _: Json) => true
            case _ => false
          } =>
        Some(fields.asInstanceOf[EntityInstance])
      case _ => None

  private enum Place:
    case InTable

    /** The table may or may not hold `written` already. */
    case Moving(written: Changes)

    /** The table has yet to hold this version, and perhaps `base` too. */
    case Ahead(base: TableRows, difference: Changes, isCommitted: Boolean)

    /** The table moved on to `newer`; `undone` holds the rows it replaced. */
    case Behind(newer: Link, undone: Changes)

    def changes: Changes = this match
      case InTable => HashMap.empty
      case Moving(written) => written
      case Ahead(_, difference, _) => difference
      case Behind(_, undone) => undone

    def neighbor: Option[Link] = this match
      case InTable | Moving(_) => None
      case Ahead(base, _, _) => Some(base.link)
      case Behind(newer, _) => Some(newer)

  // Weak, so that the writer learns when nothing holds the version.
  private final class Link(rows: TableRows, unheld: ReferenceQueue[TableRows], initial: Place)
      extends WeakReference[TableRows](rows, unheld):
    // The table's writer replaces it with a place that reads the same.
    @volatile var place: Place = initial

    // Only the table's writer uses it.
    var older: Option[Link] = None

    @tailrec def find(ref: Ref, table: EntityTableReader): Option[EntityInstance] =
      nearestTo(ref) match
        case Right(row) => row
        case Left((nearest, nearestPlace)) =>
          val stored = table.find(ref)
          // The table may have moved on before it was read.
          if nearest.place eq nearestPlace then stored else find(ref, table)

    @tailrec private def nearestTo(
        ref: Ref
    ): Either[(Link, Place), Option[EntityInstance]] =
      val current = place
      (current.changes.get(ref), current.neighbor) match
        case (Some(row), _) => Right(row)
        case (None, Some(neighbor)) => neighbor.nearestTo(ref)
        case (None, None) => Left((this, current))

    @tailrec def distance(nearer: Changes): (Link, Place, Changes) =
      val current = place
      val changes = current.changes ++ nearer
      current.neighbor match
        case Some(neighbor) => neighbor.distance(changes)
        case None => (this, current, changes)

    @tailrec def heldRowCount(nearer: Int): Int =
      val current = place
      val count = nearer + current.changes.size
      current.neighbor match
        case Some(neighbor) => neighbor.heldRowCount(count)
        case None => count

    // Its own place stays: a read under way may still go through it.
    def leaveChain(): Unit = place match
      case Place.Behind(newer, undone) =>
        older.foreach(link => link.place = Place.Behind(newer, undone ++ link.place.changes))
        newer.older = older
        older = None
      case Place.InTable | Place.Moving(_) | Place.Ahead(_, _, _) => ()

  private final class Source(val table: EntityTableReader):
    val unheld: ReferenceQueue[TableRows] = ReferenceQueue()

    def dropUnheld(): Unit =
      Iterator.continually(unheld.poll()).takeWhile(_ != null).foreach {
        case link: Link => link.leaveChain()
        case other => throw IllegalStateException(s"$other is no version of ${table.name}")
      }

  /** The rows that `table` holds now. */
  def of(table: EntityTableReader): TableRows = TableRows(Source(table), Place.InTable)
