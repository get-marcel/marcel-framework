package marcel.runtime.db

import marcel.core.*
import marcel.read.*
import marcel.values.DateTimeInterval

import io.circe.Json

import java.lang.ref.{ReferenceQueue, WeakReference}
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

  def iterator: Iterator[(Ref, EntityInstance)] =
    pages[Ref, EntityInstance](_.page(_, _), RowsPerPage)(identity, (ref, _) => ref)(using refOrder)

  override def keysIterator: Iterator[Ref] =
    pages[Ref, Unit](_.refPage(_, _), RowsPerPage)(_ => (), (ref, _) => ref)(using refOrder)
      .map(_._1)

  def newestFirst: Option[Iterator[(Ref, EntityInstance)]] =
    source.table.recencyColumn.map { recency =>
      pages[(Long, Ref), (Long, EntityInstance)](
        _.newestPage(recency, _, _),
        NewestRowsFirstRead
      )(
        row => EntityTable.recencyOf(row) -> row,
        { case (ref, (recency, _)) => recency -> ref }
      )(using Ordering.Tuple2(using Ordering.Long, refOrder))
        .map { case (ref, (_, row)) => ref -> row }
    }

  override def keySet: Set[Ref] = keysIterator.toSet

  // readPage must return rows in the order of their keys.
  private def pages[K, A](
      readPage: (EntityTableReader.Snapshot, Option[K], Int) => List[(Ref, A)],
      firstPageSize: Int
  )(valueOf: EntityInstance => A, keyOf: (Ref, A) => K)(using
      order: Ordering[K]
  ): Iterator[(Ref, A)] =
    Iterator
      .unfold(Option((Option.empty[K], firstPageSize))) {
        _.map { (after, pageSize) =>
          inTable { (snapshot, changes) =>
            val stored = readPage(snapshot, after, pageSize)
            val last = Option.when(stored.size == pageSize)(keyOf.tupled(stored.last))
            val changed = changes.toList
              .collect { case (ref, Some(row)) => ref -> valueOf(row) }
              .filter { entry =>
                val key = keyOf.tupled(entry)
                after.forall(order.lt(_, key)) && last.forall(order.lteq(key, _))
              }
            val page =
              (stored.filterNot((ref, _) => changes.contains(ref)) ++ changed)
                .sortBy(keyOf.tupled)
            (page, last.map(key => (Some(key), (pageSize * 2).min(RowsPerPage))))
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

  def mayDifferFrom(other: Map[Ref, EntityInstance]): Option[Set[Ref]] = other match
    case version: TableRows if version.source eq source => Some(changedBetween(version))
    case _ => None

  @tailrec private def changedBetween(other: TableRows): Set[Ref] =
    val (nearest, _, changes) = link.distance(HashMap.empty)
    val (otherNearest, _, otherChanges) = other.link.distance(HashMap.empty)
    // Changes tell the versions apart only when they start from one version.
    if nearest eq otherNearest then
      (changes.keySet ++ otherChanges.keySet).filterNot(ref =>
        changes.get(ref).exists(row => otherChanges.get(ref).contains(row))
      )
    else changedBetween(other)

  def absent(refs: Set[Ref]): Set[Ref] =
    inTable { (snapshot, changes) =>
      val (changed, unchanged) = refs.partition(changes.contains)
      changed.filter(changes(_).isEmpty) ++ (unchanged -- snapshot.present(unchanged))
    }

  def foundBy[K](lookup: RowLookup[K], key: K): Option[List[(Ref, EntityInstance)]] =
    source.table
      .keyTableOf(lookup)
      .map(keys => selected(_.foundBy(keys, lookup.textOf(key)))(lookup.isFoundBy(_, key)))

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

  def grouped[A](grouping: RowGrouping[A]): Option[GroupedRows[A]] =
    source.table.columnsOf(grouping).map[GroupedRows[A]] {
      case measured: GroupColumns.Measured => MeasuredGroups(measured)
      case timed: GroupColumns.Timed => TimedGroups(timed)
    }

  private abstract class TableGroups[A](columns: GroupColumns[A]) extends GroupedRows[A]:
    protected val grouping: RowGrouping[A] = columns.grouping

    def groups: Set[Json] =
      val (stored, recomputed) = inTable { (snapshot, changes) =>
        val recomputed = rowsToRecompute(snapshot, changes, Set.empty)
        (snapshot.firstRefs(columns, recomputed.map(_._1)), recomputed)
      }
      stored.map(asWritten(_, _)).toSet ++
        recomputed.flatMap(_._2).flatMap(grouping.membershipOf(_)).map(_.group)

    // The table keeps one form of equal numbers and objects, and any text as it is.
    private def asWritten(stored: String, member: Ref): Json =
      val group = EntityTable.groupOf(stored)
      if group.isString then group
      else get(member).flatMap(grouping.membershipOf(_)).fold(group)(_.group)

    // Recompute them outside the read: a failure inside counts as a broken table.
    protected final def rowsToRecompute(
        snapshot: EntityTableReader.Snapshot,
        changes: Changes,
        groups: Set[String]
    ): List[(Ref, Option[EntityInstance])] =
      val failed = snapshot.failedRows(columns).collect {
        case (ref, group) if !changes.contains(ref) && group.forall(groups) =>
          ref -> snapshot.find(ref)
      }
      (failed ++ changes).sortBy(_._1)(using refOrder)

  private final class MeasuredGroups(columns: GroupColumns.Measured)
      extends TableGroups[Long](columns):
    def contributions(groups: Set[Json]): Map[Json, Try[List[Long]]] =
      val texts = groups.map(EntityTable.groupText)
      val (totals, replacedMeasures, recomputed) = inTable { (snapshot, changes) =>
        val recomputed = rowsToRecompute(snapshot, changes, texts)
        val replacedMeasures = snapshot.measuresOf(columns, recomputed.map(_._1))
        (snapshot.totals(columns, texts), replacedMeasures, recomputed)
      }
      val replacedTotals = replacedMeasures.groupMapReduce(_._1)(_._2)(_ + _)
      grouping.contributions(recomputed.iterator.flatMap(_._2), groups).map { (group, measures) =>
        val text = EntityTable.groupText(group)
        val kept = totals.getOrElse(text, 0L) - replacedTotals.getOrElse(text, 0L)
        group -> measures.map(kept :: _)
      }

  private final class TimedGroups(columns: GroupColumns.Timed)
      extends TableGroups[DateTimeInterval](columns):
    def contributions(groups: Set[Json]): Map[Json, Try[List[DateTimeInterval]]] =
      val texts = groups.map(EntityTable.groupText)
      val (stored, recomputed) = inTable((snapshot, changes) =>
        (snapshot.periods(columns, texts), rowsToRecompute(snapshot, changes, texts))
      )
      val replacedRefs = recomputed.map(_._1).toSet
      val kept = stored
        .collect { case (group, (ref, period)) if !replacedRefs(ref) => group -> period }
        .groupMap(_._1)(_._2)
      grouping.contributions(recomputed.iterator.flatMap(_._2), groups).map { (group, periods) =>
        group -> periods.map(kept.getOrElse(EntityTable.groupText(group), Nil) ++ _)
      }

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

  // Most windows are small, and their rows readable.
  private val NewestRowsFirstRead = 32

  // Decoded rows of a large table would take the memory the table saves.
  private val MaxDecodedRowsKept = 1_000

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
