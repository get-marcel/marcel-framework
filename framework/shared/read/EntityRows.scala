package marcel.read

import marcel.core.*
import marcel.write.{EntityTimestamps, ReverseRefIndex}

import io.circe.Json

import java.time.Instant
import scala.util.Try

/** Finds rows of one entity: through their index when they are [[IndexedRows]], and otherwise by
  * visiting them all. Records come by creation time and then ref, without the rows that do not
  * decode.
  */
private[marcel] object EntityRows:
  /** The `rows` that `isReadable` lets through. Each row keeps the verdict of its first check. */
  def settling(rows: Map[Ref, EntityInstance])(
      isReadable: EntityInstance => Boolean
  ): Map[Ref, EntityInstance] = readingEveryRow(rows) match
    case indexed: IndexedRows => SettledIndexedRows(indexed, isReadable)
    case inMemory => inMemory.filter((_, row) => isReadable(row))

  // Tracked rows would hide the index, and miss the caches keyed by identity.
  private def readingEveryRow(rows: Map[Ref, EntityInstance]): Map[Ref, EntityInstance] = rows match
    case tracked: TrackedRows => tracked.everyRow
    case _ => rows

  /** The rows to recognize a version by, for an answer that reads every row. */
  def versionOf(rows: Map[Ref, EntityInstance]): Map[Ref, EntityInstance] = readingEveryRow(rows)

  /** The rows to recognize a version by, for an answer that reads only the row at `ref`. */
  def versionReadAt(rows: Map[Ref, EntityInstance], ref: Ref): Map[Ref, EntityInstance] =
    rows match
      case tracked: TrackedRows => tracked.rowsReadAt(ref)
      case _ => rows

  // Settled rows in memory answer faster than the index they came from.
  private def current(rows: Map[Ref, EntityInstance]): Map[Ref, EntityInstance] =
    readingEveryRow(rows) match
      case settling: SettledIndexedRows => settling.settled.getOrElse(settling)
      case unsettled => unsettled

  def all[A](definition: EntityDef[A], rows: Map[Ref, EntityInstance]): List[EntityRecord[A]] =
    current(rows) match
      case indexed: IndexedRows => indexed.decoded(definition)(decodeSorted(definition, indexed))
      case inMemory =>
        DecodedAllCache.getOrCompute(definition.name, definition, inMemory)(
          decodeSorted(definition, inMemory)
        )

  def count(definition: EntityDef[?], rows: Map[Ref, EntityInstance]): Int =
    current(rows) match
      case indexed: IndexedRows => indexed.decodedCount
      case inMemory => all(definition, inMemory).size

  def meeting[A](
      definition: EntityDef[A],
      rows: Map[Ref, EntityInstance],
      condition: RowCondition[A]
  ): List[EntityRecord[A]] =
    val candidates = current(rows) match
      case indexed: IndexedRows => decodeSorted(definition, indexed.candidates(condition))
      case inMemory => all(definition, inMemory)
    candidates.filter(record => condition.isMet(record.value))

  /** The records whose reference `field` points at `target`; none when it is no reference. */
  def recordsReferencing[A](
      definition: EntityDef[A],
      rows: Map[Ref, EntityInstance],
      field: String,
      target: Ref
  ): List[EntityRecord[A]] = current(rows) match
    case _ if !definition.isReference(field) => Nil
    case indexed: IndexedRows => decodeSorted(definition, indexed.referencing(field, target))
    case inMemory =>
      ReverseRefIndex.lookup(definition, inMemory, field, target) match
        case Nil => Nil
        case found =>
          val byRef = DecodedByRefCache.getOrCompute(definition.name, definition, inMemory)(
            all(definition, inMemory).iterator.map(record => record.ref -> record).toMap
          )
          found.flatMap(byRef.get)

  def newestFirst(rows: Map[Ref, EntityInstance]): Iterator[(Ref, EntityInstance)] =
    val indexed = current(rows) match
      case indexed: IndexedRows => indexed.newestFirst
      case _ => None
    indexed.getOrElse(
      rows.toList
        // Decoding a key costs more than comparing two, so decode one per row.
        .map((ref, row) => (readCreatedAt(row), ref) -> (ref, row))
        .sortBy(_._1)(using latestWindowOrder)
        .iterator
        .map(_._2)
    )

  /** The rows that hold the text of one of `targets` in `field`. */
  def referencing(
      rows: Map[Ref, EntityInstance],
      field: String,
      targets: Set[Ref]
  ): Iterable[(Ref, EntityInstance)] = current(rows) match
    case indexed: IndexedRows if indexed.isReference(field) =>
      targets.toList.flatMap(indexed.referencing(field, _))
    case visited =>
      visited.view
        .filter((_, row) => row.get(field).flatMap(_.asString).exists(id => targets(Ref(id))))
        .toList

  /** The refs that have a row in only one of two versions, or not the same row in both. Each row is
    * compared as the iterator goes on.
    */
  def differing(
      version: Map[Ref, EntityInstance],
      other: Map[Ref, EntityInstance]
  ): Iterator[Ref] =
    suspects(version, other)
      .getOrElse(version.keySet ++ other.keySet)
      .iterator
      .filter(ref => version.get(ref) != other.get(ref))

  /** Whether one of `refs` has a row in only one of two versions, or not the same row in both. */
  def isDifferentAt(
      refs: Set[Ref],
      version: Map[Ref, EntityInstance],
      other: Map[Ref, EntityInstance]
  ): Boolean =
    !(version eq other) &&
      suspects(version, other)
        .fold(refs)(refs.intersect)
        .exists(ref => version.get(ref) != other.get(ref))

  private def suspects(
      version: Map[Ref, EntityInstance],
      other: Map[Ref, EntityInstance]
  ): Option[Set[Ref]] = version match
    case indexed: IndexedRows => indexed.mayDifferFrom(other)
    case _ => None

  def absent(rows: Map[Ref, EntityInstance], refs: Set[Ref]): Set[Ref] = rows match
    case tracked: TrackedRows => tracked.absent(refs)
    case _ =>
      current(rows) match
        case indexed: IndexedRows => indexed.absent(refs)
        case inMemory => refs.filterNot(inMemory.contains)

  /** The rows that `key` finds, by ref. */
  def foundBy[K](
      rows: Map[Ref, EntityInstance],
      lookup: RowLookup[K],
      key: K
  ): List[(Ref, EntityInstance)] =
    current(rows) match
      case indexed: IndexedRows => indexed.foundBy(lookup, key)
      case inMemory =>
        inMemory.view
          .filter((_, row) => lookup.isFoundBy(row, key))
          .toList
          .sortBy(_._1)(using refOrder)

  def recordsFoundBy[A, K](
      definition: EntityDef[A],
      rows: Map[Ref, EntityInstance],
      lookup: RowLookup[K],
      key: K
  ): List[EntityRecord[A]] = decodeSorted(definition, foundBy(rows, lookup, key))

  /** Every row that holds `values` in the fields of `key`, and perhaps others: the caller tests
    * each one.
    */
  def candidates(
      rows: Map[Ref, EntityInstance],
      key: UniqueKey,
      values: List[Json]
  ): Iterable[(Ref, EntityInstance)] = current(rows) match
    case indexed: IndexedRows => indexed.holding(key, values)
    case inMemory => inMemory

  def undecodable[A](
      definition: EntityDef[A],
      rows: Map[Ref, EntityInstance]
  ): List[(Ref, UnstorableRecord)] =
    val suspects = current(rows) match
      case indexed: IndexedRows => indexed.undecoded
      case inMemory => inMemory
    suspects.iterator.flatMap { (ref, row) =>
      StoredField.allOf(definition, row).left.toOption.map(ref -> _)
    }.toList

  /** Two rows that hold the same values, as `valuesOf` gives them, in the fields of `key`. */
  def sharing(rows: Map[Ref, EntityInstance], key: UniqueKey)(
      valuesOf: EntityInstance => Option[List[Json]]
  ): Option[(Ref, Ref)] =
    val visited = readingEveryRow(rows)
    def visitAll = visited.iterator
      .flatMap((ref, row) => valuesOf(row).map(_ -> ref))
      .toList
      .groupMap(_._1)(_._2)
      .values
      .collectFirst { case first :: second :: _ => (first, second) }
    visited match
      case indexed: IndexedRows => indexed.sharing(key)(visitAll)
      case _ => visitAll

  def grouped[A](rows: Map[Ref, EntityInstance], grouping: RowGrouping[A]): GroupedRows[A] =
    val visited = readingEveryRow(rows)
    val indexed = visited match
      case indexed: IndexedRows => indexed.grouped(grouping)
      case _ => None
    indexed.getOrElse(VisitedGroups(visited, grouping))

  private final class VisitedGroups[A](
      rows: Map[Ref, EntityInstance],
      grouping: RowGrouping[A]
  ) extends GroupedRows[A]:
    def groups: Set[Json] = rows.valuesIterator.flatMap(grouping.membershipOf(_)).map(_.group).toSet

    def contributions(groups: Set[Json]): Map[Json, Try[List[A]]] =
      grouping.contributions(rows.valuesIterator, groups)

  private def decodeSorted[A](
      definition: EntityDef[A],
      rows: Iterable[(Ref, EntityInstance)]
  ): List[EntityRecord[A]] =
    rows.toList
      .map { case (ref, inst) => (ref, inst, EntityTimestamps.decodeOrThrow(inst)) }
      .sortBy { case (ref, _, timestamps) =>
        (timestamps.createdAt.getOrElse(Instant.EPOCH), ref.value)
      }
      .flatMap { case (ref, inst, timestamps) =>
        decoded(definition, ref, inst).map(v =>
          EntityRecord(
            ref,
            v,
            createdAt = timestamps.createdAt.getOrElse(Instant.EPOCH),
            updatedAt = timestamps.updatedAt.getOrElse(Instant.EPOCH)
          )
        )
      }

  /** None, and a report, for a row that does not decode. */
  def decoded[A](definition: EntityDef[A], ref: Ref, row: EntityInstance): Option[A] =
    decodeInstance(row)(using definition.decoder) match
      case Right(value) => Some(value)
      case Left(failure) =>
        QueryDiagnostics.report(
          s"Db.all[${definition.name.value}]: decode failed for ref=${ref.value}: " +
            failure.toString
        )
        None
