package marcel.read

import marcel.core.*
import marcel.values.DateTimeInterval
import marcel.write.{EntityTimestamps, ReverseRefIndex}

import io.circe.{Decoder, Json}

import java.time.Instant
import scala.util.Try

/** Finds rows of one entity: through their index when they are [[IndexedRows]], and otherwise by
  * visiting them all. Records come by creation time and then ref, without the rows that do not
  * decode.
  */
private[marcel] object EntityRows:
  def all[A](definition: EntityDef[A], rows: Map[Ref, EntityInstance]): List[EntityRecord[A]] =
    rows match
      case indexed: IndexedRows => indexed.decoded(definition)(decodeSorted(definition, indexed))
      case _ =>
        DecodedAllCache.getOrCompute(definition.name, definition, rows)(
          decodeSorted(definition, rows)
        )

  def count(definition: EntityDef[?], rows: Map[Ref, EntityInstance]): Int = rows match
    case indexed: IndexedRows => indexed.decodedCount
    case _ => all(definition, rows).size

  def meeting[A](
      definition: EntityDef[A],
      rows: Map[Ref, EntityInstance],
      condition: RowCondition[A]
  ): List[EntityRecord[A]] =
    val candidates = rows match
      case indexed: IndexedRows => decodeSorted(definition, indexed.candidates(condition))
      case _ => all(definition, rows)
    candidates.filter(record => condition.isMet(record.value))

  /** The records whose reference `field` points at `target`; none when it is no reference. */
  def recordsReferencing[A](
      definition: EntityDef[A],
      rows: Map[Ref, EntityInstance],
      field: String,
      target: Ref
  ): List[EntityRecord[A]] = rows match
    case _ if !definition.isReference(field) => Nil
    case indexed: IndexedRows => decodeSorted(definition, indexed.referencing(field, target))
    case _ =>
      ReverseRefIndex.lookup(definition, rows, field, target) match
        case Nil => Nil
        case found =>
          val byRef = DecodedByRefCache.getOrCompute(definition.name, definition, rows)(
            all(definition, rows).iterator.map(record => record.ref -> record).toMap
          )
          found.flatMap(byRef.get)

  /** The rows that hold the text of one of `targets` in `field`. */
  def referencing(
      rows: Map[Ref, EntityInstance],
      field: String,
      targets: Set[Ref]
  ): Iterable[(Ref, EntityInstance)] = rows match
    case indexed: IndexedRows if indexed.isReference(field) =>
      targets.toList.flatMap(indexed.referencing(field, _))
    case _ =>
      rows.view
        .filter((_, row) => row.get(field).flatMap(_.asString).exists(id => targets(Ref(id))))
        .toList

  /** Every row that holds `values` in the fields of `key`, and perhaps others: the caller tests
    * each one.
    */
  def candidates(
      rows: Map[Ref, EntityInstance],
      key: UniqueKey,
      values: List[Json]
  ): Iterable[(Ref, EntityInstance)] = rows match
    case indexed: IndexedRows => indexed.holding(key, values)
    case _ => rows

  def undecodable[A](
      definition: EntityDef[A],
      rows: Map[Ref, EntityInstance]
  ): List[(Ref, QueryDecodeFailure)] =
    val suspects = rows match
      case indexed: IndexedRows => indexed.undecoded
      case _ => rows
    suspects.iterator.flatMap { (ref, row) =>
      encodedInstance(definition, row).left.toOption.map(ref -> _)
    }.toList

  /** Two rows that hold the same values, as `valuesOf` gives them, in the fields of `key`. */
  def sharing(rows: Map[Ref, EntityInstance], key: UniqueKey)(
      valuesOf: EntityInstance => Option[List[Json]]
  ): Option[(Ref, Ref)] =
    def visitAll = rows.iterator
      .flatMap((ref, row) => valuesOf(row).map(_ -> ref))
      .toList
      .groupMap(_._1)(_._2)
      .values
      .collectFirst { case first :: second :: _ => (first, second) }
    rows match
      case indexed: IndexedRows => indexed.sharing(key)(visitAll)
      case _ => visitAll

  /** Every group with a row. It throws when the group of a row cannot be told. */
  def groups(rows: Map[Ref, EntityInstance], grouping: RowGrouping[?]): Set[Json] = rows match
    case indexed: IndexedRows if indexed.isGrouped(grouping) => indexed.groups(grouping)
    case _ => rows.valuesIterator.flatMap(grouping.placeOf(_)).map(_.group).toSet

  /** `group` as its first row writes it, where an index holds one form of all equal values. */
  def spelling(rows: Map[Ref, EntityInstance], grouping: RowGrouping[?], group: Json): Json =
    rows match
      case indexed: IndexedRows if indexed.isGrouped(grouping) =>
        indexed.spelling(grouping, group).getOrElse(group)
      case _ => group

  /** The sum of the [[RowGrouping.contributions]] to each of `groups`. */
  def totals(
      rows: Map[Ref, EntityInstance],
      grouping: RowGrouping.Measured,
      groups: Set[Json]
  ): Map[Json, Try[Long]] = rows match
    case indexed: IndexedRows if indexed.isGrouped(grouping) => indexed.totals(grouping, groups)
    case _ =>
      grouping
        .contributions(rows.valuesIterator, groups)
        .map((group, measures) => group -> measures.map(_.sum))

  /** The [[RowGrouping.contributions]] to each of `groups`. */
  def periods(
      rows: Map[Ref, EntityInstance],
      grouping: RowGrouping.Timed,
      groups: Set[Json]
  ): Map[Json, Try[List[DateTimeInterval]]] = rows match
    case indexed: IndexedRows if indexed.isGrouped(grouping) => indexed.periods(grouping, groups)
    case _ => grouping.contributions(rows.valuesIterator, groups)

  private def decodeSorted[A](
      definition: EntityDef[A],
      rows: Iterable[(Ref, EntityInstance)]
  ): List[EntityRecord[A]] =
    given Decoder[A] = definition.decoder
    rows.toList
      .map { case (ref, inst) => (ref, inst, EntityTimestamps.decodeOrThrow(inst)) }
      .sortBy { case (ref, _, timestamps) =>
        (timestamps.createdAt.getOrElse(Instant.EPOCH), ref.value)
      }
      .flatMap { case (ref, inst, timestamps) =>
        decodeInstance(inst) match
          case Right(v) =>
            Some(
              EntityRecord(
                ref,
                v,
                createdAt = timestamps.createdAt.getOrElse(Instant.EPOCH),
                updatedAt = timestamps.updatedAt.getOrElse(Instant.EPOCH)
              )
            )
          case Left(failure) =>
            QueryDiagnostics.report(
              s"Db.all[${definition.name.value}]: decode failed for ref=${ref.value}: " +
                failure.toString
            )
            None
      }
