package marcel.read

import marcel.core.*
import marcel.sync.*
import marcel.write.*

import java.time.Instant

import io.circe.{Decoder, DecodingFailure, Json}
import marcel.i18n.{FrameworkCopy, Message}

final case class QueryDecodeFailure(cause: DecodingFailure):
  override def toString: String = cause.getMessage

private[marcel] def readCreatedAt(inst: EntityInstance): Instant =
  EntityTimestamps.decodeOrThrow(inst).createdAt.getOrElse(Instant.EPOCH)

private[marcel] val newestFirst: Ordering[Instant] = Ordering[Instant].reverse

/** The `Latest` window's row order: newest `createdAt` first, ties by ascending ref. */
private[marcel] val latestWindowOrder: Ordering[(Instant, String)] =
  Ordering.Tuple2(using newestFirst, Ordering.String)

private[marcel] def decodeInstance[A](inst: EntityInstance)(using
    d: Decoder[A]
): Either[QueryDecodeFailure, A] =
  d.decodeJson(Json.fromFields(inst)).left.map(QueryDecodeFailure.apply)

/** Memoizes `RawDb.all`'s decode+sort per entity snapshot. See [[SnapshotIdentityCache]] for the
  * full identity-keying/eviction/concurrency rationale (why an `eq` hit on the inner rows map is a
  * safe hit, why the `EntityDef` is part of the key, why `synchronized` and never `TrieMap`). The
  * type cast at the read site is sound because the `EntityDef[A]` in the key pins the decoder that
  * produced the cached list.
  */
private[marcel] object DecodedAllCache:
  private[marcel] val MaxEntriesPerEntity = 4
  private val cache = SnapshotIdentityCache[List[EntityRecord[?]]](MaxEntriesPerEntity)

  def getOrCompute[A](name: EntityName, ed: AnyRef, rows: Map[Ref, EntityInstance])(
      compute: => List[EntityRecord[A]]
  ): List[EntityRecord[A]] =
    if rows.isEmpty then Nil
    else cache.getOrCompute(name, ed, rows)(compute).asInstanceOf[List[EntityRecord[A]]]

  private[marcel] def clear(): Unit = cache.clear()

/** Memoizes `RawDb.all`'s result re-keyed by `Ref`, per entity snapshot — same keying as
  * [[DecodedAllCache]] (see [[SnapshotIdentityCache]]). Backs the O(k) resolution of reverse-ref
  * hits (`EntityView.referencing`): resolving k referrers must not pay k JSON decodes per call on a
  * hot snapshot, so hits resolve through this map (built once from the already-memoized `all`)
  * instead of per-ref `find` (which decodes on every call).
  */
private[marcel] object DecodedByRefCache:
  private val cache = SnapshotIdentityCache[Map[Ref, EntityRecord[?]]](
    DecodedAllCache.MaxEntriesPerEntity
  )

  def getOrCompute[A](name: EntityName, ed: AnyRef, rows: Map[Ref, EntityInstance])(
      compute: => Map[Ref, EntityRecord[A]]
  ): Map[Ref, EntityRecord[A]] =
    if rows.isEmpty then Map.empty
    else cache.getOrCompute(name, ed, rows)(compute).asInstanceOf[Map[Ref, EntityRecord[A]]]

  private[marcel] def clear(): Unit = cache.clear()

/** `None`, after a report, for a row that does not decode. */
private[marcel] def decodeFound[A](ed: EntityDef[A], ref: Ref, row: EntityInstance): Option[A] =
  decodeInstance(row)(using ed.decoder) match
    case Right(value) => Some(value)
    case Left(failure) =>
      QueryDiagnostics.report(
        s"Db.find[${ed.name.value}]: decode failed for ref=${ref.value}: " + failure.toString
      )
      None

// Decoded rows of a large table would take the memory the table saves.
private val MaxDecodedRowsHeld = 1_000

private def isTooLargeToHold(rows: Map[Ref, EntityInstance]): Boolean = rows match
  case indexed: IndexedRows => indexed.size > MaxDecodedRowsHeld
  case _ => false

/** The rows that decode, by creation time and then ref. */
private def decodeSorted[A](
    ed: EntityDef[A],
    rows: Iterable[(Ref, EntityInstance)]
): List[EntityRecord[A]] =
  given Decoder[A] = ed.decoder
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
            s"Db.all[${ed.name.value}]: decode failed for ref=${ref.value}: " +
              failure.toString
          )
          None
    }

extension (db: RawDb)
  def all[A](ed: EntityDef[A]): List[EntityRecord[A]] =
    val rows = db.getOrElse(ed.name, Map.empty)
    if isTooLargeToHold(rows) then decodeSorted(ed, rows)
    else DecodedAllCache.getOrCompute(ed.name, ed, rows)(decodeSorted(ed, rows))

  /** `all` re-keyed by ref, memoized per snapshot via [[DecodedByRefCache]]. O(k) hit resolution
    * for the reverse-ref index without per-ref decode; shares the actual decode work with `all`.
    */
  def allByRef[A](ed: EntityDef[A]): Map[Ref, EntityRecord[A]] =
    val rows = db.getOrElse(ed.name, Map.empty)
    DecodedByRefCache.getOrCompute(ed.name, ed, rows) {
      all(ed).iterator.map(r => r.ref -> r).toMap
    }

  def find[A](ed: EntityDef[A], ref: Ref): Option[A] =
    db.get(ed.name).flatMap(_.get(ref)).flatMap(decodeFound(ed, ref, _))

  // RefTo[A] erases to the same JVM signature as Ref (both opaque String). Keep the typed-ref form
  // accessible via a distinct method name; callers can write `.byRefTo(ed, projectRef)` when they
  // want the cross-entity safety check on the call site.
  def findByRefTo[A](ed: EntityDef[A], ref: RefTo[A]): Option[A] =
    find(ed, ref.toRef)

  def where[A](ed: EntityDef[A])(p: A => Boolean): List[EntityRecord[A]] =
    all(ed).filter(e => p(e.value))

  /** The rows that meet `condition`, in the order of [[all]]. */
  private[marcel] def meeting[A](
      ed: EntityDef[A],
      condition: RowCondition[A]
  ): List[EntityRecord[A]] =
    db.getOrElse(ed.name, Map.empty) match
      case indexed: IndexedRows =>
        decodeSorted(ed, indexed.candidates(condition)).filter(row => condition.isMet(row.value))
      case _ => where(ed)(condition.isMet)

  /** The rows whose reference `field` points at `target`, in the order of [[all]]. */
  private[marcel] def referencing[A](
      ed: EntityDef[A],
      field: String,
      target: Ref
  ): List[EntityRecord[A]] =
    db.getOrElse(ed.name, Map.empty) match
      case indexed: IndexedRows => decodeSorted(ed, indexed.referencing(field, target))
      case scanned =>
        val hits = ReverseRefIndex.lookup(ed, scanned, field, target)
        if hits.isEmpty then Nil
        else
          val byRef = allByRef(ed)
          hits.flatMap(byRef.get)

  def count[A](ed: EntityDef[A])(p: A => Boolean = (_: A) => true): Int =
    all(ed).count(e => p(e.value))

  def findOrReject[A](
      ed: EntityDef[A],
      ref: Ref,
      code: String,
      reason: Option[Message] = None
  ): Either[OperationError, A] =
    find(ed, ref) match
      case Some(v) => Right(v)
      case None =>
        val msg = reason.getOrElse(
          Message(FrameworkCopy.entityNotFound, "entity" -> ed.name.value)
        )
        Left(OperationError.Reference(ed.name, ref, code, msg))

  // Same erasure issue as `find`/`findByRefTo`. Use this when you have a `RefTo[A]`.
  def findByRefToOrReject[A](
      ed: EntityDef[A],
      ref: RefTo[A],
      code: String,
      reason: Option[Message] = None
  ): Either[OperationError, A] =
    findOrReject(ed, ref.toRef, code, reason)

  def firstOrReject[A](ed: EntityDef[A], code: String, reason: Message)(
      p: A => Boolean
  ): Either[OperationError, EntityRecord[A]] =
    where(ed)(p).headOption match
      case Some(e) => Right(e)
      case None => Left(OperationError.Form(code, reason))

extension (m: Map[String, Json])
  def as[A](using d: Decoder[A]): Either[QueryDecodeFailure, A] =
    decodeInstance(m)

object QueryDiagnostics:
  @volatile var sink: String => Unit = msg => System.err.println(s"[marcel] $msg")

  def report(msg: String): Unit = sink(msg)
