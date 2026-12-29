package marcel.read

import marcel.core.*
import marcel.sync.*
import marcel.write.*

import java.time.Instant

import io.circe.{Decoder, DecodingFailure, Json}
import marcel.i18n.{FrameworkCopy, Message}

final case class QueryDecodeFailure(cause: DecodingFailure):
  override def toString: String = cause.getMessage

/** Why the columns of its table cannot hold a record. */
enum UnstorableRecord:
  case Undecodable(cause: QueryDecodeFailure)
  case CodecThrew(error: Throwable)
  case EncodedToNoObject

  /** The codec reads a value of `field` that it then leaves out, or writes as null. */
  case ValueLost(field: String)

  /** The codec writes `field` in a form that its column does not hold. */
  case ValueUnheld(field: String)

  override def toString: String = this match
    case Undecodable(cause) => cause.toString
    case CodecThrew(error) => s"the codec failed: $error"
    case EncodedToNoObject => "the record encodes to no JSON object"
    case ValueLost(field) => s"field $field has a value that its codec does not write back"
    case ValueUnheld(field) => s"field $field encodes to a value that its column cannot hold"

private[marcel] def readCreatedAt(inst: EntityInstance): Instant =
  EntityTimestamps.decodeOrThrow(inst).createdAt.getOrElse(Instant.EPOCH)

/** By code point, as SQLite orders text. */
private[marcel] val refOrder: Ordering[Ref] = (left, right) =>
  val (a, b) = (left.value, right.value)
  (0 until a.length.min(b.length)).find(i => a.charAt(i) != b.charAt(i)) match
    case Some(i) => a.codePointAt(i).compare(b.codePointAt(i))
    case None => a.length.compare(b.length)

private[marcel] val newestFirst: Ordering[Instant] = Ordering[Instant].reverse

/** The `Latest` window's row order: newest `createdAt` first, ties by ascending ref. */
private[marcel] val latestWindowOrder: Ordering[(Instant, Ref)] =
  Ordering.Tuple2(using newestFirst, refOrder)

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

/** The records of [[DecodedAllCache]] by `Ref`, so that resolving the referrers of a row in memory
  * decodes nothing again.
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

extension (db: RawDb)
  private[marcel] def rowsOf(ed: EntityDef[?]): Map[Ref, EntityInstance] =
    db.getOrElse(ed.name, Map.empty[Ref, EntityInstance])

  def all[A](ed: EntityDef[A]): List[EntityRecord[A]] =
    EntityRows.all(ed, db.rowsOf(ed))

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
    EntityRows.meeting(ed, db.rowsOf(ed), condition)

  /** The rows whose reference `field` points at `target`, in the order of [[all]]. */
  private[marcel] def referencing[A](
      ed: EntityDef[A],
      field: String,
      target: Ref
  ): List[EntityRecord[A]] =
    EntityRows.recordsReferencing(ed, db.rowsOf(ed), field, target)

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
