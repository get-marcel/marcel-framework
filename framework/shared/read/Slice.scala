package marcel.read

import marcel.codec.*
import marcel.core.*
import marcel.forms.FormPath
import marcel.write.*

import marcel.platform.*
import java.time.Instant

import scala.annotation.publicInBinary

import cats.data.NonEmptyList
import io.circe.{Codec, Decoder, Encoder}

/** Client-side read result for a `@unbounded` entity slice. The client never holds the full
  * collection, so a slice read is either hydrated (`Ready` — complete for its key/window, kept live
  * by the WS) or still in flight (`Pending` — the shell is fetching; render a skeleton).
  *
  * Views handle both states with one `fold`:
  * {{{
  * db.comments.referencing(_.taskId, m.task).fold(skeleton)(renderComments)
  * }}}
  *
  * On the JVM (handlers, migrations, jobs) slices are always `Ready` — the server holds the full
  * projection, so `fold`'s pending branch is dead code there.
  */
enum Slice[+A]:
  case Pending
  case Ready(rows: List[A])

  def fold[B](whilePending: => B)(ready: List[A] => B): B = this match
    case Pending => whilePending
    case Ready(rows) => ready(rows)

  def isReady: Boolean = this match
    case Pending => false
    case Ready(_) => true

  /** Escape hatch when "still loading" and "zero rows" legitimately render the same. Prefer `fold`
    * — an explicit skeleton beats a flash of empty state.
    */
  def rowsOrEmpty: List[A] = fold(List.empty[A])(identity)

  def map[B](f: A => B): Slice[B] = this match
    case Pending => Slice.Pending
    case Ready(rows) => Slice.Ready(rows.map(f))

/** A single result with a separate state for pending hydration. */
enum SliceOne[+A]:
  case Pending
  case Found(value: A)
  case Absent

  def fold[B](whilePending: => B)(found: A => B, absent: => B): B = this match
    case Pending => whilePending
    case Found(v) => found(v)
    case Absent => absent

  def toOption: Option[A] = this match
    case Found(v) => Some(v)
    case _ => None

  def map[B](f: A => B): SliceOne[B] = this match
    case Pending => Pending
    case Found(v) => Found(f(v))
    case Absent => Absent

/** Identity of what a client subscribes to: one hydratable slice of a `@unbounded` entity, or one
  * record's history.
  */
enum CoveringKey derives MarcelCodec:
  /** Rows whose required `RefTo` field `field` points at `ref` — derived from the entity's ref
    * fields, nothing declared.
    */
  case ByRef(entity: EntityName, field: String, ref: Ref)

  /** The `n` newest rows by `createdAt`. Widening the window is a bigger `n`. */
  case Latest(entity: EntityName, n: Int)

  case Row(entity: EntityName, ref: Ref)

  /** The record's committed history as the session's reader may see it, for any entity with one.
    * The session delivers it beside the rows, outside any [[CoverState]].
    */
  case History(entity: EntityName, ref: Ref)

  def entityName: EntityName = this match
    case ByRef(e, _, _) => e
    case Latest(e, _) => e
    case Row(e, _) => e
    case History(e, _) => e

  private[marcel] def asSlice: Option[CoveringKey.Slice] = this match
    case History(_, _) => None
    case slice: (ByRef | Latest | Row) => Some(slice)

object CoveringKey:
  private[marcel] type Slice = ByRef | Latest | Row

  private[marcel] given Codec[Slice] = Codec.from(
    Decoder[CoveringKey].emap(_.asSlice.toRight("a history key where a slice is required")),
    Encoder[CoveringKey].contramap[Slice](identity)
  )

  /** Hard cap on a `Latest` window. Client reads clamp to it (`latest(5_000)` behaves as
    * `latest(MaxLatestWindow)`), and the server clamps inbound subscriptions defensively — a
    * hand-crafted `Latest(Int.MaxValue)` frame would otherwise make the connection fiber sort and
    * serialize the entity's entire visible collection, starving every other subscriber. A window
    * this large defeats the point of `@unbounded` anyway; paginate UI beyond it.
    */
  val MaxLatestWindow: Int = 1000

/** What the client has hydrated so far. `covers` answers slice reads; the shell adds entries when
  * hydration frames arrive and persists the state alongside the cached Db.
  *
  * `latestExhausted` marks entities whose ENTIRE collection arrived through a `Latest` window
  * (server said there was nothing more) — any window over them is covered.
  */
final case class CoverState(
    keys: Set[CoveringKey.Slice] = Set.empty,
    latestExhausted: Set[EntityName] = Set.empty
) derives MarcelCodec:

  def covers(key: CoveringKey.Slice): Boolean = key match
    case CoveringKey.Latest(entity, n) =>
      latestExhausted.contains(entity) || keys.exists {
        case CoveringKey.Latest(e, m) => e == entity && m >= n
        case _ => false
      }
    case other => keys.contains(other)

  def add(key: CoveringKey.Slice, exhausted: Boolean): CoverState =
    val nextExhausted =
      if exhausted then latestExhausted + key.entityName else latestExhausted
    CoverState(keys + key, nextExhausted)

  def isEmpty: Boolean = keys.isEmpty && latestExhausted.isEmpty

object CoverState:
  val empty: CoverState = CoverState()

/** Client query surface for a `@unbounded` entity — what `db.<entity>` returns for them (the
  * `TypedDb` macro dispatches here instead of `EntityView` when the entity carries the annotation).
  * Deliberately has NO `all`/`where`/`count`: the client only ever holds hydrated slices, and
  * scanning a partially-held collection would silently return incomplete results. On the JVM those
  * methods come back as extension methods, since the server holds the full projection.
  *
  * Reads go through [[SliceRuntime]] (platform-specific): on the client it tracks what's covered
  * and records misses for the shell's demand loop; on the JVM everything is covered, so the same
  * accessors are total in handlers and tests.
  */
final class PartialEntityView[A] @publicInBinary private[marcel] (
    private[marcel] val source: TypedDb[Any],
    private[marcel] val ed: EntityDef[A]
):
  private[marcel] def db: RawDb = source.rawDb
  private given Decoder[A] = ed.decoder

  /** Rows whose `refField` points at `ref`, sorted ascending by `createdAt` (same order as
    * `EntityView.all`). The selector must be a direct `_.field` access — the captured name keys the
    * slice subscription.
    */
  inline def referencing[B](inline refField: A => RefTo[B], ref: RefTo[B]): Slice[A] =
    referencingByField(FormPath.select(refField).name, ref.toRef)

  /** Use when the field is known by name or the ref came from a URL argument. */
  def referencingByField(field: String, ref: Ref): Slice[A] =
    val key: CoveringKey.ByRef = CoveringKey.ByRef(ed.name, field, ref)
    if SliceRuntime.covered(key) then
      val rows = rawRows.toList
        .filter { case (_, inst) => inst.get(field).flatMap(_.asString).contains(ref.value) }
        .sortBy { case (r, inst) => (readCreatedAtOf(inst), r.value) }
        .flatMap { case (r, inst) => decodeRow(r, inst) }
      Slice.Ready(rows)
    else
      SliceRuntime.recordMiss(key)
      Slice.Pending

  /** The `n` newest rows by `createdAt`, newest first. Widen the window by re-reading with a bigger
    * `n` (e.g. from a "load more" message that bumps a count in the page model). A window of zero
    * or fewer rows is trivially `Ready(Nil)` — no subscription is created (a negative `n` is a
    * page-logic bug, but a view read must not throw or mint a nonsense covering key). Windows clamp
    * to [[CoveringKey.MaxLatestWindow]] — the server enforces the same cap, so asking for more
    * would only mint a key no hydration can ever answer.
    */
  def latest(n: Int): Slice[A] =
    if n <= 0 then Slice.Ready(Nil)
    else
      val window = math.min(n, CoveringKey.MaxLatestWindow)
      val key: CoveringKey.Latest = CoveringKey.Latest(ed.name, window)
      if SliceRuntime.covered(key) then
        val rows = rawRows.toList
          .sortBy { case (r, inst) => (readCreatedAtOf(inst), r.value) }(using latestWindowOrder)
          .take(window)
          .flatMap { case (r, inst) => decodeRow(r, inst) }
        Slice.Ready(rows)
      else
        SliceRuntime.recordMiss(key)
        Slice.Pending

  /** Single row by ref. A locally-present row answers `Found` immediately (it arrived through a
    * covered slice or a catch-up patch); a one-row subscription is still requested in the
    * background when the row itself isn't covered, so it stays live. `Absent` only after the server
    * confirmed the row doesn't exist (or isn't visible).
    */
  def find(ref: RefTo[A]): SliceOne[A] =
    val key: CoveringKey.Row = CoveringKey.Row(ed.name, ref.toRef)
    val local = rawRows.get(ref.toRef)
    if !SliceRuntime.covered(key) then SliceRuntime.recordMiss(key)
    local match
      case Some(inst) =>
        decodeRow(ref.toRef, inst).map(SliceOne.Found(_)).getOrElse(SliceOne.Absent)
      case None => if SliceRuntime.covered(key) then SliceOne.Absent else SliceOne.Pending

  /** The record's committed history, as `EntityView.history` reads it. */
  def history(ref: RefTo[A])(using HasHistory[A]): SliceOne[NonEmptyList[HistoryEntry[A]]] =
    source.historyOf(ed, ref)

  /** Direct access to the underlying schema definition — escape hatch when you need the entity name
    * (e.g., to construct an EventDraft).
    */
  def entityDef: EntityDef[A] = ed

  private def rawRows: Map[Ref, EntityInstance] = db.getOrElse(ed.name, Map.empty)

  private def readCreatedAtOf(inst: EntityInstance): Instant =
    val fieldName = ed.frameworkFields
      .map(_.createdAt)
      .getOrElse(EntityRecord.CreatedAtField)
    EntityTimestamps.decodeCreatedAtOrThrow(inst, fieldName)

  private def decodeRow(ref: Ref, inst: EntityInstance): Option[A] =
    decodeInstance[A](inst) match
      case Right(v) => Some(v)
      case Left(msg) =>
        QueryDiagnostics.report(
          s"Db.${ed.name.value} (partial): decode failed for ref=${ref.value}: $msg"
        )
        None

/** Companion split per platform: the JVM `PartialEntityViewPlatform` carries the full-scan
  * extensions (server holds everything); the Scala.js one is empty (the narrowing).
  */
object PartialEntityView extends PartialEntityViewPlatform
