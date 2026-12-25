package marcel.runtime

import marcel.codec.*

import java.time.Instant

/** One runtime failure in the process-local [[IncidentRing]]; never part of the event log.
  *
  * `cursor` is the ring's monotonic sequence at the time this incident was (last) recorded — the
  * `GET /__marcel/admin/incidents?since=<cursor>` read model. A deduped repeat re-mints the entry
  * under a fresh cursor (bumping `count`/`lastAt`), so a caller polling `since=` still learns that
  * a previously-seen failure is STILL happening.
  */
final case class Incident(
    cursor: Long,
    kind: String,
    name: String,
    message: String,
    detail: Option[String],
    firstAt: Instant,
    lastAt: Instant,
    count: Int
) derives MarcelCodec

object IncidentRing:
  /** Ring capacity: enough to cover everything between two agent turns, small enough that a
    * hot-looping handler can't grow memory (dedupe collapses it to one entry anyway).
    */
  val DefaultCapacity: Int = 100

  private val MaxNameChars = 300
  private val MaxMessageChars = 500
  private val MaxDetailChars = 4000

/** Bounded, deduped, in-memory feed of runtime incidents with a monotonic cursor.
  *
  *   - **Bounded**: at most `capacity` entries; older entries fall off.
  *   - **Deduped by `(kind, name, message)`**: a repeat collapses into the existing entry — `count`
  *     increments, `lastAt` advances, and the entry is re-minted under a fresh cursor so `since(c)`
  *     surfaces it again.
  *   - **Per-process**: lost on restart by design (boot crashes are covered by the router's
  *     separate boot-output capture). `bootId` lets a poller detect the restart and reset its
  *     cursor — cursors from a previous process are meaningless in this one.
  *
  * Thread-safe via `synchronized` — recording is a rare, tiny critical section (failures, not the
  * hot path).
  */
final class IncidentRing(capacity: Int = IncidentRing.DefaultCapacity):
  import IncidentRing.*

  /** Fresh per ring instance (= per app process). A poller stores `(bootId, cursor)` and restarts
    * from 0 when the bootId changed underneath it.
    */
  val bootId: String = java.util.UUID.randomUUID().toString

  private var nextCursor: Long = 0L
  private var entries: Vector[Incident] = Vector.empty

  def record(
      kind: String,
      name: String,
      message: String,
      detail: Option[String] = None,
      at: Instant = WallClock.unsafeNow()
  ): Unit = synchronized {
    val boundedName = name.take(MaxNameChars)
    val boundedMessage = message.take(MaxMessageChars)
    val boundedDetail = detail.map(_.take(MaxDetailChars))
    nextCursor += 1
    val (dups, rest) =
      entries.partition(e => e.kind == kind && e.name == boundedName && e.message == boundedMessage)
    val merged = dups.headOption match
      case Some(prev) =>
        prev.copy(
          cursor = nextCursor,
          lastAt = at,
          count = prev.count + 1,
          detail = boundedDetail.orElse(prev.detail)
        )
      case None =>
        Incident(
          cursor = nextCursor,
          kind = kind,
          name = boundedName,
          message = boundedMessage,
          detail = boundedDetail,
          firstAt = at,
          lastAt = at,
          count = 1
        )
    entries = (rest :+ merged).takeRight(capacity)
  }

  /** Current cursor + every entry recorded (or re-minted by dedupe) strictly after `cursor`,
    * oldest-first. `since(0)` returns the whole ring.
    */
  def since(cursor: Long): (Long, List[Incident]) = synchronized {
    (nextCursor, entries.filter(_.cursor > cursor).toList)
  }

  def currentCursor: Long = synchronized(nextCursor)
