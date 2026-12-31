package marcel.runtime

import marcel.core.*
import marcel.read.*

import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicBoolean
import scala.jdk.CollectionConverters.*

/** Read-set tracker for the optimistic command path (see `Runtime.invokeInternal`).
  *
  * Wraps a `RawDb` snapshot in a delegating `Map` that records every `EntityName` looked up while
  * the handler runs, and hands out each entity as [[TrackedRows]], which records the refs looked up
  * in it. The commit-time conflict check proves the snapshot is still authoritative: an entity read
  * only by ref must have the same rows at those refs, and any other read entity must have the same
  * inner map BY REFERENCE. Projection replaces an entity's inner map on every write, so
  * `before(e) eq current(e)` is an exact O(1) "no commit touched e".
  *
  * Tracking is sound because every row read path — `TypedDb.selectDynamic`, `db.view[A]`,
  * `Users.find`, spec `validate`, `commandAuthContext`, `hydrateActor` — bottoms out in lookups on
  * the OUTER map (`get` / `getOrElse` on the entity name), and all of those run inside the handler
  * invocation that receives [[rawDb]]. Misses are recorded too: reading an absent entity or row is
  * a read (a miss that now exists is a conflict). Whatever is not a lookup by ref conservatively
  * counts as reading every row, and whole-db accessors mark ALL entities read via [[sawWholeDb]].
  *
  * A handler that read history is stale when the log cursor moved; row-only checks do not fence
  * history.
  *
  * The handler runs single-threaded, but the read set is consumed on a different thread (inside the
  * writer lock), so the recording structures are thread-safe rather than relying on the
  * fiber-handoff happens-before alone.
  */
final class TrackingDb(snapshot: TypedDb[Any]):
  private val underlying = snapshot.rawDb
  private val snapshotBasis = snapshot.basis
  private val touched = ConcurrentHashMap[EntityName, TrackingDb.EntityReads]()
  private val wholeDb = new AtomicBoolean(false)
  private val didReadHistory = new AtomicBoolean(false)

  private def readsOf(entity: EntityName): TrackingDb.EntityReads =
    touched.computeIfAbsent(entity, _ => TrackingDb.EntityReads())

  /** The snapshot's rows. Every lookup on them lands in the read set. */
  val rawDb: RawDb =
    new TrackingDb.TrackingMap(
      underlying,
      readsOf,
      () => wholeDb.set(true)
    )

  /** What the handler receives: [[rawDb]] at the snapshot's basis. */
  val db: TypedDb[Any] = snapshot.withRows(rawDb).observingHistory { entity =>
    val _ = readsOf(entity)
    didReadHistory.set(true)
  }

  /** True when a whole-db accessor ran — the conflict check must then treat EVERY entity as read
    * (including entity names that did not exist in the snapshot: the handler observed the full key
    * set, so a brand-new entity appearing concurrently is a conflict too).
    */
  def sawWholeDb: Boolean = wholeDb.get()

  /** Entity names the handler looked up (hits AND misses). When [[sawWholeDb]], additionally
    * includes every entity present in the snapshot.
    */
  def readSet: Set[EntityName] =
    val explicit = touched.keySet.asScala.toSet
    if sawWholeDb then explicit ++ underlying.keySet else explicit

  /** True only when the handler explicitly looked up this entity. Whole-db iteration does not
    * count: framework workers may exempt their own operational bookkeeping from a whole-db fence,
    * but an explicit lookup must retain normal optimistic-read semantics.
    */
  private[marcel] def explicitlyRead(entity: EntityName): Boolean = touched.containsKey(entity)

  /** True when `current` is not the snapshot and may differ from it in something the run read: a
    * row it looked up, any row of an entity it read otherwise, whether an entity exists, or
    * anything after a whole-db or history read.
    */
  def isStaleAgainst(current: RawDb): Boolean =
    !(underlying eq current) &&
      (sawWholeDb || didReadHistory.get || touched.asScala.exists { (entity, reads) =>
        (underlying.get(entity), current.get(entity)) match
          case (Some(before), Some(now)) => reads.areStaleAgainst(before, now)
          case (before, now) => before.isDefined != now.isDefined
      })

  /** What this run read, without the state it ran on, by whole entity. A history read counts as a
    * whole-db read.
    */
  private[marcel] def observed: ObservedEntities =
    if sawWholeDb || didReadHistory.get then ObservedEntities.WholeDb
    else
      ObservedEntities.Entities(
        readSet.iterator.map(entity => entity -> underlying.get(entity)).toMap
      )

  /** Also stale when history was read and the cursor moved. */
  private[marcel] def isStaleForCommand(current: CommittedState): Boolean =
    (didReadHistory.get && DbBasis.At(current.cursor) != snapshotBasis) ||
      isStaleAgainst(current.rows)

  /** Conflict check with one narrowly-scoped equivalence hook for framework workers whose own
    * operational bookkeeping may legitimately change while app code evaluates. The hook must prove
    * the complete entity map equivalent; returning true for a whole system entity would hide
    * concurrent rows and make whole-db reads unsound.
    */
  private[marcel] def isStaleAgainst(
      current: RawDb,
      equivalent: (
          EntityName,
          Option[Map[Ref, EntityInstance]],
          Option[Map[Ref, EntityInstance]]
      ) => Boolean
  ): Boolean =
    if underlying eq current then false
    else
      val entities =
        if sawWholeDb then underlying.keySet ++ current.keySet
        else readSet
      entities.exists { entity =>
        !equivalent(entity, underlying.get(entity), current.get(entity))
      }

/** The entity maps a run read, so a later state can be judged without pinning the state the run
  * saw. A whole-database read is stale against every state, even the one it ran on.
  */
private[marcel] enum ObservedEntities:
  case WholeDb
  case Entities(rows: Map[EntityName, Option[Map[Ref, EntityInstance]]])

  /** True when `current` replaced a read entity's rows, created a missed one or removed a hit one.
    */
  def isStaleAgainst(current: RawDb): Boolean = this match
    case WholeDb => true
    case Entities(rows) =>
      rows.exists((entity, before) =>
        !TrackingDb.sameEntityRows(entity, before, current.get(entity))
      )

object TrackingDb:

  /** What a run read of one entity. */
  private final class EntityReads:
    private val refs = ConcurrentHashMap.newKeySet[Ref]()
    private val didReadEveryRow = new AtomicBoolean(false)

    def tracking(rows: Map[Ref, EntityInstance]): Map[Ref, EntityInstance] =
      TrackedRows(
        rows,
        ref =>
          val _ = refs.add(ref)
        ,
        () => didReadEveryRow.set(true)
      )

    def areStaleAgainst(
        before: Map[Ref, EntityInstance],
        current: Map[Ref, EntityInstance]
    ): Boolean =
      if didReadEveryRow.get then !(before eq current)
      else EntityRows.mayDifferAt(refs.asScala.toSet, before, current)

  /** Framework-owned workers may need to inspect their own operational carrier row without turning
    * lease heartbeats into app-state read conflicts. This is deliberately package-private: app
    * handlers must keep using the tracked view they receive.
    */
  private[marcel] def untracked(rawDb: RawDb): RawDb = rawDb match
    case tracked: TrackingMap => tracked.underlying
    case other => other

  private[marcel] val sameEntityRows: (
      EntityName,
      Option[Map[Ref, EntityInstance]],
      Option[Map[Ref, EntityInstance]]
  ) => Boolean =
    (_, before, current) =>
      (before, current) match
        case (Some(left), Some(right)) => left eq right
        case (None, None) => true
        case _ => false

  /** Delegating immutable `Map` that records lookups, and hands out rows that record theirs. Only
    * the read paths are instrumented per-key; `removed` / `updated` produce DERIVED maps whose
    * subsequent reads would escape tracking, so they conservatively mark the whole db read before
    * delegating (no framework read path uses them — this is belt-and-braces for handler code
    * holding the raw map).
    */
  private final class TrackingMap(
      private[TrackingDb] val underlying: RawDb,
      readsOf: EntityName => EntityReads,
      recordAll: () => Unit
  ) extends scala.collection.immutable.Map[EntityName, Map[Ref, EntityInstance]]:

    def get(key: EntityName): Option[Map[Ref, EntityInstance]] =
      val reads = readsOf(key)
      underlying.get(key).map(reads.tracking)

    override def contains(key: EntityName): Boolean =
      val _ = readsOf(key)
      underlying.contains(key)

    override def getOrElse[V1 >: Map[Ref, EntityInstance]](key: EntityName, default: => V1): V1 =
      get(key).getOrElse(default)

    override def apply(key: EntityName): Map[Ref, EntityInstance] =
      get(key).getOrElse(default(key))

    def iterator: Iterator[(EntityName, Map[Ref, EntityInstance])] =
      recordAll()
      underlying.iterator

    // The collection views below are LAZY — merely obtaining one observes nothing through
    // `iterator`, but the handler now holds a window onto the whole db that escapes per-key
    // tracking. Record conservatively at acquisition time.
    override def keysIterator: Iterator[EntityName] =
      recordAll()
      underlying.keysIterator

    override def valuesIterator: Iterator[Map[Ref, EntityInstance]] =
      recordAll()
      underlying.valuesIterator

    // NOTE: `keys` is @deprecatedOverriding in MapOps; its default implementation returns
    // `keySet`, so this override covers it.
    override def keySet: scala.collection.immutable.Set[EntityName] =
      recordAll()
      underlying.keySet

    override def values: Iterable[Map[Ref, EntityInstance]] =
      recordAll()
      underlying.values

    def removed(key: EntityName): Map[EntityName, Map[Ref, EntityInstance]] =
      recordAll()
      underlying.removed(key)

    def updated[V1 >: Map[Ref, EntityInstance]](key: EntityName, value: V1): Map[EntityName, V1] =
      recordAll()
      underlying.updated(key, value)
