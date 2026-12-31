package marcel.runtime

import marcel.core.*
import marcel.read.*

import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicBoolean
import scala.jdk.CollectionConverters.*

/** Records what the optimistic command path reads (see `Runtime.invokeInternal`), so that a commit
  * can tell whether a later state changed it.
  *
  * A lookup by ref reads that row, found or not; any other read of an entity reads all its rows. A
  * whole-db or history read reads everything.
  *
  * The read set may be consumed on another thread than the one that reads.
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

  /** Exact read-set conflict check against a later immutable projection. Projection replaces an
    * entity's inner map on every write, so reference identity is an O(1) version check. Missing
    * entity reads and whole-database reads are fenced too.
    */
  def isStaleAgainst(current: RawDb): Boolean =
    !(underlying eq current) && observed.isStaleAgainst(current)

  /** What this run read, without the state it ran on. A history read counts as a whole-db read. */
  private[marcel] def observed: ObservedEntities =
    if sawWholeDb || didReadHistory.get then ObservedEntities.WholeDb
    else
      ObservedEntities.Entities(
        readSet.iterator.map(entity => entity -> underlying.get(entity)).toMap
      )

  /** Like [[isStaleAgainst]], but rows that were only looked up by ref are compared one by one.
    * Also stale when history was read and the cursor moved.
    */
  private[marcel] def isStaleForCommand(current: CommittedState): Boolean =
    (didReadHistory.get && DbBasis.At(current.cursor) != snapshotBasis) ||
      (!(underlying eq current.rows) &&
        (sawWholeDb || didReadHistory.get || touched.asScala.exists((entity, reads) =>
          reads.areStale(entity, underlying.get(entity), current.rows.get(entity))
        )))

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

    def areStale(
        entity: EntityName,
        before: Option[Map[Ref, EntityInstance]],
        current: Option[Map[Ref, EntityInstance]]
    ): Boolean = (before, current) match
      case (Some(version), Some(other)) if !didReadEveryRow.get =>
        EntityRows.isDifferentAt(refs.asScala.toSet, version, other)
      case _ => !sameEntityRows(entity, before, current)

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

  // Derived maps escape tracking, so making one counts as a whole-db read.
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
