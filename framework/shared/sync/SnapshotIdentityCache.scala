package marcel.sync

import marcel.core.*

/** Identity-keyed memo of a value derived from one entity's snapshot.
  *
  * Entries are keyed by reference identity (`eq`) of BOTH a definition key (normally the
  * `EntityDef`) and the entity's inner rows map — NOT by content equality. `Projection`/`DbPatch`
  * application is purely persistent: a write to an entity always produces a brand-new inner map,
  * while entities untouched by that write keep their existing map instance. So a rows-identity
  * match implies identical content (safe hit), and any real change is a guaranteed identity change
  * (automatic invalidation — there is no way to read a stale entry). A write to a DIFFERENT entity
  * leaves this entity's map reference intact, so its cached value survives.
  *
  * The definition key is part of the key too, not just the entity name: `EntityDef` is normally a
  * `lazy val` singleton per app type (macro-derived), so the same call site keeps hitting on the
  * same instance — but two hand-built `EntityDef`s sharing an `EntityName` (test fixtures, a raw
  * `EntityDef[Json]` admin path) must never share an entry, or a value computed under one's
  * decoder/field set would be served as the other's.
  *
  * A small FIFO ring per entity (`maxEntriesPerEntity`) survives having several distinct live
  * snapshots around briefly (an as-of `stateAt` read, several in-flight requests against successive
  * commits). Eviction is FIFO by insertion, not by last access — a hit doesn't move an entry to the
  * front — so a hot snapshot can in principle be pushed out by newer ones ahead of a transient one;
  * that's a rare, cheap-to-recompute miss, not a correctness issue. Bounded size means bounded
  * memory without weak references (which would need a JVM/JS platform split).
  *
  * Deliberately entity-name-keyed at the outer level rather than `RawDb`-keyed: a write to one
  * entity must not evict the memoized value of every other entity in the same commit.
  *
  * `synchronized` (never `scala.collection.concurrent.TrieMap`) because this is `shared/`: it
  * cross-compiles to Scala.js, where `TrieMap` doesn't link (it relies on JVM-only CAS internals
  * that don't exist in the Scala.js standard library). `synchronized` is a no-op pass-through on
  * single-threaded Scala.js and a real mutex on the JVM — one portable implementation, and the
  * whole get-or-compute is a single critical section around a cheap, pure compute.
  *
  * Callers guard the empty-rows case themselves (returning their own empty value): `Map.empty` is a
  * shared singleton reused across every entity with no rows, so caching under it would (harmlessly,
  * but pointlessly) alias unrelated empty entities.
  */
private[marcel] final class SnapshotIdentityCache[V](maxEntriesPerEntity: Int):
  private val cache =
    scala.collection.mutable.Map.empty[EntityName, List[(AnyRef, AnyRef, V)]]

  def getOrCompute(name: EntityName, defKey: AnyRef, rows: Map[Ref, EntityInstance])(
      compute: => V
  ): V =
    val rowsKey = rows.asInstanceOf[AnyRef]
    synchronized {
      val entries = cache.getOrElse(name, Nil)
      entries.collectFirst {
        case (defK, rowsK, v) if (defK eq defKey) && (rowsK eq rowsKey) => v
      } match
        case Some(hit) => hit
        case None =>
          val computed = compute
          val next = (defKey, rowsKey, computed) ::
            entries.filterNot(e => (e._1 eq defKey) && (e._2 eq rowsKey))
          cache.update(name, next.take(maxEntriesPerEntity))
          computed
    }

  /** Test-only escape hatch: long-lived JVM test runs otherwise accumulate ring entries across
    * unrelated specs (harmless, since each is keyed by its own now-unreachable map instance, but
    * pointless to retain).
    */
  def clear(): Unit = synchronized(cache.clear())
