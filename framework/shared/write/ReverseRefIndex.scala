package marcel.write

import marcel.core.*
import marcel.read.*
import marcel.sync.*

/** Row-level reverse-ref index: for a single source entity, "which rows hold field `f` pointing at
  * target ref `r`". Backs `EntityView.referencing` (and the back-ref accessors generated code emits
  * on the targeted entity), turning what used to be an O(N) `db.<label>.where(_.xId.contains(id))`
  * scan into an O(1) map lookup plus O(k) resolution of the k hits.
  *
  * This is a lazily-built SIDE CACHE — a twin of [[DecodedAllCache]] (`queries.scala`). It changes
  * no state types: `Projection`, `DbPatch`, replay, the wire, and the runtime state are untouched.
  * The index is derived from a snapshot's raw `Map[Ref, EntityInstance]` on demand and memoized in
  * a [[SnapshotIdentityCache]] — see that class for the identity-keying, eviction, and concurrency
  * rationale. The `EntityDef` half of the key matters here because the set of ref fields to index
  * comes from `EntityDef.fields`.
  */
private[marcel] object ReverseRefIndex:

  /** Per source entity: field name -> (target ref value -> the referring rows' refs). The inner
    * `List[Ref]` is pre-sorted by `(createdAt, ref)` — the exact order `RawDb.all` produces — so
    * resolving the hits preserves the ordering a `.where` scan over `all` would have yielded, with
    * no extra sort at lookup time.
    */
  type Index = Map[String, Map[String, List[Ref]]]

  private[marcel] val MaxEntriesPerEntity = 4

  private val cache = SnapshotIdentityCache[Index](MaxEntriesPerEntity)

  /** Test/diagnostic counter: number of full O(N) index builds performed. A cache hit does not
    * increment it, so specs can assert an index was built exactly once across repeated lookups.
    */
  private[marcel] var builds: Int = 0

  /** The refs of every row of `ed` whose `fieldName` ref value equals `target`, in `RawDb.all`
    * order. Empty when the field isn't a ref field, isn't present, or nothing points at `target`.
    */
  def lookup(
      ed: EntityDef[?],
      rows: Map[Ref, EntityInstance],
      fieldName: String,
      target: Ref
  ): List[Ref] =
    indexFor(ed, rows).getOrElse(fieldName, Map.empty).getOrElse(target.value, Nil)

  private def indexFor(ed: EntityDef[?], rows: Map[Ref, EntityInstance]): Index =
    // An empty snapshot has no referrers; the shared cache never stores the empty-rows singleton.
    if rows.isEmpty then Map.empty
    else cache.getOrCompute(ed.name, ed, rows)(build(ed, rows))

  /** One O(N·F) pass over the raw rows (F = ref-holding fields, small). Reads ref values straight
    * from the JSON — a ref field's value is either a string (the ref) or null/absent (an empty
    * `Option[RefTo]`), so no decode is needed. The ref fields come from `EntityDef.fields` via the
    * same walk `Cascade.buildIndex` uses. Rows are visited in `(createdAt, ref)` order so each
    * accumulated `List[Ref]` is already sorted the way `RawDb.all` sorts.
    */
  private def build(ed: EntityDef[?], rows: Map[Ref, EntityInstance]): Index =
    val refFields = ed.fields.iterator.collect { case (f, _: FieldDef.Ref) => f }.toList
    if refFields.isEmpty then Map.empty
    else
      builds += 1
      val sorted = rows.toList.sortBy { case (ref, inst) => (readCreatedAt(inst), ref.value) }
      val acc = refFields
        .map(f =>
          f -> scala.collection.mutable.LinkedHashMap
            .empty[String, scala.collection.mutable.ListBuffer[Ref]]
        )
        .toMap
      sorted.foreach { case (ref, inst) =>
        refFields.foreach { f =>
          inst.get(f).flatMap(_.asString).foreach { targetValue =>
            acc(f).getOrElseUpdate(
              targetValue,
              scala.collection.mutable.ListBuffer.empty[Ref]
            ) += ref
          }
        }
      }
      acc.iterator.map { case (f, byTarget) =>
        f -> byTarget.iterator.map { case (t, refs) => t -> refs.toList }.toMap
      }.toMap

  /** Test-only escape hatch: drop all memoized indexes and reset the build counter. */
  private[marcel] def clear(): Unit =
    cache.clear()
    builds = 0
