package marcel.testkit

import io.circe.Json
import marcel.core.*
import marcel.entity.*
import marcel.read.*
import marcel.schema.*

/** Referentially checked test fixtures.
  *
  * `TestDb.of[Schema](row(a), row(b), ...)` builds a detached db from typed entity values and fails
  * at construction when a ref field names no seeded row, an id repeats, or an entity is neither in
  * `S` nor framework-owned. Optional refs left unset are skipped, as the writer skips them. The
  * check is order-independent: every seeded row coexists. A db not built with `TestDb.of` is not
  * checked.
  */
object TestDb:

  /** Build a typed Db from seeded rows, failing loudly on any referential-integrity violation
    * (dangling ref, duplicate id, or an entity neither declared in `S` nor framework-owned). Each
    * row is wrapped with [[row]] so its `MarcelEntity` (encoder + framework field names) is
    * captured at the call site. A `RefTo[User]` resolves against a seeded `row(User(...))`.
    *
    * {{{
    * val db = TestDb.of[Schema](
    *   row(Project(RefTo("p1"), Instant.EPOCH, Instant.EPOCH, "Launch")),
    *   row(Task(RefTo("t1"), Instant.EPOCH, Instant.EPOCH, "Draft", projectId = RefTo("p1")))
    * )
    * }}}
    */
  inline def of[S](rows: TestRow*): TypedDb[S] =
    val raw = DbConsistency.buildOrThrow(rows, Schema.entitiesOf[S])
    TypedDb.detached[S](raw)

/** A single seeded row: the entity it belongs to, its ref, and the encoded instance (with the
  * framework-managed `id`/`_createdAt`/`_updatedAt` keys the real projection writes, so `.all`
  * ordering behaves like a persisted row). Built via [[row]]; not constructed directly.
  */
final class TestRow private[testkit] (
    val entity: EntityName,
    val ref: Ref,
    val instance: EntityInstance
)

/** Wrap a typed entity value as a [[TestRow]] for [[TestDb.of]]. The value's `id` field is read
  * back out of its encoding to key the row, and the legacy `_createdAt`/`_updatedAt` sort keys are
  * injected to match what `Projection.injectFrameworkOnCreate` writes on a real create.
  */
def row[A](value: A)(using me: MarcelEntity[A]): TestRow =
  val ed = me.entityDef
  val encoded = encodeAsMap(value)(using ed.encoder)
  val ff = ed.frameworkFields
  val idField = ff.map(_.id).getOrElse("id")
  val refStr = encoded.get(idField).flatMap(_.asString).getOrElse {
    throw TestDbError(List(DbInconsistency.MissingId(ed.name)))
  }
  val createdAt =
    encoded.getOrElse(ff.map(_.createdAt).getOrElse("createdAt"), Json.fromLong(0L))
  val updatedAt =
    encoded.getOrElse(ff.map(_.updatedAt).getOrElse("updatedAt"), Json.fromLong(0L))
  val instance = encoded
    .updated(idField, Json.fromString(refStr)) // pin id == ref, like the projection
    .updated(EntityRecord.CreatedAtField, createdAt)
    .updated(EntityRecord.UpdatedAtField, updatedAt)
  new TestRow(ed.name, Ref(refStr), instance)

extension [S](db: TypedDb[S])
  /** Assert that a db built without `TestDb.of` is referentially consistent against schema `S`.
    * Returns the db for chaining; throws [[TestDbError]] on the first dangling ref or off-schema
    * entity: `TypedDb.detached[Schema](raw).assertConsistent()`.
    */
  inline def assertConsistent(): TypedDb[S] =
    DbConsistency.assertConsistent(db.rawDb, Schema.entitiesOf[S])
    db

  /** The single row of entity `A` in this db, decoded. Fails, listing the ids present, when there
    * are zero or several rows, or when the row does not decode.
    *
    * {{{
    * val project = db.expectOnly[Project]
    * assertEquals(project.name, "My Project")
    * }}}
    */
  def expectOnly[A](using ed: EntityDef[A]): A =
    // Cardinality is checked on the RAW slice: `EntityView.all` silently drops rows that fail to
    // decode, so counting decoded values would let "one valid row + one malformed row" pass an
    // exactly-one oracle.
    val raw = db.rawDb.getOrElse(ed.name, Map.empty)
    raw.keys.toList match
      case _ :: Nil =>
        db.view[A].all match
          case a :: Nil => a
          case _ =>
            throw AssertionError(
              s"expectOnly[${ed.name.value}]: the single stored row failed to decode into " +
                s"${ed.name.value} — the persisted shape doesn't match the entity"
            )
      case Nil =>
        throw AssertionError(
          s"expectOnly[${ed.name.value}]: expected exactly 1 row, found none — " +
            "the command under test persisted nothing (rejected? wrong entity?)"
        )
      case refs =>
        val ids = refs.map(_.value).sorted
        throw AssertionError(
          s"expectOnly[${ed.name.value}]: expected exactly 1 row, found ${ids.size} " +
            s"(ids: ${ids.mkString(", ")}) — use expectRow(id) or .view[A].where(...) instead"
        )

  /** The row of entity `A` with the given id, decoded. Fails loudly when it's missing (listing the
    * ids actually present) or when it exists but doesn't decode — never lets a lookup miss degrade
    * into an unasserted branch.
    */
  def expectRow[A](id: String)(using ed: EntityDef[A]): A =
    db.view[A].findByRef(Ref(id)).getOrElse {
      val slice = db.rawDb.getOrElse(ed.name, Map.empty)
      if slice.contains(Ref(id)) then
        throw AssertionError(
          s"expectRow[${ed.name.value}]('$id'): the row exists but failed to decode into " +
            s"${ed.name.value} — the persisted shape doesn't match the entity"
        )
      else
        val ids = slice.keys.map(_.value).toList.sorted
        val present =
          if ids.isEmpty then "no rows at all" else s"ids present: ${ids.mkString(", ")}"
        throw AssertionError(s"expectRow[${ed.name.value}]('$id'): no such row — $present")
    }

  /** Typed-ref overload of [[expectRow]] for call sites that already hold a `RefTo[A]`. */
  @annotation.targetName("expectRowByRefTo")
  def expectRow[A](ref: RefTo[A])(using EntityDef[A]): A =
    db.expectRow[A](ref.toRef.value)

/** A single way a seeded test Db can be inconsistent. Carried by [[TestDbError]] so a failure names
  * every problem at once rather than one-at-a-time.
  */
enum DbInconsistency:
  /** A ref field points at an id that has no row in the seeded Db. */
  case DanglingRef(
      fromEntity: EntityName,
      fromRef: Ref,
      field: String,
      target: EntityName,
      targetRef: String
  )

  /** Two or more rows were seeded with the same `(entity, id)` — the later one silently overwrites
    * the earlier, so a test that thinks it seeded N rows actually has fewer.
    */
  case DuplicateSeed(entity: EntityName, ref: Ref, count: Int)

  /** A row was seeded for an entity that isn't declared in the schema `S` being checked. */
  case UnknownEntity(entity: EntityName)

  /** A wrapped value encoded without an `id` field — should be impossible for a `derives
    * MarcelEntity` value, kept as a defensive guard.
    */
  case MissingId(entity: EntityName)

  def describe: String = this match
    case DanglingRef(fe, fr, field, target, tref) =>
      s"dangling ref '$tref' from ${fe.value}.$field (row ${fe.value}/${fr.value}) — " +
        s"no ${target.value} with id '$tref' was seeded"
    case DuplicateSeed(e, r, n) =>
      s"duplicate seed for ${e.value}/${r.value} ($n rows share that id — later rows silently " +
        "overwrite earlier ones; give each fixture a distinct id)"
    case UnknownEntity(e) =>
      s"entity '${e.value}' has a seeded row but is not declared in the schema being checked"
    case MissingId(e) =>
      s"a seeded ${e.value} value encoded without an 'id' field"

/** Thrown by [[TestDb.of]] / [[assertConsistent]] when a fixture is internally inconsistent. A
  * programmer error in the test setup, not a domain error — surfaces as a loud, listing-every-cause
  * test failure instead of a vacuous green assertion.
  */
final class TestDbError(val problems: List[DbInconsistency])
    extends RuntimeException(TestDbError.render(problems))

object TestDbError:
  private def render(problems: List[DbInconsistency]): String =
    val plural = if problems.sizeIs == 1 then "problem" else "problems"
    val header = s"TestDb integrity check failed (${problems.size} $plural):"
    (header :: problems.map(p => s"  - ${p.describe}")).mkString("\n")

/** Low-level referential-integrity check shared by [[TestDb.of]] and [[assertConsistent]]. Public
  * (not `private`) so the inline call sites resolve it across the framework jar boundary — prefer
  * `TestDb.of` / `db.assertConsistent()` over calling this directly.
  */
object DbConsistency:

  /** Assemble the rows into a `RawDb` and throw if anything is inconsistent. */
  def buildOrThrow(rows: Seq[TestRow], schemaDefs: List[EntityDef[?]]): RawDb =
    val duplicates = rows
      .groupBy(r => (r.entity, r.ref))
      .collect {
        case ((entity, ref), group) if group.sizeIs > 1 =>
          DbInconsistency.DuplicateSeed(entity, ref, group.size)
      }
      .toList
    val raw = rows.foldLeft(Map.empty: RawDb) { (acc, r) =>
      acc.updated(r.entity, acc.getOrElse(r.entity, Map.empty).updated(r.ref, r.instance))
    }
    val problems = duplicates ++ inconsistencies(raw, schemaDefs)
    if problems.nonEmpty then throw TestDbError(problems)
    raw

  /** Throw if an already-built `RawDb` is referentially inconsistent against `schemaDefs`. */
  def assertConsistent(raw: RawDb, schemaDefs: List[EntityDef[?]]): Unit =
    val problems = inconsistencies(raw, schemaDefs)
    if problems.nonEmpty then throw TestDbError(problems)

  /** All dangling refs + off-schema entities in `raw`, order-independent. */
  private def inconsistencies(raw: RawDb, schemaDefs: List[EntityDef[?]]): List[DbInconsistency] =
    val byName = SystemEntities.merged(schemaDefs).map(ed => ed.name -> ed).toMap
    val unknown =
      raw.keysIterator.filterNot(byName.contains).map(DbInconsistency.UnknownEntity.apply).toList
    val dangling =
      for
        (entity, instances) <- raw.toList
        ed <- byName.get(entity).toList
        (ref, instance) <- instances.toList
        case (field, FieldDef.Ref(_, target, _)) <- ed.fields.toList
        // Absent / null / non-string ref value → skip, exactly as the writer skips null on a
        // non-required field. A ref that IS set must resolve to a seeded row.
        refStr <- instance.get(field).flatMap(_.asString).toList
        if raw.get(target).flatMap(_.get(Ref(refStr))).isEmpty
      yield DbInconsistency.DanglingRef(entity, ref, field, target, refStr)
    unknown ++ dangling
