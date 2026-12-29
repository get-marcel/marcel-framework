package marcel.evolution

import marcel.codec.EpochMillis
import marcel.core.{EntityDef, EntityName, FrameworkErrors, MarcelError, Version}
import marcel.macros.SchemaEvolutionMacros

import io.circe.{Decoder, Encoder, Json}

import java.time.Instant
import scala.annotation.unused

/** A single schema-shape change targeting one entity, contributed by a `Migration`. The position
  * (which version it represents) is derived from the lex order of the parent migration's name — see
  * `MigrationRegistry.fromMigrations`.
  */
case class SchemaEvolution(
    entity: EntityName,
    steps: List[SchemaEvolutionStep]
)

/** Atomic reshape primitive applied during projection (lazy on read). Each step rewrites the stored
  * `Map[String, Json]` for an entity instance; nothing touches disk. The typed builder in
  * `EvolutionBuilder` constructs these via macros that compile-check against the case class's
  * current shape; `Custom` is the untyped escape hatch.
  */
enum SchemaEvolutionStep:
  case AddField(name: String, default: Json)
  case RemoveField(name: String)
  case RenameField(from: String, to: String)
  case TransformField(name: String, f: Json => Json)
  case Custom(transform: Map[String, Json] => Map[String, Json])

object SchemaEvolutionStep:
  /** What `AddField` makes of a row, or of the fields of one event. */
  private[marcel] def addField(
      fields: Map[String, Json],
      name: String,
      default: Json
  ): Map[String, Json] =
    if fields.contains(name) then fields else fields.updated(name, default)

  private[marcel] def removeField(fields: Map[String, Json], name: String): Map[String, Json] =
    fields - name

/** Thrown during projection when a `transformField` adapter is handed a stored value that does not
  * decode as the declared `OldT`. This means the evolution's `OldT` doesn't match what is actually
  * in the log — silently passing the raw value through (the old behavior) let wrong-but-decodable
  * values survive the migration unnoticed. Loud failure surfaces the mismatch at boot/replay, the
  * framework's chosen loud channel. `Projection` prefixes the message with `entity/ref` so the
  * failing row is identifiable.
  */
final case class TransformFieldDecodeError(detail: String)
    extends MarcelError(FrameworkErrors.TransformFieldDecodeFailed, detail)

/** Thrown during projection when a `renameField` evolution finds the stored row already carrying
  * the TARGET key with a value DIFFERENT from the source key's. Picking either value silently (the
  * old behavior let the renamed value clobber the existing one) hides data loss — the row has
  * drifted from what the evolution chain assumes, and only a human can decide which value is right.
  * Loud failure at boot/replay is the framework's chosen channel. The message carries `entity/ref`
  * plus both values so the failing row is identifiable from the error alone. If both keys hold the
  * SAME value there is no ambiguity and the rename proceeds silently.
  */
final case class RenameFieldCollisionError(detail: String)
    extends MarcelError(FrameworkErrors.RenameFieldCollision, detail)

/** Indexed view over an app's `List[Migration]`: for each entity, the evolutions targeting it in
  * apply order (lex by `Migration.name`). The current version of an entity is `1 + count` of its
  * evolutions — an entity with no evolutions stays at v1 (its original shape from `derives
  * MarcelEntity`).
  */
final case class MigrationRegistry(byEntity: Map[EntityName, List[SchemaEvolution]]):
  def currentVersionOf(entity: EntityName): Version =
    Version(1 + byEntity.getOrElse(entity, Nil).size)

  def evolutionsFor(entity: EntityName): List[SchemaEvolution] =
    byEntity.getOrElse(entity, Nil)

object MigrationRegistry:
  val empty: MigrationRegistry = MigrationRegistry(Map.empty)

  /** Build a registry from a list of migrations. Migrations are first sorted lex by `name`
    * (yyyy-mm-dd_<slug> convention → lex == chronological), then their `schemaEvolutions` are
    * grouped by entity preserving that order. The order of `migrations` in the input list is
    * therefore irrelevant — apps cannot accidentally rely on declaration order.
    */
  def fromMigrations(migrations: List[Migration[?]]): MigrationRegistry =
    MigrationRegistry(inOrder(migrations).map(_._2).groupBy(_.entity))

  /** Each evolution with the migration that declares it, in the order they apply. */
  private[marcel] def inOrder(
      migrations: List[Migration[?]]
  ): List[(Migration[?], SchemaEvolution)] =
    migrations
      .sortBy(_.name)
      .flatMap(migration => migration.schemaEvolutions.map(migration -> _))

//
// `evolutionFor[E]` is the entry point used in `Migration.schemaEvolutions`. It returns an
// `EvolutionBuilder[E]` whose step methods are macros that type-check against E's current case
// class shape — addField requires the field to exist, removeField requires it to be gone,
// renameField requires `from` gone + `to` present, transformField requires the lambda's return
// type to match the field's type. The macro additionally summons `Encoder[fieldType]` for
// `addField` defaults so the JSON shape is guaranteed to round-trip through the entity's codec.

/** Mutable-by-`append`, immutable-by-reference: each builder method returns a NEW
  * `EvolutionBuilder[E]` carrying the added step. The entity name is fixed once at construction
  * (from `EntityDef[E]`) — apps don't see the `EntityName` value, only `[E]` at the type level.
  *
  * Terminate the chain with `.build` to produce the `SchemaEvolution` that the framework consumes.
  */
final class EvolutionBuilder[E](
    val entity: EntityName,
    val steps: List[SchemaEvolutionStep] = Nil
):
  /** Framework-internal: append a pre-built step. The typed builder methods all funnel here. */
  def append(step: SchemaEvolutionStep): EvolutionBuilder[E] =
    new EvolutionBuilder[E](entity, steps :+ step)

  /** Materialize the accumulated steps as a `SchemaEvolution` ready for inclusion in a
    * `Migration.schemaEvolutions` list. Explicit (no implicit conversion) so app code can be read
    * top-to-bottom without language-flag surprises.
    */
  def build: SchemaEvolution = SchemaEvolution(entity, steps)

  /** Add a field that is now present on `E`'s case class. The macro requires `name` to exist on
    * `E`'s case fields (otherwise: compile error listing the available fields) and `default`'s
    * static type to be a subtype of the field's type. The default is encoded via the field's
    * `Encoder` summoned at compile time — defaults that don't have an Encoder in scope fail at
    * compile time too.
    *
    * Local givens for `java.time.Instant` are injected before the splice so an `Instant` default
    * encodes as a JSON number (epoch millis) matching `FieldDef.DateTime`. Without this, circe's
    * default ISO-8601 string encoder would win when the migration file doesn't `import
    * marcel.given`, and the projection would write the wrong shape on read.
    */
  inline def addField[T](inline name: String, default: T): EvolutionBuilder[E] =
    @unused given Encoder[Instant] = EpochMillis.instantEncoder
    @unused given Decoder[Instant] = EpochMillis.instantDecoder
    EvolutionBuilder.addFieldMacroImpl[E, T](this, name, default)

  /** Remove a field that has been deleted from `E`'s case class. The macro requires `name` to be
    * absent from `E`'s current case fields — catches the typo of declaring `removeField("oldName")`
    * while the field is still on the case class (silent no-op otherwise, since projection ignores
    * keys it doesn't recognize at decode time).
    */
  inline def removeField(inline name: String): EvolutionBuilder[E] =
    ${ SchemaEvolutionMacros.removeField[E]('this, 'name) }

  /** Rename a field. The macro requires `from` to be absent from `E`'s current case fields (the old
    * name) and `to` to be present (the new name). Both invariants together catch the common shape
    * mistakes (forgot to rename in the case class; mistyped one of the names).
    */
  inline def renameField(inline from: String, inline to: String): EvolutionBuilder[E] =
    ${ SchemaEvolutionMacros.renameField[E]('this, 'from, 'to) }

  /** Transform a field's stored value via a typed function. `OldT` is the value's type as stored
    * BEFORE this evolution (must be passed explicitly — it has typically disappeared from the case
    * class); `NewT` is inferred from the lambda's return type and must match the field's current
    * type on `E`. The decoder for `OldT` and the encoder for `NewT` are summoned inside the macro
    * at the splice site — local givens injected by the inline body (notably for
    * `java.time.Instant`) take precedence over circe's defaults.
    *
    * Curried-types pattern: Scala 3 has no partial type-application, so `transformField[OldT]`
    * returns a `TransformFieldPartial[E, OldT]` whose `.apply[NewT](...)` is what actually fires
    * the macro. Call sites like `b.transformField[Status]("status", _.ordinal)` get the `.apply`
    * for free (Scala omits the dot-apply silently).
    */
  inline def transformField[OldT]: TransformFieldPartial[E, OldT] =
    new TransformFieldPartial[E, OldT](this)

  /** Untyped escape hatch for reshapes that don't fit the typed primitives (e.g. collapsing two
    * fields, splitting one, conditional logic on the row's content). The transform function
    * receives and returns the raw `Map[String, Json]` for the entity instance. No type checks.
    * Prefer the typed methods whenever the change can be expressed with them.
    */
  def custom(fn: Map[String, io.circe.Json] => Map[String, io.circe.Json]): EvolutionBuilder[E] =
    append(SchemaEvolutionStep.Custom(fn))

/** Carrier for the curried-types pattern used by `transformField[OldT]`. `.apply[NewT](name,
  * transform)` is the macro-firing step that produces the actual `SchemaEvolutionStep`. The codecs
  * for `OldT` / `NewT` are summoned inside the macro — local givens for `java.time.Instant`
  * (injected by the inline body) override circe's defaults.
  */
final class TransformFieldPartial[E, OldT](val builder: EvolutionBuilder[E]):
  inline def apply[NewT](
      inline name: String,
      transform: OldT => NewT
  ): EvolutionBuilder[E] =
    @unused given Encoder[Instant] = EpochMillis.instantEncoder
    @unused given Decoder[Instant] = EpochMillis.instantDecoder
    TransformFieldPartial.transformFieldMacroImpl[E, OldT, NewT](builder, name, transform)

object TransformFieldPartial:
  inline def transformFieldMacroImpl[E, OldT, NewT](
      inline b: EvolutionBuilder[E],
      inline name: String,
      inline transform: OldT => NewT
  ): EvolutionBuilder[E] =
    ${ SchemaEvolutionMacros.transformField[E, OldT, NewT]('b, 'name, 'transform) }

/** Start a schema evolution for entity `E`. Requires `EntityDef[E]` in scope, which apps get for
  * free via `derives MarcelEntity`. The entity name is sourced from the EntityDef so app code never
  * types it as a string.
  */
def evolutionFor[E](using ed: EntityDef[E]): EvolutionBuilder[E] =
  new EvolutionBuilder[E](ed.name, Nil)

object EvolutionBuilder:
  /** Inner inline that holds the `addField` macro splice — see `EvolutionBuilder.addField` for the
    * given-injection rationale. Split because Scala 3 requires `inline def foo: T = ${ impl(...) }`
    * to have the splice as the only statement on the RHS; the outer inline injects givens via a
    * block expression, then delegates here.
    */
  inline def addFieldMacroImpl[E, T](
      inline b: EvolutionBuilder[E],
      inline name: String,
      default: T
  ): EvolutionBuilder[E] =
    ${ SchemaEvolutionMacros.addField[E, T]('b, 'name, 'default) }
