package marcel.evolution

import marcel.async.AsyncWriteScope
import marcel.codec.UuidV7Derivation
import marcel.core.{EventDraft, RefTo}
import marcel.macros.MigrationMacros
import marcel.policy.ScopeGrant
import marcel.read.TypedDb

import java.time.{LocalDate, ZoneOffset}

/** A `Migration` is the unit of evolving an app's domain model. It can carry up to two facets, both
  * optional:
  *
  *   - `schemaEvolutions`: lazy on-read shape changes for one or more entities
  *     (add/remove/rename/transform a field). Applied during projection at every replay. NEVER
  *     rewrites the log.
  *   - `run`: a one-shot, boot-time operation that emits N events in a single atomic batch. Use for
  *     materializing new entities, backfilling refs, etc. — anything that needs to read the whole
  *     `Db` and produce events touching multiple rows. Runs ONCE per `name`; subsequent boots skip
  *     via the `MigrationRecord` marker.
  *
  * Either facet can be empty (defaults). A schema-only migration overrides only `date` + `slug` +
  * `schemaEvolutions`; a data-only migration overrides `date` + `slug` + `run`; mixed migrations
  * override all three.
  *
  * Migrations are immutable once shipped. Editing, renaming or deleting a migration that has
  * already been applied to a log crashes boot loudly (integrity check in `Runtime.create`). To
  * "fix" a shipped migration, write a NEW one with a new `date`/`slug`.
  *
  * `name` is `date + "_" + slug` (e.g. `2026-05-11_split_chat`). Lex sort by name determines order
  * across the chain — so declaration order in `MarcelApp.migrations` is irrelevant; the framework
  * re-orders by name internally.
  */
trait Migration[S]:
  /** The date this migration was authored. Combined with `slug` to form `name`; also used as the
    * timestamp portion of UUIDv7s derived via `stableRef`.
    */
  def date: LocalDate

  /** Identifier suffix, kebab/snake-case. Together with `date` it forms `name` and seeds the hash
    * portion of `stableRef` UUIDs. Must be unique among migrations sharing a date.
    */
  def slug: String

  /** Derived: `date + "_" + slug`. Final — overriding is rejected at compile time (and would also
    * break the date/slug contract `stableRef` relies on).
    */
  final def name: String = s"${date}_$slug"

  def schemaEvolutions: List[SchemaEvolution] = Nil

  /** Capability propagated to durable app work enqueued by this trusted boot-time origin. Immediate
    * migration writes remain fully trusted; delayed/event/effect/job work must declare its bounded
    * post-boot authority explicitly.
    */
  def asyncWriteScope: AsyncWriteScope = AsyncWriteScope.none

  /** Unrestricted scope grants and revocations for trusted boot-time migrations. Grant against a
    * newly created User preview in the same batch, or an existing User read by its known ID. A
    * grant does not admit the account: admission requires an ID-linked Active `AppMembership`.
    * Framework-reserved scopes such as `marcel:admin` must be granted explicitly. A failed grant
    * must abort the migration rather than be discarded.
    */
  protected final def scopeGrant: ScopeGrant = ScopeGrant.unrestricted

  /** Boot-time data emission. Runs once per `name` — but "once" is only durable AFTER the migration
    * batch (with its `MigrationRecord` marker) is fsynced: a crash before the marker append, or a
    * validation failure of the batch, retries the whole migration on the next boot. So `run` holds
    * only `ReadEffect`: it reads and returns drafts. An app event, effect or job among those drafts
    * must be permitted by [[asyncWriteScope]], or boot fails.
    *
    * Immediate writes may create, update or delete `AppMembership` and `AccessApplication` with the
    * existing typed events, alongside User, credential and scope changes. Structural validation
    * applies atomically; cross-record admission checks see the completed batch. Ordinary people
    * permissions do not apply. `BuilderBootstrap` and scheduled admission writes remain forbidden.
    * For a new account, emit the User before its ID-linked Active membership and optional password
    * credential. Repair an applied seed with a new migration targeting existing IDs, never by
    * editing the seed or relying on a mutable email address to identify the account.
    *
    * `run` also receives `Clock` and `Random`. A migration MAY read the clock or draw random bits —
    * it runs ONCE at boot, outside replay, and the value it produces is frozen into the emitted
    * events, so it never diverges on a subsequent boot. Dates relative to boot in a demo seed (e.g.
    * "created 3 days ago") are a legitimate, intended use. Use the injected `clock`/`random`
    * (`clock.now_!()`, `random.nextUuid_!()`) instead of `Instant.now()` / `SecureRandom` so tests
    * can inject `FrozenClock` / `SeededRandom` for deterministic seeds. See the `data-migration`
    * and `clock-and-random` skills.
    */
  def run(using
      db: TypedDb[S],
      clock: marcel.effects.Clock,
      random: marcel.effects.Random,
      cap: marcel.effects.ReadEffect
  ): List[EventDraft] = Nil

  private[marcel] final def runOn(
      db: TypedDb[Any],
      clock: marcel.effects.Clock,
      random: marcel.effects.Random
  )(using marcel.effects.ReadEffect): List[EventDraft] =
    given TypedDb[S] = db.as[S]
    given marcel.effects.Clock = clock
    given marcel.effects.Random = random
    run

  //
  // Tracks every slot that has been minted on this Migration instance. A second call with the same
  // `slot` throws — the framework detects this at boot time (see Migrations.runAll) and surfaces
  // it as a clear failure. The set is a LinkedHashSet so iteration order matches insertion order
  // for any future diagnostics that want to list slots in declaration order.

  private val usedSlots: scala.collection.mutable.LinkedHashSet[String] =
    scala.collection.mutable.LinkedHashSet.empty

  /** Framework-internal entry point invoked by the `stableRef` inline method (in
    * `migration_macros`) after compile-time slot literal validation. Apps never call this directly.
    *
    * Throws `IllegalStateException` if `slot` has already been used on this Migration object — each
    * `stableRef("...")` call within a single migration must use a distinct slot string. The boot
    * path (Migrations.runAll) catches and re-raises this with the migration's name attached.
    */
  private[marcel] def stableRefRuntime[E](slot: String): RefTo[E] =
    if !usedSlots.add(slot) then
      throw new IllegalStateException(
        s"Migration $name: stableRef slot \"$slot\" used twice. " +
          "Each stableRef call within a migration must use a distinct slot string."
      )
    val dayStart = date.atStartOfDay(ZoneOffset.UTC).toInstant
    RefTo[E](UuidV7Derivation.deriveStableUuidV7(dayStart, s"$name:$slot"))

  /** Deterministic UUIDv7 derived from this migration's `(date, name, slot)`. Use to bridge a
    * `schemaEvolutions` default and a `run`-emitted entity that must share a ref — declare the
    * stableRef as a `val` at the top of the Migration object, reference it from both halves, and
    * pass `refOverride = Some(RefTarget.Resolved(theRef))` to `createEntity` in `run`.
    *
    * `slot` must be a kebab-case string literal (`^[a-z][a-z0-9-]*$`) — enforced at compile time.
    * Each `stableRef("...")` call within a single migration must use a distinct slot string;
    * duplicates throw at construction time and crash boot with a clear message.
    */
  inline protected final def stableRef[E](inline slot: String): RefTo[E] =
    ${ MigrationMacros.deriveStableRef[E]('this, 'slot) }
