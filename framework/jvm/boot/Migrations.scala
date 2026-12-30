package marcel.boot

import marcel.core.*
import marcel.effects.*
import marcel.evolution.*
import marcel.read.*
import marcel.rules.*
import marcel.runtime.*
import marcel.runtime.db.EntityTable

import cats.effect.IO

/** JVM test helpers that run a `Migration` through the boot-time fold. */
object Migrations:

  /** Run a list of pending migrations against loose rows (a detached db), returning the
    * post-migration rows and the events emitted across all migrations. Skips migrations whose name
    * is already in `MigrationRecord.all` on the input db — same idempotency rule as the boot path.
    * As at boot, a row that decodes reaches them with its declared fields alone, null where one has
    * no value.
    *
    * Writes nothing to disk. Failures (handler IO error, structural rejection, uniqueness
    * violation) raise a `RuntimeException` exactly as in the boot path.
    *
    * Note: `defs` MUST include `MigrationRecord` (the framework otherwise injects it). Callers
    * typically build this from `schemaEntities.list :+ MarcelEntity.of[MigrationRecord]`.
    */
  def runAllPure(
      initialDb: RawDb,
      defs: Map[EntityName, EntityDef[?]],
      migrations: List[Migration[?]],
      invariants: InvariantSet = InvariantSet.empty,
      writeConstraints: WriteConstraintSet = WriteConstraintSet.empty,
      eventHandlerKeysByType: Map[String, List[String]] = Map.empty,
      registeredEffectTypes: Set[String] = Set.empty,
      registeredJobTypes: Set[String] = Set(
        BuiltInJobTypes.EventHandling,
        BuiltInJobTypes.DelayedEmission,
        BuiltInJobTypes.CronExecution,
        BuiltInJobTypes.TemporalRuleExecution
      ),
      effectDeliveryModes: Option[Map[String, EffectDeliveryMode]] = None,
      clock: marcel.effects.Clock = marcel.effects.SystemClock,
      random: marcel.effects.Random = marcel.effects.SecureRandomPort
  ): IO[(RawDb, List[Event])] =
    val registry = MigrationRegistry.fromMigrations(migrations)
    Runtime
      .foldPendingMigrations(
        TypedDb.detached(heldInTables(initialDb, defs)),
        defs,
        invariants,
        writeConstraints,
        migrations,
        registry,
        eventHandlerKeysByType,
        registeredEffectTypes,
        registeredJobTypes,
        effectDeliveryModes,
        clock = clock,
        random = random
      )

  private def heldInTables(db: RawDb, defs: Map[EntityName, EntityDef[?]]): RawDb =
    db.map((entity, rows) =>
      entity -> defs.get(entity).filterNot(_.ephemeral).fold(rows) { definition =>
        val table = EntityTable(definition, groupings = Nil, lookup = None)
        rows.map((ref, row) => ref -> table.held(ref, row))
      }
    )
