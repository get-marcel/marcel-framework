package marcel.evolution

import marcel.codec.*
import marcel.core.*
import marcel.entity.*

import java.time.Instant

/** Framework-owned marker recording that a `Migration` has been applied to this app's log. One row
  * per applied migration, keyed by `name`.
  *
  * Apps never declare this entity in their own Schema — the framework injects it into
  * `RuntimeOptions.entities` at boot. Handlers cannot emit events touching `MigrationRecord` (the
  * writer rejects them); only the internal `runPendingMigrations` boot path does.
  *
  * Idempotency works on two levels: (1) `runPendingMigrations` skips any migration whose name is
  * already in `MigrationRecord.all` (fast path); (2) `@uniqueKeys("name")` is the safety net
  * against a race that slips past the read-side check, surfacing as a `UNIQUENESS_VIOLATION`
  * conflict that aborts boot. (3) `assertNoMissingMigrations` at boot crashes loud if a recorded
  * marker has no corresponding `Migration` declared on `AppMain.migrations` — the only defense
  * against a developer deleting/renaming a shipped migration.
  */
@systemEntity
@uniqueKeys("name")
case class MigrationRecord(
    id: RefTo[MigrationRecord],
    createdAt: Instant,
    updatedAt: Instant,
    name: String
) extends Entity[MigrationRecord] derives MarcelCodec, MarcelEntity

case class NewMigrationRecord(name: String) derives MarcelCodec
