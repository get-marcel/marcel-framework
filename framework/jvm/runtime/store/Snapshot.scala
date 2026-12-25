package marcel.runtime.store

import marcel.runtime.*

import marcel.core.*
import marcel.server.*

import cats.effect.IO
import io.circe.syntax.*
import io.circe.{Decoder, Encoder}

import java.nio.file.{Files as JFiles, Path, StandardCopyOption}

/** On-disk cache of the projected state; the log stays the source of truth. */
final case class Snapshot(
    formatVersion: Int,
    frameworkVersion: Option[FrameworkVersion],
    schemaHash: String,
    /** Declared (not applied) migration names at write time, sorted. */
    declaredMigrations: List[String],
    /** The event id `db` was captured at. */
    cursor: EventId,
    db: RawDb
) derives Encoder.AsObject,
      Decoder

object SnapshotStore:

  // Bump when the snapshot header or a framework row shape changes.
  val FormatVersion: Int = 4

  /** Conventional sidecar path for an app's snapshot: next to the SQLite event db, mirroring
    * `effect-traces.jsonl`. One latest snapshot per app.
    */
  def pathFor(dbPath: Path): Path = dbPath.resolveSibling("snapshot.json")

  /** Pure stamp check; the cursor is checked at the boot call site. */
  def isValid(
      snap: Snapshot,
      frameworkVersion: Option[FrameworkVersion],
      schemaHash: String,
      declaredMigrations: Set[String]
  ): Boolean =
    snap.formatVersion == FormatVersion &&
      snap.frameworkVersion == frameworkVersion &&
      snap.schemaHash == schemaHash &&
      snap.declaredMigrations.sorted == declaredMigrations.toList.sorted

  /** Atomic, best-effort write that drops `@ephemeral` entities. */
  def write(
      path: Path,
      db: RawDb,
      cursor: EventId,
      frameworkVersion: Option[FrameworkVersion],
      schemaHash: String,
      declaredMigrations: List[String],
      entities: List[EntityDef[?]]
  ): IO[Unit] =
    IO.blocking {
      val ephemeralNames: Set[EntityName] =
        entities.filter(_.ephemeral).map(_.name).toSet
      val durableDb: RawDb = db.filterNot { case (name, _) => ephemeralNames.contains(name) }
      val snap = Snapshot(
        formatVersion = FormatVersion,
        frameworkVersion = frameworkVersion,
        schemaHash = schemaHash,
        declaredMigrations = declaredMigrations.sorted,
        cursor = cursor,
        db = durableDb
      )
      Option(path.getParent).foreach(JFiles.createDirectories(_))
      val tmp = path.resolveSibling(s"${path.getFileName}.tmp-${java.util.UUID.randomUUID()}")
      try
        // Inside the try so the finally deletes a partial temp file.
        JFiles.writeString(tmp, snap.asJson.noSpaces)
        JFiles.move(tmp, path, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING)
        (): Unit
      catch
        case _: java.nio.file.AtomicMoveNotSupportedException =>
          // Fall back to a plain replace where atomic moves are unsupported.
          JFiles.move(tmp, path, StandardCopyOption.REPLACE_EXISTING): Unit
      finally
        try JFiles.deleteIfExists(tmp): Unit
        catch case _: Throwable => ()
    }

  /** Load the snapshot if present and decodable. DEFENSIVE: a missing file, an IO error, or a
    * decode failure all yield `None` — never an exception. The caller treats `None` (and any failed
    * stamp check) as a cache miss and replays the whole log.
    */
  def load(path: Path): IO[Option[Snapshot]] =
    IO.blocking {
      if !JFiles.exists(path) then None
      else
        val raw = JFiles.readString(path)
        io.circe.parser.decode[Snapshot](raw).toOption
    }.handleError(_ => None)
