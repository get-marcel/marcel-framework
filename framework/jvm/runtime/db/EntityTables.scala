package marcel.runtime.db

import marcel.appaccess.MembershipKey
import marcel.auth.ExternalIdentity
import marcel.core.*
import marcel.effects.TrackedEffectKey
import marcel.entity.UserKey
import marcel.evolution.{Migration, MigrationRegistry, SchemaEvolution, SchemaEvolutionStep}
import marcel.jobs.TrackedJobKey
import marcel.read.{RowGrouping, RowLookup}

import cats.syntax.all.*
import io.circe.syntax.*

import java.security.MessageDigest
import java.util.{HexFormat, Locale}

/** One table per durable entity, for the rows that the code named by `stamp` computes. */
private[marcel] final case class EntityTables private (
    tables: List[EntityTable],
    evolutions: Map[EntityName, List[SchemaEvolution]],
    stamp: Either[BuildFingerprint.Unavailable, TablesStamp]
):
  import TablesUpdate.*

  private val byEntity = tables.map(table => table.entity -> table).toMap

  def tableOf(entity: EntityName): Option[EntityTable] = byEntity.get(entity)

  /** How tables that the code named by `stored` computed become the tables of this code, named by
    * `current`.
    */
  def updateFrom(stored: TablesStamp, current: TablesStamp): Either[Obstacle, TablesUpdate] =
    val withoutTable =
      (stored.evolutions.keySet ++ current.evolutions.keySet)
        .filterNot(entity => stored.tables.contains(entity) && current.tables.contains(entity))
    for
      _ <- Either.cond(stored.libraries == current.libraries, (), Obstacle.OtherLibraries)
      _ <- withoutTable
        .find(entity => stored.evolutions.get(entity) != current.evolutions.get(entity))
        .map(Obstacle.EditedEvolution(_))
        .toLeft(())
      changed <- tables
        .filter(table => stored.tables.contains(table.entity))
        .flatTraverse(table => changeOf(table, stored, current).map(_.toList))
    yield TablesUpdate(
      added = tables.filterNot(table => stored.tables.contains(table.entity)),
      removed = stored.tables.keySet.diff(current.tables.keySet).toList,
      changed
    )

  private def changeOf(
      table: EntityTable,
      stored: TablesStamp,
      current: TablesStamp
  ): Either[Obstacle, Option[Change]] =
    val entity = table.entity
    val (before, after) = (stored.tables(entity), current.tables(entity))
    val applied = stored.evolutions.getOrElse(entity, Nil)
    val declared = current.evolutions.getOrElse(entity, Nil)
    val evolution = RowEvolution(
      entity,
      evolutions.getOrElse(entity, Nil).drop(applied.size).flatMap(_.steps),
      after.defaults,
      legacyFrameworkFields ++
        after.frameworkFields.toList.flatMap(names =>
          List(names.id, names.createdAt, names.updatedAt)
        )
    )
    val keepsRows = applied == declared && before.defaults == after.defaults
    for
      _ <- Either.cond(declared.startsWith(applied), (), Obstacle.EditedEvolution(entity))
      _ <- Either.cond(
        before.frameworkFields == after.frameworkFields,
        (),
        Obstacle.OtherFrameworkFields(entity)
      )
      // The keys beside the table would have to follow the rows.
      _ <- Either.cond(keepsRows || table.keys.isEmpty, (), Obstacle.OtherDefaults(entity))
      _ <- evolution.checkDefaults(before.defaults)
    yield Option.unless(keepsRows && before == after)(
      Change(table, isSameShape = before.shape == after.shape, evolution)
    )

private[marcel] object EntityTables:
  /** Definitions that one class path makes at runtime with other values get one stamp, so a test
    * that edits code in a migration must rename it, and one that edits an invariant must open
    * another database file.
    */
  def of(
      entities: List[EntityDef[?]],
      migrations: List[Migration[?]],
      groupings: List[RowGrouping[?]],
      build: Either[BuildFingerprint.Unavailable, BuildFingerprint],
      groupingsDefinedIn: Option[Class[?]] = None
  ): EntityTables =
    val tables = durable(entities).map(entity => entity -> tableFor(entity, groupings))
    val stamp = build.map { fingerprint =>
      val appCode = AppCode(getClass.getClassLoader)
      TablesStamp(
        fingerprint.libraries,
        evolutionStamps(migrations, fingerprint, appCode),
        tables.map { (entity, table) =>
          val isGrouped = groupings.exists(_.entity == entity.name)
          val code = (entity.definedIn :: Option.when(isGrouped)(groupingsDefinedIn).toList)
            .traverse(_.flatMap(appCode.fingerprintFrom))
          entity.name -> tableStamp(entity, table, code.getOrElse(List(fingerprint.text)))
        }.toMap
      )
    }
    EntityTables(tables.map(_._2), MigrationRegistry.fromMigrations(migrations).byEntity, stamp)

  private def tableStamp(entity: EntityDef[?], table: EntityTable, code: List[String]) =
    TablesStamp.Table(
      entity.frameworkFields,
      entity.fields.flatMap((field, shape) => shape.defaultValue.map(field -> _)),
      shape = digestOf(table.createTable :: table.createIndexes),
      code = digestOf(
        code ::: entity.uniqueness.map(_.toString) :::
          entity.fields.toList.sortBy(_._1).map((field, shape) => s"$field=$shape")
      )
    )

  private def evolutionStamps(
      migrations: List[Migration[?]],
      build: BuildFingerprint,
      appCode: AppCode
  ): Map[EntityName, List[List[String]]] =
    migrations
      .sortBy(_.name)
      .flatMap(migration => migration.schemaEvolutions.map(migration -> _))
      .groupMap((_, evolution) => evolution.entity)((migration, evolution) =>
        // An instance of a class can hold values that its code does not show.
        def code =
          Option
            .when(migration.getClass.getName.endsWith("$"))(migration.getClass)
            .flatMap(appCode.fingerprintFrom)
            .getOrElse(build.text)
        evolution.steps.map(stepStamp(_, code))
      )

  private def stepStamp(step: SchemaEvolutionStep, code: => String): String =
    val parts = step match
      case SchemaEvolutionStep.AddField(name, default) =>
        List("add", name, default.noSpacesSortKeys)
      case SchemaEvolutionStep.RemoveField(name) => List("remove", name)
      case SchemaEvolutionStep.RenameField(from, to) => List("rename", from, to)
      case SchemaEvolutionStep.TransformField(name, _) => List("transform", name, code)
      case SchemaEvolutionStep.Custom(_) => List("custom", code)
    parts.asJson.noSpaces

  private def digestOf(parts: List[String]): String =
    HexFormat.of.formatHex(
      MessageDigest.getInstance("SHA-256").digest(parts.asJson.noSpaces.getBytes("UTF-8"))
    )

  private val lookups: List[RowLookup[?]] =
    List(
      TrackedJobKey.lookup,
      TrackedEffectKey.lookup,
      UserKey.lookup,
      MembershipKey.lookup,
      ExternalIdentity.lookup
    )

  /** Names SQLite would take for the same table or column; it ignores letter case. */
  def nameClashes(
      entities: List[EntityDef[?]],
      groupings: List[RowGrouping[?]]
  ): List[String] =
    clashing(durable(entities).map(_.name.value)).map(names =>
      s"entities ${names.mkString(", ")} differ only in letter case"
    ) ++ durable(entities).flatMap(entity =>
      clashing(entity.fields.keys.toList.sorted).map(names =>
        s"${entity.name.value}: fields ${names.mkString(", ")} differ only in letter case"
      ) ++ tableFor(entity, groupings).reservedFields.map(field =>
        s"${entity.name.value}: field $field has the name of a column the framework adds"
      )
    )

  private def tableFor(entity: EntityDef[?], groupings: List[RowGrouping[?]]): EntityTable =
    EntityTable(
      entity,
      groupings.filter(_.entity == entity.name),
      lookups.find(_.entity == entity.name && entity.system)
    )

  // The log cannot rebuild an ephemeral entity, so it has no table.
  private def durable(entities: List[EntityDef[?]]): List[EntityDef[?]] =
    entities.filterNot(_.ephemeral)

  private def clashing(names: List[String]): List[List[String]] =
    names.distinct.groupBy(_.toLowerCase(Locale.ROOT)).values.filter(_.size > 1).toList
