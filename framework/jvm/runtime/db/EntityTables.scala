package marcel.runtime.db

import marcel.appaccess.MembershipKey
import marcel.auth.ExternalIdentity
import marcel.core.*
import marcel.effects.TrackedEffectKey
import marcel.entity.UserKey
import marcel.evolution.{Migration, MigrationRegistry}
import marcel.jobs.TrackedJobKey
import marcel.read.{RowGrouping, RowLookup}
import marcel.rules.InvariantSet
import marcel.runtime.db.TablesStamp.{Step, WrittenJson}

import cats.syntax.all.*

import java.util.Locale

/** One table per durable entity, for the rows that the code named by `stamp` computes. */
private[marcel] final case class EntityTables private (
    tables: List[EntityTable],
    stamp: Either[BuildFingerprint.Unavailable, TablesStamp]
):
  import TablesUpdate.*

  private val byEntity = tables.map(table => table.entity -> table).toMap

  def tableOf(entity: EntityName): Option[EntityTable] = byEntity.get(entity)

  /** How tables that the code named by `stored` computed become these. */
  def updateFrom(stored: TablesStamp): Either[EntityTableRepo.Unusable, TablesUpdate] =
    for
      current <- stamp.leftMap(EntityTableRepo.Unusable.UnknownBuild(_))
      update <- updateBetween(stored, current).leftMap(EntityTableRepo.Unusable.CannotAdopt(_))
    yield update

  private def updateBetween(
      stored: TablesStamp,
      current: TablesStamp
  ): Either[Obstacle, TablesUpdate] =
    val (added, kept) =
      tables.partitionMap(table => stored.tableOf(table.entity).map(table -> _).toRight(table))
    val withoutRows = onlyWithoutRows(stored, current)
    for
      _ <- Either.cond(
        current.storedSamples.canGoOnFrom(stored.storedSamples),
        (),
        Obstacle.OtherStoredSamples
      )
      _ <- withoutRows.keys.toList.traverse_(checkEventsAlone(_, stored, current))
      changes <- kept.flatTraverse((table, before) =>
        changeOf(table, before, stored, current).map(_.toList)
      )
    yield TablesUpdate(
      added,
      stored.entities.keysIterator
        .filter(entity => stored.hasTable(entity) && !current.hasTable(entity))
        .toList,
      changes,
      withoutRows
    )

  // Events of deleted rows also go through each step, and may fail in it.
  private def checkEventsAlone(
      entity: EntityName,
      stored: TablesStamp,
      current: TablesStamp
  ): Either[Obstacle, Unit] =
    val (applied, declared) = (stored.evolutionsOf(entity), current.evolutionsOf(entity))
    val unchangedCount = applied.zip(declared).takeWhile(_ == _).size
    declared
      .drop(unchangedCount)
      .flatten
      .find {
        case _: Step.AddField | _: Step.RemoveField => false
        case _ => true
      }
      .map(Obstacle.EvolutionOfEvents(entity, _))
      .toLeft(())

  private def onlyWithoutRows(
      stored: TablesStamp,
      current: TablesStamp
  ): Map[EntityName, Obstacle] =
    def isReplayedAlike(entity: EntityName) =
      stored.evolutionsOf(entity) == current.evolutionsOf(entity) &&
        stored.entities.get(entity) == current.entities.get(entity)
    List(stored, current)
      .flatMap(stamp => stamp.entities.keySet ++ stamp.evolutions.keySet)
      .distinct
      .flatMap(entity =>
        (stored.hasTable(entity), current.hasTable(entity)) match
          case (true, true) => None
          case (false, false) =>
            Option.unless(isReplayedAlike(entity))(entity -> Obstacle.RowsWithoutTable(entity))
          case _ => Some(entity -> Obstacle.MovedRows(entity))
      )
      .toMap

  private def changeOf(
      table: EntityTable,
      storedTable: TablesStamp.Table,
      stored: TablesStamp,
      current: TablesStamp
  ): Either[Obstacle, Option[Change]] =
    val entity = table.entity
    val (before, after) = (stored.entities(entity), current.entities(entity))
    val (applied, declared) = (stored.evolutionsOf(entity), current.evolutionsOf(entity))
    val newSteps = declared.drop(applied.size).flatten
    val evolution = RowEvolution(
      entity,
      newSteps,
      previousDefaults = before.defaults,
      defaults = after.defaults,
      frameworkFields = legacyFrameworkFields ++
        after.frameworkFields.toList.flatMap(names =>
          List(names.id, names.createdAt, names.updatedAt)
        ),
      requiredFields = table.requiredFields
    )
    val change = Change(
      table,
      RecordColumns(storedTable.forms, before.frameworkFields),
      evolution,
      Option.when(newSteps.nonEmpty)(Version(1 + applied.size))
    )
    val areRowsEqual = applied == declared && before.defaults == after.defaults
    for
      _ <- checkApplied(entity, applied, declared)
      _ <- Either.cond(
        before.frameworkFields == after.frameworkFields,
        (),
        Obstacle.OtherFrameworkFields(entity)
      )
      _ <- Either.cond(areRowsEqual || table.keys.isEmpty, (), Obstacle.RowsWithKeys(entity))
      _ <- evolution.checkDefaults
      _ <- Either.cond(
        change.addedFields.isEmpty || !applied.flatten.exists(mayWrite(_, change.addedFields)),
        (),
        Obstacle.EarlierValues(entity)
      )
    yield Option.unless(areRowsEqual && before == after)(change)

  private def mayWrite(step: Step, fields: List[String]): Boolean = step match
    case Step.AddField(name, _) => fields.contains(name)
    case Step.RenameField(_, to) => fields.contains(to)
    case Step.Custom(_) => true
    case Step.RemoveField(_) | Step.TransformField(_, _) => false

  private def checkApplied(
      entity: EntityName,
      applied: List[List[Step]],
      declared: List[List[Step]]
  ): Either[Obstacle, Unit] =
    def declarations(evolutions: List[List[Step]]) = evolutions.map(_.map(_.declaration))
    if declared.startsWith(applied) then Right(())
    else if declarations(declared).startsWith(declarations(applied)) then
      Left(Obstacle.OtherEvolutionCode(entity))
    else Left(Obstacle.EditedEvolution(entity))

private[marcel] object EntityTables:
  /** Definitions that one class path makes at runtime with other values get one stamp, so a test
    * that edits code in a migration must rename it, and one that edits an invariant must open
    * another database file.
    */
  def of(
      entities: List[EntityDef[?]],
      migrations: List[Migration[?]],
      invariants: InvariantSet,
      build: Either[BuildFingerprint.Unavailable, BuildFingerprint]
  ): EntityTables =
    val groupings = invariants.groupings
    def codeOf(entity: EntityDef[?], fingerprint: BuildFingerprint) =
      def codeFrom(root: Option[Class[?]]) =
        root.fold(fingerprint.build)(fingerprint.codeFrom).text
      val groupingCode =
        if groupings.forall(_.entity != entity.name) then Nil
        else codeFrom(invariants.definition.map(_.in)) :: invariants.definition.map(_.name).toList
      codeFrom(entity.definedIn) :: groupingCode
    EntityTables(
      durable(entities).map(tableFor(_, groupings)),
      build.map(fingerprint =>
        TablesStamp(
          fingerprint.storedSamples,
          evolutionStamps(migrations, fingerprint),
          entities
            .map(entity =>
              entity.name -> entityStamp(
                entity,
                Option.unless(entity.ephemeral)(
                  tableStamp(entity, tableFor(entity, groupings), codeOf(entity, fingerprint))
                )
              )
            )
            .toMap
        )
      )
    )

  /** The classes whose code the stamp of these tables depends on. */
  def codeRoots(
      entities: List[EntityDef[?]],
      migrations: List[Migration[?]],
      invariants: InvariantSet
  ): Set[Class[?]] =
    (entities.flatMap(_.definedIn) ++ migrations.map(_.getClass) ++
      invariants.definition.map(_.in)).toSet

  private def entityStamp(entity: EntityDef[?], table: Option[TablesStamp.Table]) =
    TablesStamp.Entity(
      entity.frameworkFields,
      entity.fields.flatMap((field, shape) =>
        shape.defaultValue.map(default => field -> WrittenJson(default))
      ),
      table
    )

  private def tableStamp(
      entity: EntityDef[?],
      table: EntityTable,
      codeTexts: List[String]
  ) =
    TablesStamp.Table(
      shape = Digest.of((table.createTable :: table.createIndexes)*),
      code = Digest.of(
        (codeTexts ::: entity.uniqueness.map(_.toString) :::
          entity.fields.toList.sortBy(_._1).map((field, shape) => s"$field=$shape"))*
      ),
      forms = table.record.forms
    )

  private def evolutionStamps(
      migrations: List[Migration[?]],
      build: BuildFingerprint
  ): Map[EntityName, List[List[Step]]] =
    MigrationRegistry
      .inOrder(migrations)
      .groupMap((_, evolution) => evolution.entity)((migration, evolution) =>
        evolution.steps.map(Step.of(_, build.codeFrom(migration.getClass)))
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
