package marcel.runtime.db

import marcel.core.{EntityInstance, EntityName, EntityRecord, Ref, Version}
import marcel.evolution.SchemaEvolutionStep
import marcel.read.{StoredField, StoredScalar}
import marcel.runtime.db.TablesStamp.{Step, WrittenJson}

import cats.syntax.all.*

/** How to turn tables that other code computed into those that this code computes from the same
  * events, without reading the events again. It holds only while no entity of `onlyWithoutRows` has
  * a stored row.
  */
private[marcel] final case class TablesUpdate(
    addedTables: List[EntityTable],
    removedEntities: List[EntityName],
    changes: List[TablesUpdate.Change],
    onlyWithoutRows: Map[EntityName, TablesUpdate.Obstacle]
):
  /** The version of the stored rows of each entity with new steps. A replay does not take an event
    * above it through all of those steps, and no row can show that.
    */
  def newestVersions: Map[EntityName, Version] =
    changes.flatMap(change => change.newestVersion.map(change.table.entity -> _)).toMap

  /** The fields that the stored rows have no column for. An event may hold a value for one, which a
    * replay takes and no row can show.
    */
  def addedFields: List[(EntityName, String)] =
    changes.flatMap(change => change.addedFields.map(change.table.entity -> _))

private[marcel] object TablesUpdate:
  /** Why only the log can tell the rows of the new code. */
  enum Obstacle:
    /** The framework stores its samples otherwise, or on another version of Java. */
    case OtherStoredSamples

    /** An evolution that the stored rows went through was edited, or one now precedes it. */
    case EditedEvolution(entity: EntityName)

    /** A `transformField` or `custom` step that the stored rows went through can now run other
      * code.
      */
    case OtherEvolutionCode(entity: EntityName)

    /** What the new evolution gives depends on each event, and not on the row alone. */
    case EvolutionOfEvents(entity: EntityName, step: Step)

    /** A release with more evolutions than the stored rows went through wrote events of theirs. */
    case LaterEvents(entity: EntityName)

    /** The log can have values of a field that the stored rows had no column for. */
    case EarlierValues(entity: EntityName)

    /** The log writes a field of some rows otherwise than their columns, and other code could read
      * the two differently.
      */
    case RestatedRows(entity: EntityName)

    /** A row has no value for a required field, or does not decode. Its columns do not tell whether
      * the log has a null there or nothing, and a decoder can.
      */
    case IncompleteRows(entity: EntityName)
    case OtherDefaults(entity: EntityName)
    case OtherFrameworkFields(entity: EntityName)

    /** The rows change, and the keys stored beside them would have to follow. */
    case RowsWithKeys(entity: EntityName)

    /** The rows were stored without a table and now have one, or the reverse. */
    case MovedRows(entity: EntityName)

    /** The rows are stored without a table, and a replay now makes others. */
    case RowsWithoutTable(entity: EntityName)

  /** `stored` are the columns to read the records from. `newestVersion` is that of the stored rows,
    * or None when `evolution` has no steps.
    */
  final case class Change(
      table: EntityTable,
      stored: RecordColumns,
      evolution: RowEvolution,
      newestVersion: Option[Version]
  ):
    /** The row that a replay gives for a stored `record`, or an [[Obstacle]] where that is not
      * certain. `isWhole` when the record did not come from columns.
      */
    def adopted(
        ref: Ref,
        record: EntityInstance,
        isWhole: Boolean
    ): Either[Obstacle, EntityTable.Row] =
      evolution(record)
        .map(table.row(ref, _))
        .filterOrElse(
          row => isWhole || row.undecoded.isEmpty,
          Obstacle.IncompleteRows(table.entity)
        )

    val addedFields: List[String] = table.record.names.filterNot(stored.forms.contains)

    /** What most rows get in the column of an added `field`, for the table to start from. */
    def expectedValue(field: String): Option[StoredScalar] =
      for
        form <- table.record.forms.get(field)
        added <- evolution(Map.empty).toOption
        value <- StoredField.presentIn(added, field)
        scalar <- form.write(value)
      yield scalar

  /** Brings a whole record to the current shape. It gives the row that a replay of its events with
    * these `steps` gives, or an [[Obstacle]] where that is not certain.
    */
  final class RowEvolution(
      entity: EntityName,
      steps: List[Step],
      previousDefaults: Map[String, WrittenJson],
      defaults: Map[String, WrittenJson],
      frameworkFields: Set[String],
      requiredFields: Set[String]
  ):
    private val addedDefaults = defaults.view.mapValues(_.json).toMap

    def apply(row: EntityInstance): Either[Obstacle, EntityInstance] =
      evolved(row).flatMap(reached =>
        if hasNull(reached, newDefaults) then Left(Obstacle.OtherDefaults(entity))
        else if hasNull(reached, requiredFields) then Left(Obstacle.IncompleteRows(entity))
        else Right(addedDefaults ++ reached)
      )

    private val newDefaults = defaults.keySet -- previousDefaults.keySet

    // A null in a stored row can stand for an absent field.
    private def hasNull(row: EntityInstance, fields: Set[String]): Boolean =
      fields.exists(row.get(_).exists(_.isNull))

    /** Fails unless rows that took their values from old defaults keep what a replay gives. */
    def checkDefaults: Either[Obstacle, Unit] =
      (evolved(previousDefaults.view.mapValues(_.json).toMap), evolved(Map.empty)).tupled.flatMap {
        (carried, added) =>
          Either.cond(
            carried
              .removedAll(added.keys)
              .forall((field, value) => defaults.get(field).contains(WrittenJson(value))),
            (),
            Obstacle.OtherDefaults(entity)
          )
      }

    private def evolved(row: EntityInstance): Either[Obstacle, EntityInstance] =
      stepFunctions.foldM(row)((reached, run) => run(reached))

    private val stepFunctions = steps.map(functionOf)

    // Applied to a row or to each of its events, these steps give one result.
    private def functionOf(step: Step): EntityInstance => Either[Obstacle, EntityInstance] =
      val obstacle = Obstacle.EvolutionOfEvents(entity, step)
      step match
        case Step.AddField(name, written) if !frameworkFields(name) =>
          val default = written.json
          row =>
            Either.cond(
              !row.contains(name),
              SchemaEvolutionStep.addField(row, name, default),
              obstacle
            )
        case Step.RemoveField(name) if !frameworkFields(name) =>
          row => Right(SchemaEvolutionStep.removeField(row, name))
        case _ => _ => Left(obstacle)

  val legacyFrameworkFields: Set[String] =
    Set(EntityRecord.CreatedAtField, EntityRecord.UpdatedAtField)
