package marcel.runtime.db

import marcel.core.{EntityInstance, EntityName, EntityRecord, Version}
import marcel.evolution.SchemaEvolutionStep
import marcel.runtime.db.TablesStamp.{Step, WrittenJson}

import cats.syntax.all.*

/** How to turn tables that other code computed into those that this code computes from the same
  * events, without reading the events again. It holds only while no entity of `onlyWithoutRows` has
  * a stored row.
  */
private[marcel] final case class TablesUpdate(
    added: List[EntityTable],
    removed: List[EntityName],
    changed: List[TablesUpdate.Change],
    onlyWithoutRows: Map[EntityName, TablesUpdate.Obstacle]
):
  /** The version of the stored rows of each entity with new steps. A replay does not take an event
    * above it through all of those steps, and no row can show that.
    */
  def newestVersions: Map[EntityName, Version] =
    changed.flatMap(change => change.newestVersion.map(change.table.entity -> _)).toMap

private[marcel] object TablesUpdate:
  /** Why only the log can tell the rows of the new code. */
  enum Obstacle:
    case OtherLibraries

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
    case OtherDefaults(entity: EntityName)
    case OtherFrameworkFields(entity: EntityName)

    /** The rows change, and the keys stored beside them would have to follow. */
    case RowsWithKeys(entity: EntityName)

    /** The rows were stored without a table and now have one, or the reverse. */
    case MovedRows(entity: EntityName)

    /** The rows are stored without a table, and a replay now makes others. */
    case RowsWithoutTable(entity: EntityName)

  /** `isSameShape` when the table can stay, and only values in it change. `newestVersion` is that
    * of the stored rows, or None when `evolution` has no steps.
    */
  final case class Change(
      table: EntityTable,
      isSameShape: Boolean,
      evolution: RowEvolution,
      newestVersion: Option[Version]
  )

  /** Brings a whole row to the current shape. It gives the row that a replay of its events with
    * these `steps` gives, or an [[Obstacle]] where that is not certain.
    */
  final class RowEvolution(
      entity: EntityName,
      steps: List[Step],
      defaults: Map[String, WrittenJson],
      frameworkFields: Set[String]
  ):
    private val addedDefaults = defaults.view.mapValues(_.json).toMap

    def apply(row: EntityInstance): Either[Obstacle, EntityInstance] =
      evolved(row).map(addedDefaults ++ _)

    /** Fails unless rows that took `previous` from their old defaults keep what replay gives. */
    def checkDefaults(previous: Map[String, WrittenJson]): Either[Obstacle, Unit] =
      (evolved(previous.view.mapValues(_.json).toMap), evolved(Map.empty)).tupled.flatMap {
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
      steps.foldM(row)(applied)

    // Applied to a row or to each of its events, these steps give one result.
    private def applied(row: EntityInstance, step: Step): Either[Obstacle, EntityInstance] =
      step match
        case Step.AddField(name, default) if !frameworkFields(name) && !row.contains(name) =>
          Right(SchemaEvolutionStep.addField(row, name, default.json))
        case Step.RemoveField(name) if !frameworkFields(name) =>
          Right(SchemaEvolutionStep.removeField(row, name))
        case _ => Left(Obstacle.EvolutionOfEvents(entity, step))

  val legacyFrameworkFields: Set[String] =
    Set(EntityRecord.CreatedAtField, EntityRecord.UpdatedAtField)
