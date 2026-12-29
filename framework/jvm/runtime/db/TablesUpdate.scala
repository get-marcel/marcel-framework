package marcel.runtime.db

import marcel.core.{EntityInstance, EntityName, EntityRecord}
import marcel.evolution.SchemaEvolutionStep

import cats.syntax.all.*
import io.circe.Json

/** How to turn tables that other code computed into those that this code computes from the same
  * events, without reading the events again.
  */
private[marcel] final case class TablesUpdate(
    added: List[EntityTable],
    removed: List[EntityName],
    changed: List[TablesUpdate.Change]
)

private[marcel] object TablesUpdate:
  /** Why only the log can tell the rows of the new code. */
  enum Obstacle:
    case OtherLibraries

    /** An evolution that the stored rows went through was edited, or one now precedes it. */
    case EditedEvolution(entity: EntityName)

    /** What the new evolution gives depends on each event, and not on the row alone. */
    case EvolutionOfEvents(entity: EntityName, step: SchemaEvolutionStep)
    case OtherDefaults(entity: EntityName)
    case OtherFrameworkFields(entity: EntityName)

    /** The rows were stored without a table and now have one, or the reverse. */
    case MovedRows(entity: EntityName)

  /** `isSameShape` when the table can stay, and only values in it change. */
  final case class Change(table: EntityTable, isSameShape: Boolean, evolution: RowEvolution)

  /** Brings a whole row to the current shape. It gives the row that a replay of its events with
    * these `steps` gives, or an [[Obstacle]] where that is not certain.
    */
  final class RowEvolution(
      entity: EntityName,
      steps: List[SchemaEvolutionStep],
      defaults: Map[String, Json],
      frameworkFields: Set[String]
  ):
    def apply(row: EntityInstance): Either[Obstacle, EntityInstance] =
      evolved(row).map(defaults ++ _)

    /** Fails unless rows that took `previous` from their old defaults keep what replay gives. */
    def checkDefaults(previous: Map[String, Json]): Either[Obstacle, Unit] =
      (evolved(previous), evolved(Map.empty)).tupled.flatMap { (carried, added) =>
        Either.cond(
          carried
            .removedAll(added.keys)
            .forall((field, value) => defaults.get(field).contains(value)),
          (),
          Obstacle.OtherDefaults(entity)
        )
      }

    private def evolved(row: EntityInstance): Either[Obstacle, EntityInstance] =
      steps.foldM(row)(applied)

    // Applied to a row or to each of its events, these steps give one result.
    private def applied(
        row: EntityInstance,
        step: SchemaEvolutionStep
    ): Either[Obstacle, EntityInstance] =
      val result = step match
        case _ if touchesFrameworkField(step) => None
        case SchemaEvolutionStep.AddField(name, default) =>
          Option.when(!row.contains(name))(row.updated(name, default))
        case SchemaEvolutionStep.RemoveField(name) => Some(row - name)
        case SchemaEvolutionStep.RenameField(from, to) =>
          row.get(from) match
            case None => Some(row)
            case Some(value) => Option.when(!row.contains(to))((row - from).updated(to, value))
        case _: (SchemaEvolutionStep.TransformField | SchemaEvolutionStep.Custom) => None
      result.toRight(Obstacle.EvolutionOfEvents(entity, step))

    private def touchesFrameworkField(step: SchemaEvolutionStep): Boolean =
      val named = step match
        case SchemaEvolutionStep.AddField(name, _) => Set(name)
        case SchemaEvolutionStep.RemoveField(name) => Set(name)
        case SchemaEvolutionStep.RenameField(from, to) => Set(from, to)
        case _: (SchemaEvolutionStep.TransformField | SchemaEvolutionStep.Custom) => Set.empty
      named.exists(frameworkFields)

  val legacyFrameworkFields: Set[String] =
    Set(EntityRecord.CreatedAtField, EntityRecord.UpdatedAtField)
