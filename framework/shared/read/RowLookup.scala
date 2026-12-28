package marcel.read

import marcel.core.{EntityInstance, EntityName}
import marcel.entity.MarcelEntity

import io.circe.syntax.*

/** Finds rows of the framework's `entity` by keys taken from each row. A search for any key also
  * finds each row that does not decode, so that the caller can report it.
  */
private[marcel] final class RowLookup[K] private (
    val entity: EntityName,
    keysOf: EntityInstance => Option[Set[K]],
    partsOf: K => List[String]
):

  def textOf(key: K): String = partsOf(key).asJson.noSpaces

  /** None for a row that does not decode. */
  def textsOf(row: EntityInstance): Option[Set[String]] = keysOf(row).map(_.map(textOf))

  def isFoundBy(row: EntityInstance, key: K): Boolean = keysOf(row).forall(_.contains(key))

private[marcel] object RowLookup:
  /** `keysOf` must depend on the row alone and never throw, and `partsOf` must differ for each key.
    */
  def apply[A: MarcelEntity, K](keysOf: A => Set[K])(partsOf: K => List[String]): RowLookup[K] =
    val definition = MarcelEntity.of[A]
    new RowLookup(
      definition.name,
      row => decodeInstance(row)(using definition.decoder).toOption.map(keysOf),
      partsOf
    )
