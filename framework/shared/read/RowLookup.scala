package marcel.read

import marcel.core.{EntityInstance, EntityName}

import io.circe.syntax.*

/** Finds rows of the framework's `entity` by keys taken from each row. `keysOf` must depend on the
  * row alone and never throw. It is None for a row that does not tell its keys: a search for any
  * key finds that row too, so that the caller can report it.
  */
private[marcel] final class RowLookup[K](
    val entity: EntityName,
    keysOf: EntityInstance => Option[Set[K]]
)(partsOf: K => List[String]):

  /** A different text for each key. */
  def textOf(key: K): String = partsOf(key).asJson.noSpaces

  def textsOf(row: EntityInstance): Option[Set[String]] = keysOf(row).map(_.map(textOf))

  def isFoundBy(row: EntityInstance, key: K): Boolean = keysOf(row).forall(_.contains(key))
