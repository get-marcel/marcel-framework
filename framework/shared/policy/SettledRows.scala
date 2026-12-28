package marcel.policy

import cats.Eval
import marcel.core.{DbRows, EntityInstance, EntityName, Ref}
import marcel.sync.AuthorizedViewer

import scala.collection.immutable.AbstractMap

/** The rows `viewer` may read. A read rule runs once for each row, by the first read that needs its
  * answer, so reads agree whenever they run.
  */
private[marcel] final class SettledRows[+A] private[policy] (
    val readable: DbRows,
    val viewer: AuthorizedViewer[A]
):
  def row(key: RowKey): Option[EntityInstance] =
    readable.get(key.entity).flatMap(_.get(key.ref))

private[policy] final class RowsOnFirstRead(
    entities: Map[EntityName, Eval[Map[Ref, EntityInstance]]]
) extends AbstractMap[EntityName, Map[Ref, EntityInstance]]:
  def get(entity: EntityName): Option[Map[Ref, EntityInstance]] = entities.get(entity).map(_.value)

  def iterator: Iterator[(EntityName, Map[Ref, EntityInstance])] =
    entities.iterator.map((entity, rows) => entity -> rows.value)

  def removed(entity: EntityName): DbRows = RowsOnFirstRead(entities.removed(entity))

  def updated[V >: Map[Ref, EntityInstance]](entity: EntityName, rows: V): Map[EntityName, V] =
    Map.from(iterator).updated(entity, rows)
