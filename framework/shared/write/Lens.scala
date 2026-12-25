package marcel.write

import marcel.core.*

final case class Lens(
    entityRenames: Map[EntityName, EntityName] = Map.empty,
    fieldRenames: Map[EntityName, Map[String, String]] = Map.empty
)

object Lens:
  def view(state: RawDb, lens: Lens): RawDb =
    state.map { case (entityKey, instances) =>
      val newKey = lens.entityRenames.getOrElse(entityKey, entityKey)
      val fmap = lens.fieldRenames.getOrElse(entityKey, Map.empty)
      val renamed = instances.map { case (ref, inst) =>
        ref -> inst.map { case (fk, v) => fmap.getOrElse(fk, fk) -> v }
      }
      newKey -> renamed
    }
