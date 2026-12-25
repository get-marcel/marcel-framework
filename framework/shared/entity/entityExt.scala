package marcel.entity

import marcel.core.*

import io.circe.Json

/** Entity-as-value extensions on any `A <: Entity[A]`. Let handlers update or delete an entity in
  * place, working with the typed case-class value instead of going through `EventDraft.*` by hand:
  *
  * {{{
  * val Updated(after, draft) = entity.update(_.copy(title = "Renamed"))
  * val deleteDraft           = entity.delete
  * }}}
  *
  * The transform is typically `_.copy(field = value, ...)` but any `A => A` works (computed values,
  * conditional logic, identity). The patch is built by runtime-diffing the encoded JSON of `entity`
  * vs `transform(entity)`. Framework-managed fields (id/createdAt/updatedAt) are stripped — the
  * runtime owns them.
  *
  * Diff rules over the (before ∪ after) keyset:
  *   - key present in both with different values → patch carries the new value
  *   - key absent in `before`, present in `after` → patch carries the new value (added)
  *   - key present in `before`, absent in `after` → patch carries `Json.Null` (cleared). This is
  *     how `_.copy(field = None)` on an `Option[T]` field surfaces: `encodeAsMap` strips null
  *     entries from both sides, so the field "disappears" between before and after; emitting
  *     `Json.Null` tells the projection to overwrite the stored value, and the decoder reads it
  *     back as `None` on subsequent queries.
  *
  * The recursive constraint `A <: Entity[A]` is F-bounded polymorphism: it requires the entity's
  * own type to be its own marker-trait parameter, which is exactly what `extends Entity[Self]`
  * gives every `derives MarcelEntity` case class.
  */
extension [A <: Entity[A]](entity: A)(using ed: EntityDef[A])

  def update(transform: A => A): Updated[A] =
    val after = transform(entity)
    val beforeMap = encodeAsMap(entity)(using ed.encoder)
    val afterMap = encodeAsMap(after)(using ed.encoder)
    val frameworkKeys: Set[String] = ed.frameworkFields
      .map(ff => Set(ff.id, ff.createdAt, ff.updatedAt))
      .getOrElse(Set.empty)
    val allKeys = beforeMap.keySet ++ afterMap.keySet
    val patch = allKeys.iterator.flatMap { k =>
      if frameworkKeys.contains(k) then None
      else
        (beforeMap.get(k), afterMap.get(k)) match
          case (b, a) if b == a => None // unchanged
          case (_, Some(v)) => Some(k -> v) // added or changed
          case (Some(_), None) => Some(k -> Json.Null) // cleared (Some → None on Option field)
          case (None, None) => None // can't happen — k came from the union
    }.toMap
    val draft = EventDraft.FieldUpdated(ed.name, entity.id.toRef, patch)
    Updated(after, draft)

  def delete: EventDraft =
    EventDraft.deleteEntity[A](entity.id)
