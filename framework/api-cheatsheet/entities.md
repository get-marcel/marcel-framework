# Framework API cheat-sheet: entities (GENERATED — do not edit by hand)

_Entity values: Entity.create, row update/delete, per-field patches, ref resolve, entity annotations_

Import: `import marcel.entity.*`

Public signatures extracted by `framework/scripts/gen-api-cheatsheet.py`; private
implementation aliases are expanded to their public types. The index of every area is
`../API-CHEATSHEET.md`.

## `framework/shared/entity/MarcelEntity.scala`
_MarcelEntity derivation, Entity.create and the entity annotations_

```scala
package marcel.entity

trait MarcelEntity[A]:
  def entityDef: EntityDef[A]
object MarcelEntity:
  inline def derived[A]: MarcelEntity[A]
  inline def of[A](using m: MarcelEntity[A]): EntityDef[A]
trait MarcelEntityCompanion[A](using val marcelEntity: MarcelEntity[A]):
  inline def create[NewA](
      value: NewA,
      refOverride: Option[RefTarget[A]] = None
  ): Created[A]
  inline def createValidated[NewA](
      value: NewA,
      refOverride: Option[RefTarget[A]] = None
  ): Either[List[ValidationError], Created[A]]
final class uniqueKeys(fields: String*) extends scala.annotation.StaticAnnotation
final class uniqueKeysNormalized(fields: String*) extends scala.annotation.StaticAnnotation
final class onDelete(field: String, policy: OnDeleteRule) extends scala.annotation.StaticAnnotation
final class ownedBy(field: String) extends scala.annotation.StaticAnnotation
final class systemEntity extends scala.annotation.StaticAnnotation
final class unbounded extends scala.annotation.StaticAnnotation
final class ephemeral extends scala.annotation.StaticAnnotation
```

## `framework/shared/entity/entityExt.scala`
_row.update(_.copy(...)) and row.delete on an entity value_

```scala
package marcel.entity

extension [A <: Entity[A]](entity: A)(using ed: EntityDef[A])
  def update(transform: A => A): Updated[A]
  def delete: EventDraft
```

## `framework/shared/entity/Patch.scala`
_Patch[S] and PatchShape[E]: per-field updates for EventDraft.updateEntity_

```scala
package marcel.entity

trait PatchShape[E]
object PatchShape:
  type EntityOf[S] = S match
    case PatchShape[e] => e
final class PatchSchema[S] private[marcel] (...)
object PatchSchema:
  inline def derived[S](using shape: Mirror.ProductOf[S]): PatchSchema[S]
final class Patch[S] private[marcel] (...):
  def ref: RefTo[PatchShape.EntityOf[S]]
  def isEmpty: Boolean
  inline def set[B, V](inline field: S => B, value: V)(using conforms: V <:< B): Patch[S]
  inline def clear[B](inline field: S => Option[B]): Patch[S]
  inline def get[B](inline field: S => B): Option[B]
object Patch:
  def of[S](ref: RefTo[PatchShape.EntityOf[S]])(using schema: PatchSchema[S]): Patch[S]
  def fromRow[S](row: PatchShape.EntityOf[S])(using
      schema: PatchSchema[S],
      isEntity: PatchShape.EntityOf[S] <:< Entity[?]
  ): Patch[S]
  given encoder[S]: Encoder.AsObject[Patch[S]]
    val seen = Option.when(patch.seen.nonEmpty)("seen" -> Json.fromFields(patch.seen))
  given decoder[S](using schema: PatchSchema[S]): Decoder[Patch[S]]
```

## `framework/shared/entity/OnConflict.scala`
_OnConflict: what a command does when a patched field changed meanwhile_

```scala
package marcel.entity

sealed trait OnConflict
object OnConflict:
  case object LastWins extends OnConflict
  final case class Reject(message: Message) extends OnConflict
  object Reject:
    def apply(message: CopyText[EmptyTuple]): Reject
```

## `framework/shared/entity/refResolve.scala`
_ref.resolve: a RefTo (or Option/List of them) to its entity_

```scala
package marcel.entity

extension [A](ref: RefTo[A])
  def resolve(using db: TypedDb[Any], ed: EntityDef[A]): Option[A]
extension [A](maybeRef: Option[RefTo[A]])
  def resolve(using db: TypedDb[Any], ed: EntityDef[A]): Option[A]
extension [A](refs: List[RefTo[A]])
  def resolve(using db: TypedDb[Any], ed: EntityDef[A]): List[A]
```

