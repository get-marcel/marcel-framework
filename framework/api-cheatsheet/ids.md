# Framework API cheat-sheet: ids (GENERATED — do not edit by hand)

_Ids, RefTo[E] and StoredFileRef_

Import: `import marcel.core.*`, `import marcel.entity.*`

Public signatures extracted by `framework/scripts/gen-api-cheatsheet.py`; private
implementation aliases are expanded to their public types. The index of every area is
`../API-CHEATSHEET.md`.

## `framework/shared/core/ids.scala`
_Ids + RefTo[E] construction and accessors_

```scala
package marcel.core

opaque type EntityName
object EntityName:
  def apply(s: String): EntityName
  extension (n: EntityName) def value: String
  given Encoder[EntityName]
  given Decoder[EntityName]
  given KeyEncoder[EntityName]
  given KeyDecoder[EntityName]
  given Ordering[EntityName]
opaque type EnumName
object EnumName:
  def apply(s: String): EnumName
  extension (n: EnumName) def value: String
  given Encoder[EnumName]
  given Decoder[EnumName]
  given KeyEncoder[EnumName]
  given KeyDecoder[EnumName]
  given Ordering[EnumName]
opaque type Ref
object Ref:
  def apply(s: String): Ref
  extension (r: Ref) def value: String
  given Encoder[Ref]
  given Decoder[Ref]
  given KeyEncoder[Ref]
  given KeyDecoder[Ref]
  given Ordering[Ref]
opaque type RefTo[E]
object RefTo:
  def apply[E](s: String): RefTo[E]
  extension [E](r: RefTo[E])
    def value: String
    def toRef: Ref
  given [E]: Encoder[RefTo[E]]
  given [E]: Decoder[RefTo[E]]
  given [E]: Ordering[RefTo[E]]
  def temp[E](): RefTarget[E]
final class TempRef[E] private[marcel] (...)
sealed trait RefTarget[E]
object RefTarget:
  final case class Resolved[E](ref: RefTo[E]) extends RefTarget[E]
  def toPreviewRefTo[E](t: RefTarget[E]): RefTo[E]
  def previewIdAndDraftOverride[A](o: Option[RefTarget[A]]): (RefTo[A], Option[RefTarget[A]])
  given [E]: Conversion[RefTo[E], RefTarget[E]]
  given [E]: Encoder[RefTarget[E]]
  given [E]: Decoder[RefTarget[E]]
opaque type EventId
object EventId:
  def apply(s: String): EventId
  extension (id: EventId) def value: String
  given Encoder[EventId]
  given Decoder[EventId]
opaque type TxnId
object TxnId:
  def apply(s: String): TxnId
  extension (id: TxnId) def value: String
  given Encoder[TxnId]
  given Decoder[TxnId]
opaque type CausationId
object CausationId:
  def apply(s: String): CausationId
  extension (id: CausationId) def value: String
  given Encoder[CausationId]
  given Decoder[CausationId]
opaque type ClientReqId
object ClientReqId:
  def apply(s: String): ClientReqId
  def fresh(): ClientReqId
  extension (id: ClientReqId) def value: String
  given Encoder[ClientReqId]
  given Decoder[ClientReqId]
opaque type CommandName
object CommandName:
  def apply(s: String): CommandName
  extension (n: CommandName) def value: String
  given Encoder[CommandName]
  given Decoder[CommandName]
opaque type QueryName
object QueryName:
  def apply(s: String): QueryName
  extension (n: QueryName) def value: String
  given Encoder[QueryName]
  given Decoder[QueryName]
opaque type Version
object Version:
  def apply(v: Int): Version
  extension (v: Version) def value: Int
  given Encoder[Version]
  given Decoder[Version]
  given Ordering[Version]
```

## `framework/shared/entity/StoredFileRef.scala`
_StoredFileRef — an entity field that points at a stored file_

```scala
package marcel.entity

opaque type StoredFileRef
object StoredFileRef extends StoredFileRefPlatform:
  given Encoder[StoredFileRef]
  given Decoder[StoredFileRef]
  given MarcelPrimitive[StoredFileRef] with
    def fieldDef(required: Boolean): FieldDef
    def constraints: List[FieldConstraint]
```

