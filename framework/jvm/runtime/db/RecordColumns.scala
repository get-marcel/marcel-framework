package marcel.runtime.db

import marcel.core.{EntityInstance, EntityRecord, FrameworkFieldNames, Ref}
import marcel.read.{ColumnForm, StoredScalar}

import io.circe.Json

/** The columns of an entity's table that hold the record itself, besides its ref: one per field,
  * and those of the framework's timestamps.
  */
private[marcel] final case class RecordColumns(
    forms: Map[String, ColumnForm],
    frameworkFields: Option[FrameworkFieldNames]
):
  val names: List[String] = forms.keys.toList.sorted

  private val formsInOrder = names.map(forms)

  /** The record in a row whose `values` are in the order of [[names]]. */
  def instanceOf(ref: Ref, values: Iterable[Option[StoredScalar]]): EntityInstance =
    withFramework(
      ref,
      names.lazyZip(formsInOrder).lazyZip(values).map(readField).toMap
    )

  private def readField(
      name: String,
      form: ColumnForm,
      value: Option[StoredScalar]
  ): (String, Json) = name -> value.fold(Json.Null)(form.read)

  /** The record that the columns give once they hold `fields`. */
  def withFramework(ref: Ref, fields: EntityInstance): EntityInstance = frameworkFields match
    case Some(own) =>
      fields ++ List(
        own.id -> Json.fromString(ref.value),
        EntityRecord.CreatedAtField -> fields.getOrElse(own.createdAt, Json.Null),
        EntityRecord.UpdatedAtField -> fields.getOrElse(own.updatedAt, Json.Null)
      )
    case None => fields

private[marcel] object RecordColumns:
  /** The columns of the timestamps that a projection adds to a record. */
  def timestampsOf(frameworkFields: Option[FrameworkFieldNames]): List[String] =
    frameworkFields.fold(List(EntityRecord.CreatedAtField, EntityRecord.UpdatedAtField))(own =>
      List(own.createdAt, own.updatedAt)
    )
