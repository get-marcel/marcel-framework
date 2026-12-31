package marcel.entity

import marcel.core.{DefectCode, EntityDef, FrameworkErrors, OperationError, encodeAsMap}
import marcel.forms.{FileContent, FormPath}
import marcel.i18n.{FrameworkCopy, Message}
import marcel.policy.RowReader
import marcel.read.TypedDb

import io.circe.Json

private[marcel] object PatchConflicts:
  def patchesIn(args: Any): List[(String, Patch[?])] =
    args match
      case product: Product =>
        product.productElementNames
          .zip(product.productIterator)
          .flatMap((argument, value) => patchesWithin(value).map(argument -> _))
          .toList
      // The arguments can be the patch itself, which then has no name.
      case other => patchesWithin(other).map("args" -> _)

  private def patchesWithin(value: Any): List[Patch[?]] = value match
    case patch: Patch[?] => List(patch)
    // Walking its bytes would cost as much as the file is long.
    case _: FileContent => Nil
    case values: Iterable[?] => values.iterator.flatMap(patchesWithin).toList
    case product: Product => product.productIterator.flatMap(patchesWithin).toList
    case _ => Nil

  def errors(
      args: Any,
      onConflict: OnConflict,
      db: TypedDb[?],
      reader: RowReader
  ): List[OperationError] = onConflict match
    case OnConflict.LastWins => Nil
    case OnConflict.Undeclared =>
      Option
        .when(patchesIn(args).nonEmpty)(
          OperationError.defect(
            DefectCode.UndeclaredOnConflict,
            "this command edits through a Patch and does not say what an edit conflict does; add " +
              "`override def onConflict = OnConflict.Reject(Copy.x)` or " +
              "`override def onConflict = OnConflict.LastWins` to its spec"
          )
        )
        .toList
    case OnConflict.Reject(message) =>
      patchesIn(args)
        .filterNot((_, patch) => patch.isEmpty)
        .flatMap((argument, patch) =>
          errorsOf(argument, patch, patch.schema.entityDef, message)(db, reader)
        )
        .distinct

  private def errorsOf[E](
      argument: String,
      patch: Patch[?],
      entityDef: EntityDef[E],
      message: Message
  )(db: TypedDb[?], reader: RowReader): List[OperationError] =
    db.findOne(entityDef, patch.rowRef.toRef).toOption.toList.flatMap { row =>
      // Never compare a row the sender may not read: a refusal would reveal it.
      if !reader.canRead(entityDef, row) then
        List(OperationError.Permission(FrameworkErrors.Forbidden, Message(FrameworkCopy.forbidden)))
      else
        val stored = patch.schema.valuesIn(encodeAsMap(row)(using entityDef.encoder))
        def isStored(name: String, value: Json): Boolean =
          patch.schema.fields(name).isSame(value, stored(name))
        patch.fields.toList.sortBy(_._1).filterNot(isStored).flatMap { (name, _) =>
          val path = FormPath.patchField(argument, name)
          patch.seen.get(name) match
            case Some(seen) if isStored(name, seen) => None
            case Some(_) =>
              Some(OperationError.Conflict(Some(path), FrameworkErrors.EditConflict, message))
            case None =>
              Some(
                unverifiable(
                  s"the patch does not say what the person saw in $path; build it with " +
                    "Patch.fromRow, or bind the form before every update"
                )
              )
        }
    }

  private def unverifiable(reason: String): OperationError =
    OperationError.defect(DefectCode.UnverifiableEdit, s"OnConflict.Reject: $reason")
