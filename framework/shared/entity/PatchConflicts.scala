package marcel.entity

import marcel.core.{DefectCode, EntityDef, FrameworkErrors, OperationError, encodeAsMap}
import marcel.forms.FormPath
import marcel.i18n.Message
import marcel.read.TypedDb

/** Which rows the command's sender may read. */
private[marcel] trait RowReader:
  def canRead[E](entityDef: EntityDef[E], row: E): Boolean

private[marcel] object RowReader:
  /** For a db that already holds only what its viewer may read. */
  object EveryRow extends RowReader:
    def canRead[E](entityDef: EntityDef[E], row: E): Boolean = true

private[marcel] object PatchConflicts:
  /** Each patch in `args` with the name of the argument that holds it, at any depth. */
  def patchesIn(args: Any): List[(String, Patch[?])] =
    args match
      case product: Product =>
        product.productElementNames
          .zip(product.productIterator)
          .flatMap((argument, value) => patchesWithin(value).map(argument -> _))
          .toList
      case _ => Nil

  private def patchesWithin(value: Any): List[Patch[?]] = value match
    case patch: Patch[?] => List(patch)
    case values: Iterable[?] => values.iterator.flatMap(patchesWithin).toList
    case product: Product => product.productIterator.flatMap(patchesWithin).toList
    case _ => Nil

  /** The refusals `onConflict` asks for over the rows of `db`. A missing row is left to the write
    * itself to refuse. A row the sender may not read is never compared, so a refusal cannot reveal
    * what it holds.
    */
  def errors(
      args: Any,
      onConflict: OnConflict,
      db: TypedDb[?],
      reader: RowReader
  ): List[OperationError] = onConflict match
    case OnConflict.LastWins => Nil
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
      if !reader.canRead(entityDef, row) then
        List(unverifiable(s"the sender may not read this ${entityDef.name.value} row"))
      else
        val stored = patch.schema.valuesIn(encodeAsMap(row)(using entityDef.encoder))
        patch.fields.toList.sortBy(_._1).filterNot((name, next) => stored(name) == next).flatMap {
          (name, _) =>
            val path = FormPath.patchField(argument, name)
            patch.seen.get(name) match
              case Some(seen) if seen == stored(name) => None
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
