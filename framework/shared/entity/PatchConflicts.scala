package marcel.entity

import marcel.core.{DefectCode, EntityDef, OperationError, encodeAsMap}
import marcel.forms.{FileContent, FormPath}
import marcel.policy.RowReader
import marcel.read.TypedDb

import io.circe.Json

/** What the patches of a command met. Nothing tells what a hidden row holds. */
private[marcel] final case class PatchConflicts(
    changes: List[ConflictFacts.Change],
    // One defect per change whose patch does not say what the person saw.
    unverifiable: List[OperationError],
    isRowHidden: Boolean
):
  def ++(other: PatchConflicts): PatchConflicts =
    PatchConflicts(
      (changes ++ other.changes).distinct,
      (unverifiable ++ other.unverifiable).distinct,
      isRowHidden || other.isRowHidden
    )

private[marcel] object PatchConflicts:
  val none: PatchConflicts = PatchConflicts(Nil, Nil, isRowHidden = false)

  def patchesIn(args: Any): List[(String, Patch[?])] =
    args match
      case product: Product =>
        product.productElementNames
          .zip(product.productIterator)
          .flatMap((argument, value) => patchesWithin(value).map(argument -> _))
          .toList
      // The arguments can be the patch itself, which then has no name.
      case other => patchesWithin(other).map("args" -> _)

  def editedPaths(args: Any): Set[String] =
    patchesIn(args)
      .flatMap((argument, patch) => patch.fields.keys.map(FormPath.patchField(argument, _)))
      .toSet

  private def patchesWithin(value: Any): List[Patch[?]] = value match
    case patch: Patch[?] => List(patch)
    // Walking its bytes would cost as much as the file is long.
    case _: FileContent => Nil
    case values: Iterable[?] => values.iterator.flatMap(patchesWithin).toList
    case product: Product => product.productIterator.flatMap(patchesWithin).toList
    case _ => Nil

  def in(
      args: Any,
      db: TypedDb[?],
      reader: RowReader,
      shown: ShownRows = ShownRows.Unplaced
  ): PatchConflicts =
    patchesIn(args)
      .filterNot((_, patch) => patch.isEmpty)
      .map((argument, patch) => of(argument, patch, patch.schema.entityDef)(db, reader, shown))
      .foldLeft(none)(_ ++ _)

  private def of[E](
      argument: String,
      patch: Patch[?],
      entityDef: EntityDef[E]
  )(db: TypedDb[?], reader: RowReader, shown: ShownRows): PatchConflicts =
    db.findOne(entityDef, patch.rowRef.toRef).toOption.fold(none) { row =>
      if !reader.canRead(entityDef, row) then none.copy(isRowHidden = true)
      else
        val current = encodeAsMap(row)(using entityDef.encoder)
        val stored = patch.schema.valuesIn(current)
        def isStored(name: String, value: Json): Boolean =
          patch.schema.fields(name).isSame(value, stored(name))
        val paths = patch.fields.toList
          .sortBy(_._1)
          .filterNot(isStored)
          .map((name, _) => name -> FormPath.patchField(argument, name))
        val rows =
          shown.rowsShown(paths.map(_._2).toSet, entityDef, patch.rowRef.toRef, current, reader)
        paths
          .map { (name, path) =>
            def changedFrom(seen: Option[Json]): PatchConflicts =
              if seen.exists(isStored(name, _)) then none
              else none.copy(changes = List(ConflictFacts.Change(path, seen, stored(name))))
            rows.get(path) match
              case Some(ShownRow.Found(row)) =>
                changedFrom(Some(patch.schema.fields(name).valueIn(row, name)))
              case Some(ShownRow.Untold) => changedFrom(None)
              case None =>
                val seen = patch.seen.get(name)
                changedFrom(seen).copy(
                  unverifiable = Option.when(seen.isEmpty)(unverifiable(path)).toList
                )
          }
          .foldLeft(none)(_ ++ _)
    }

  private def unverifiable(path: String): OperationError =
    OperationError.defect(
      DefectCode.UnverifiableEdit,
      s"Reject: the patch does not say what the person saw in $path; build it with " +
        "Patch.fromRow, or bind the form before every update"
    )
