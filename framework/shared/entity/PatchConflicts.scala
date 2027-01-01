package marcel.entity

import marcel.core.{
  CommandSpec,
  DefectCode,
  EntityDef,
  FrameworkErrors,
  OperationError,
  encodeAsMap
}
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

  /** `blockers` replace a refusal: the sender may not read the row, or did not say what they saw.
    */
  final case class Found(changes: List[ConflictFacts.Change], blockers: List[OperationError]):
    def ++(other: Found): Found =
      Found((changes ++ other.changes).distinct, (blockers ++ other.blockers).distinct)

  object Found:
    val nothing: Found = Found(Nil, Nil)

  def in(args: Any, db: TypedDb[?], reader: RowReader): Found =
    patchesIn(args)
      .filterNot((_, patch) => patch.isEmpty)
      .map((argument, patch) => foundIn(argument, patch, patch.schema.entityDef)(db, reader))
      .foldLeft(Found.nothing)(_ ++ _)

  private def foundIn[E](
      argument: String,
      patch: Patch[?],
      entityDef: EntityDef[E]
  )(db: TypedDb[?], reader: RowReader): Found =
    val edited = patch.fields.toList.sortBy(_._1)
    db.findOne(entityDef, patch.rowRef.toRef).toOption.fold(Found.nothing) { row =>
      // Answer the same whatever the row holds: the sender may not read it.
      if !reader.canRead(entityDef, row) then
        Found(
          edited.map((name, _) =>
            ConflictFacts.Change(FormPath.patchField(argument, name), None, Json.Null)
          ),
          List(
            OperationError.Permission(FrameworkErrors.Forbidden, Message(FrameworkCopy.forbidden))
          )
        )
      else
        val stored = patch.schema.valuesIn(encodeAsMap(row)(using entityDef.encoder))
        def isStored(name: String, value: Json): Boolean =
          patch.schema.fields(name).isSame(value, stored(name))
        edited
          .filterNot(isStored)
          .flatMap { (name, _) =>
            val path = FormPath.patchField(argument, name)
            val seen = patch.seen.get(name)
            Option.unless(seen.exists(isStored(name, _)))(
              Found(
                List(ConflictFacts.Change(path, seen, stored(name))),
                Option
                  .when(seen.isEmpty)(
                    unverifiable(
                      s"the patch does not say what the person saw in $path; build it with " +
                        "Patch.fromRow, or bind the form before every update"
                    )
                  )
                  .toList
              )
            )
          }
          .foldLeft(Found.nothing)(_ ++ _)
    }

  private def unverifiable(reason: String): OperationError =
    OperationError.defect(DefectCode.UnverifiableEdit, s"Reject: $reason")

/** Asks a command what to do about the conflicts its run met. */
private[marcel] object ConflictRefusal:
  /** The errors that refuse the command; `Nil` stores it. */
  def of[A](
      spec: CommandSpec[?, ?, A, ?],
      patches: PatchConflicts.Found,
      facts: ConflictFacts
  ): List[OperationError] =
    if facts.changes.isEmpty && facts.kind != Conflict.Kind.Removed then Nil
    else
      spec.whenDataChangedSinceSeen(Conflict[A](facts)) match
        case ConflictDecision.Overwrite => Nil
        case ConflictDecision.Reject(message) =>
          if patches.blockers.nonEmpty then patches.blockers else facts.refusal(message)
        case ConflictDecision.Undeclared if patches.changes.isEmpty => Nil
        case ConflictDecision.Undeclared =>
          List(
            OperationError.defect(
              DefectCode.UndeclaredConflictDecision,
              "this command edits through a Patch and does not say what happens when someone else " +
                "changed the same field; add `override def whenDataChangedSinceSeen(conflict: " +
                "Conflict[Args]) = Reject(Copy.x)`, or answer `Overwrite`, in its spec"
            )
          )
