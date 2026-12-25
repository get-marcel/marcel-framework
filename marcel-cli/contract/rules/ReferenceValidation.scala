package marcel.cli.contract.rules

import marcel.cli.contract.model.*
import marcel.cli.report.*

private[cli] object ReferenceValidation:
  import ContractCode.*

  private final case class HeldReference(
      owner: Entity,
      target: ReferenceTarget,
      semanticsPath: String
  )

  def fieldDiagnostics(
      field: Field,
      path: String,
      owner: Entity,
      references: ContractReferences
  ): List[Diagnostic] =
    semanticsDiagnostics(field, path, owner, references) ++
      referencesInsideObjectShape(field, path, owner)

  def duplicateCaptureTargets(entity: Entity, path: String): List[Diagnostic] =
    entity.fields.zipWithIndex
      .flatMap((field, fieldIndex) =>
        field.referenceSemantics.toList
          .flatMap {
            case capture: ReferenceSemantics.Capture => capture.capturedFields.toList
            case _: ReferenceSemantics.Identity => Nil
          }
          .map(capturedField =>
            capturedField.target -> s"$path.fields[$fieldIndex].referenceSemantics.capturedFields"
          )
      )
      .groupBy(_._1)
      .toList
      .sortBy(_._1)
      .collect {
        case (target, occurrences) if occurrences.sizeIs > 1 =>
          Diagnostic(
            DuplicateCaptureTarget,
            occurrences.last._2,
            s"captured target '$target' is owned by more than one reference"
          )
      }

  private def semanticsDiagnostics(
      field: Field,
      path: String,
      owner: Entity,
      references: ContractReferences
  ): List[Diagnostic] =
    field.`type` match
      case reference: ValueShape.Reference =>
        val missingSemanticsFinding = Option.when(
          owner.recordKind != RecordKind.CurrentState && field.referenceSemantics.isEmpty
        )(
          Diagnostic(
            ReferenceSemanticsRequired,
            s"$path.referenceSemantics",
            "references held by immutable-record and lifecycle-record entities must choose identity or capture"
          )
        )
        val declaredSemanticsFindings = field.referenceSemantics.toList.flatMap { semantics =>
          val held =
            HeldReference(owner, references.target(reference), s"$path.referenceSemantics")
          kindDiagnostics(semantics, held) ++ onDeleteDiagnostic(semantics, held).toList
        }
        missingSemanticsFinding.toList ++ declaredSemanticsFindings ++
          capturedFieldDiagnostics(references.captures(owner, field), path)
      case _ if field.referenceSemantics.nonEmpty =>
        List(
          Diagnostic(
            ReferenceSemanticsOnNonReference,
            s"$path.referenceSemantics",
            "referenceSemantics is only valid on reference fields"
          )
        )
      case _ => Nil

  private def kindDiagnostics(
      semantics: ReferenceSemantics,
      held: HeldReference
  ): List[Diagnostic] =
    semantics match
      case _: ReferenceSemantics.Capture =>
        CaptureConflict
          .of(held.owner, held.target)
          .map(conflict =>
            Diagnostic(
              conflict.code,
              s"${held.semanticsPath}.kind",
              captureConflictMessage(conflict, held.target)
            )
          )
      case _: ReferenceSemantics.Identity => Nil

  private def captureConflictMessage(conflict: CaptureConflict, target: ReferenceTarget): String =
    conflict match
      case CaptureConflict.SystemTarget =>
        s"'${target.id}' is framework-owned and its fields cannot be captured; use identity and " +
          "denormalize what the record needs in the handler"
      case CaptureConflict.CurrentStateOwner =>
        "current-state references stay live and cannot capture historical terms"

  private def onDeleteDiagnostic(
      semantics: ReferenceSemantics,
      held: HeldReference
  ): Option[Diagnostic] =
    val onDeletePath = s"${held.semanticsPath}.onDelete"
    val isHistoricalRecord = held.owner.recordKind != RecordKind.CurrentState
    val isSystemTarget = held.target match
      case ReferenceTarget.System(_) => true
      case ReferenceTarget.App(_) => false
    (semantics.onDelete, isSystemTarget) match
      case (ContractOnDelete.Cascade, true) =>
        Some(
          Diagnostic(
            SystemReferenceCascadeForbidden,
            onDeletePath,
            s"a '${held.target.id}' row is framework-owned and never cascade-deletes app rows; use restrict"
          )
        )
      case (ContractOnDelete.Nullify, _) if isHistoricalRecord =>
        Some(
          Diagnostic(
            RecordReferenceNullifyForbidden,
            onDeletePath,
            "nullifying a historical reference would rewrite the record"
          )
        )
      case (ContractOnDelete.Cascade, false)
          if isHistoricalRecord && held.owner.durability == Durability.Durable =>
        Some(
          Diagnostic(
            DurableRecordCascadeForbidden,
            onDeletePath,
            "a durable record cannot be cascade-deleted with its reference target"
          )
        )
      case _ => None

  private def capturedFieldDiagnostics(
      captures: List[ResolvedCapture],
      path: String
  ): List[Diagnostic] =
    captures.collect {
      case ResolvedCapture(capture, index, sourceField, ownerCopyField)
          if sourceField.`type` != ownerCopyField.`type` ||
            sourceField.required != ownerCopyField.required =>
        Diagnostic(
          CaptureFieldTypeMismatch,
          s"$path.referenceSemantics.capturedFields[$index]",
          s"captured field '${capture.target}' must match '${capture.source}' in type and requiredness"
        )
    }

  /** References must be top-level for cascade and read policy. */
  private def referencesInsideObjectShape(
      field: Field,
      path: String,
      entity: Entity
  ): List[Diagnostic] =
    def referencePaths(shape: ValueShape, shapePath: String): List[String] = shape match
      case _: ValueShape.Reference => List(shapePath)
      case ValueShape.ListOf(items, _, _) => referencePaths(items, shapePath)
      case ValueShape.ObjectOf(fields) =>
        fields.flatMap(inner => referencePaths(inner.`type`, s"$shapePath.${inner.name}"))
      case _ => Nil
    def referencePathsInsideObjectShape(shape: ValueShape, shapePath: String): List[String] =
      shape match
        case ValueShape.ObjectOf(fields) =>
          fields.flatMap(inner => referencePaths(inner.`type`, s"$shapePath.${inner.name}"))
        case ValueShape.ListOf(items, _, _) => referencePathsInsideObjectShape(items, shapePath)
        case _ => Nil
    referencePathsInsideObjectShape(field.`type`, field.name).map { reference =>
      Diagnostic(
        ReferenceInsideObjectShape,
        s"$path.type",
        s"'$reference' is a reference inside an object shape on entity '${entity.id}', " +
          "which the framework stores as opaque JSON",
        Some(
          "Promote the reference to a top-level field on the entity, or make the object shape its " +
            "own entity (one row per element) carrying the reference as a normal field."
        )
      )
    }
