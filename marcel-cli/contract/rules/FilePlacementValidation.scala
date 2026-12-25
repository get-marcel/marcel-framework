package marcel.cli.contract.rules

import marcel.cli.contract.model.*
import marcel.cli.report.*

private[cli] object FilePlacementValidation:
  import ContractCode.FilePlacementForbidden

  def entityField(field: Field, path: String, entity: Entity): List[Diagnostic] =
    field.`type` match
      case ValueShape.File => Nil
      case shape =>
        uploads(shape, field.name, s"$path.type") ++ filePaths(shape, field.name).map(filePath =>
          Diagnostic(
            FilePlacementForbidden,
            s"$path.type",
            s"'$filePath' is a file inside a list or object shape on entity '${entity.id}', " +
              "which the framework stores as opaque JSON",
            Some(
              "Declare the file as its own top-level field on the entity, or make the shape its " +
                "own entity (one row per element) carrying the file as a normal field."
            )
          )
        )

  /** A command alone takes an upload, as the argument's own type. */
  def argument(operation: UseCase.Operation, field: Field, path: String): List[Diagnostic] =
    val uploadFindings = (operation, field.`type`) match
      case (_: UseCase.Command, ValueShape.FileContent) => Nil
      case (_, shape) => uploads(shape, field.name, s"$path.type")
    uploadFindings ++ filePaths(field.`type`, field.name).map(argumentFile(_, s"$path.type"))

  def result(query: UseCase.Query, path: String): List[Diagnostic] =
    uploads(query.result, "result", s"$path.result")

  def patch(patch: PatchOf, path: String, references: ContractReferences): List[Diagnostic] =
    val entity = references.entity(patch)
    patch.fields.toList.zipWithIndex.flatMap((name, index) =>
      entity.fields
        .find(_.name == name)
        .toList
        .flatMap(entityField => filePaths(entityField.`type`, name))
        .map(argumentFile(_, s"$path.fields[$index]"))
    )

  private def argumentFile(filePath: String, path: String): Diagnostic =
    Diagnostic(
      FilePlacementForbidden,
      path,
      s"'$filePath' is a file in an operation argument, which would let the caller name a " +
        "stored file",
      Some(
        "Keep the file on the entity. A command that receives an upload takes an argument of " +
          "kind 'file-content'."
      )
    )

  private def uploads(shape: ValueShape, shapePath: String, path: String): List[Diagnostic] =
    shapePaths(shape, shapePath, ValueShape.FileContent).map(uploadPath =>
      Diagnostic(
        FilePlacementForbidden,
        path,
        s"'$uploadPath' is an uploaded file's content outside a command argument",
        Some(
          "Declare kind 'file-content' as the direct type of a command argument, one argument " +
            "per file. An entity field or a query result holds a stored file, kind 'file'."
        )
      )
    )

  private def filePaths(shape: ValueShape, shapePath: String): List[String] =
    shapePaths(shape, shapePath, ValueShape.File)

  private def shapePaths(
      shape: ValueShape,
      shapePath: String,
      sought: ValueShape.File.type | ValueShape.FileContent.type
  ): List[String] = shape match
    case ValueShape.ListOf(items, _, _) => shapePaths(items, shapePath, sought)
    case ValueShape.ObjectOf(fields) =>
      fields.flatMap(inner => shapePaths(inner.`type`, s"$shapePath.${inner.name}", sought))
    case other => Option.when(other == sought)(shapePath).toList
