package marcel.cli.drift

import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*

private[cli] object FieldDrift:
  import DriftDiagnostic.mismatch

  /** A name or order difference hides type differences, which would cascade. */
  def diagnostics(
      expected: List[Argument],
      actual: List[ActualField],
      path: String,
      source: SourceLocation,
      shapes: ShapeLookup
  ): List[Diagnostic] =
    if expected.map(_.name) != actual.map(_.name) then
      List(
        mismatch(
          DriftCode.ParameterOrderMismatch,
          path,
          "Scala parameter names/order differ from the contract",
          Divergence.of(expected = expected.map(_.name), actual = actual.map(_.name)),
          source
        )
      )
    else
      expected.zip(actual).zipWithIndex.flatMap { case ((argument, found), index) =>
        fieldTypeMismatch(argument, found, s"$path[$index].type", source, shapes)
      }

  private def fieldTypeMismatch(
      argument: Argument,
      found: ActualField,
      path: String,
      source: SourceLocation,
      shapes: ShapeLookup
  ): Option[Diagnostic] =
    val difference = argument match
      case field: Field =>
        Option.when(!ShapeConformance.isFieldConformant(field, found.scalaType, shapes))(
          ShapeConformance.explainFieldMismatch(field, found.scalaType, shapes)
        )
      case patch: PatchArgument =>
        ShapeConformance.patchMismatch(patch.patch, found, shapes).map(Some(_))
    difference.map(detail =>
      mismatch(
        DriftCode.ParameterTypeMismatch,
        path,
        s"${argument.name} has incompatible Scala type" +
          detail.map(text => s" — $text").getOrElse(""),
        Divergence.of(
          expected = SemanticTypes.expected(argument, shapes.references),
          actual = found.scalaType
        ),
        source
      )
    )
