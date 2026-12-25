package marcel.cli.contract.rules

import marcel.cli.contract.model.*
import marcel.cli.report.*

private[cli] object FieldValidation:
  import ContractCode.*

  def diagnostics(field: Field, path: String, references: ShapeReferences): List[Diagnostic] =
    val blankLabelFinding =
      BlankProse.diagnostic(field.label, LabelRequired, s"$path.label", "label")
    blankLabelFinding.toList ++
      degradedFacets(field.`type`, s"$path.type", references) ++
      shapeDiagnostics(field.`type`, s"$path.type", references)

  private def shapeDiagnostics(
      shape: ValueShape,
      path: String,
      references: ShapeReferences
  ): List[Diagnostic] =
    val reversedRangeFinding = reversedRange(shape).map(Diagnostic(InvalidRange, path, _))
    val nestedFieldFindings = shape match
      case ValueShape.ListOf(items, _, _) => shapeDiagnostics(items, s"$path.items", references)
      case ValueShape.ObjectOf(fields) =>
        fields.zipWithIndex.flatMap((nestedField, index) =>
          diagnostics(nestedField, s"$path.fields[$index]", references)
        )
      case _ => Nil
    reversedRangeFinding.toList ++ nestedFieldFindings

  private def reversedRange(shape: ValueShape): Option[String] = shape match
    case ValueShape.Integer(NumericDomain.Range(min, max)) =>
      Option.when(isReversed(min, max))("integer min cannot exceed max")
    case ValueShape.Duration(_, NumericDomain.Range(min, max)) =>
      Option.when(isReversed(min, max))("duration min cannot exceed max")
    case text: ValueShape.Text =>
      Option.when(isReversed(text.minLength, text.maxLength))("invalid text length range")
    case decimal: ValueShape.Decimal =>
      Option.when(isReversed(decimal.min, decimal.max))("decimal min cannot exceed max")
    case money: ValueShape.Money =>
      Option.when(isReversed(money.minCents, money.maxCents))("money min cannot exceed max")
    case ValueShape.ListOf(_, min, max) =>
      Option.when(isReversed(min, max))("invalid list size range")
    case _ => None

  private def isReversed[A](low: Option[A], high: Option[A])(using order: Ordering[A]): Boolean =
    low.zip(high).exists(order.gt)

  /** Facets omitted from generated types are reported as warnings. */
  private def degradedFacets(
      shape: ValueShape,
      path: String,
      references: ShapeReferences
  ): List[Diagnostic] =
    SemanticTypes.degraded(shape, references).map { dropped =>
      Diagnostic(
        UnsupportedFacet,
        s"$path.${dropped.facet}",
        s"'${dropped.facet}' is declared but ${dropped.emitted} does not carry it; the app only " +
          "honours it if the handler re-implements it by hand"
      )
    }
