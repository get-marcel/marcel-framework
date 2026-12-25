package marcel.cli.drift

import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*

/** The contract's shape lookups and the app's case classes by name. */
final case class ShapeLookup(
    references: ShapeReferences,
    productsByRef: Map[String, ActualProduct]
)

/** Whether a Scala type the app declares carries a contract shape. */
object ShapeConformance:

  def isConformant(expected: String, actual: String): Boolean =
    val normalizedExpected = normalize(expected)
    val normalizedActual = normalize(actual)
    normalizedExpected == normalizedActual || areTypesCompatible(
      normalizedExpected,
      normalizedActual
    )

  def isConformant(shape: ValueShape, actual: String, shapes: ShapeLookup): Boolean =
    shape match
      case ValueShape.ObjectOf(fields) =>
        shapes.productsByRef.get(simpleName(actual)).exists { product =>
          fields.map(_.name) == product.fields.map(_.name) &&
          fields
            .zip(product.fields)
            .forall((field, found) => isFieldConformant(field, found.scalaType, shapes))
        }
      case ValueShape.ListOf(items, _, _) =>
        unwrapCollection(actual).exists(inner => isConformant(items, inner, shapes))
      case other => isConformant(SemanticTypes.expected(other, shapes.references), actual)

  /** An optional contract field conforms only as `Option` of its type. */
  def isFieldConformant(field: Field, scalaType: String, shapes: ShapeLookup): Boolean =
    (field.required || isOption(scalaType)) &&
      isConformant(field.`type`, fieldValueType(field, scalaType), shapes)

  /** Describes the first field-level mismatch between shape and type. */
  def explainMismatch(shape: ValueShape, actual: String, shapes: ShapeLookup): Option[String] =
    MismatchExplanation(shapes).of(shape, actual, "")

  /** Explains a field mismatch, optionality included. */
  def explainFieldMismatch(field: Field, scalaType: String, shapes: ShapeLookup): Option[String] =
    MismatchExplanation(shapes).ofField(field, scalaType, "")

  private def fieldValueType(field: Field, scalaType: String): String =
    if field.required then scalaType else unwrapOption(scalaType)

  private final case class MismatchExplanation(shapes: ShapeLookup):
    def of(shape: ValueShape, actual: String, path: String): Option[String] = shape match
      case ValueShape.ObjectOf(fields) => ofProduct(fields, actual, path)
      case ValueShape.ListOf(items, _, _) =>
        unwrapCollection(actual) match
          case None => at(path, s"expected a list, found $actual")
          case Some(inner) => of(items, inner, path)
      case other =>
        val wanted = SemanticTypes.expected(other, shapes.references)
        Option
          .when(!isConformant(wanted, actual))(())
          .flatMap(_ => at(path, s"expected $wanted, found $actual"))

    private def ofProduct(fields: List[Field], actual: String, path: String): Option[String] =
      shapes.productsByRef.get(simpleName(actual)) match
        case None => at(path, s"'${simpleName(actual)}' is not an app case class")
        case Some(product) if fields.map(_.name) != product.fields.map(_.name) =>
          at(path, fieldSetDifference(fields, product))
        case Some(product) =>
          fields
            .zip(product.fields)
            .flatMap((field, found) =>
              ofField(
                field,
                found.scalaType,
                if path.isEmpty then field.name else s"$path.${field.name}"
              )
            )
            .headOption

    def ofField(field: Field, scalaType: String, path: String): Option[String] =
      if !field.required && !isOption(scalaType) then
        at(path, "optional in the contract, required in Scala")
      else of(field.`type`, fieldValueType(field, scalaType), path)

    private def fieldSetDifference(fields: List[Field], product: ActualProduct): String =
      val wanted = fields.map(_.name)
      val found = product.fields.map(_.name)
      val missing = wanted.filterNot(found.contains).map(name => s"missing '$name'")
      val extra = found.filterNot(wanted.contains).map(name => s"unexpected '$name'")
      if missing.isEmpty && extra.isEmpty then
        s"'${product.ref}' declares the same fields in a different order " +
          s"(${found.mkString(", ")} vs ${wanted.mkString(", ")})"
      else (missing ++ extra).mkString(s"'${product.ref}' has ", ", ", "")

    private def at(path: String, message: String): Option[String] =
      Some(if path.isEmpty then message else s"$path: $message")

  /** Why an inspected argument is not the contract's patch, if it is not. */
  def patchMismatch(patch: PatchOf, found: ActualField, shapes: ShapeLookup): Option[String] =
    val wanted = SemanticTypes.expected(patch)
    val entityRef = shapes.references.targetRef(ValueShape.Reference(patch.entity))
    val fields = patch.fields.toList
    def listed(names: List[String]): String = names.mkString("(", ", ", ")")
    found.patch match
      case Some(shape) if shape.ref == patch.shape =>
        if !shape.entity.contains(entityRef) then
          Some(s"'${patch.shape}' does not extend PatchShape[$entityRef]")
        else
          Option.when(shape.fields != fields)(
            s"'${patch.shape}' declares ${listed(shape.fields)}, the contract patches ${listed(fields)}"
          )
      case _ => Some(s"expected $wanted, found ${found.scalaType}")

  private def simpleName(value: String): String =
    normalize(value).takeWhile(_ != '[')

  private def isOption(value: String): Boolean = normalize(value).startsWith("Option[")

  private def unwrapOption(value: String): String =
    val normalized = normalize(value)
    if normalized.startsWith("Option[") then normalized.stripPrefix("Option[").stripSuffix("]")
    else normalized

  private def unwrapCollection(value: String): Option[String] =
    val normalized = normalize(value)
    List("List", "Seq", "Vector").collectFirst {
      case name if normalized.startsWith(s"$name[") =>
        normalized.stripPrefix(s"$name[").stripSuffix("]")
    }

  /** Compare canonical types without package-prefix rewrites. */
  private def normalize(value: String): String = value.replace(" ", "")

  private def areTypesCompatible(expected: String, actual: String): Boolean = expected match
    case "String" => actual == "String"
    case "Long" => Set("Int", "Long")(actual)
    case "PositiveInt" => actual == "PositiveInt" || actual.startsWith("BoundedInt[1,")
    case "NonNegativeInt" =>
      actual == "NonNegativeInt" || actual.startsWith("BoundedInt[0,")
    case "BigDecimal" => Set("BigDecimal", "Double")(actual)
    case "Json" => Set("Json", "JsonObject")(actual)
    case "product" => false
    case _ => false
