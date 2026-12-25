package marcel.cli.contract.model

import marcel.values.IntervalEnd

/** The lookups that name a reference or enum shape's Scala type. */
trait ShapeReferences:
  def targetRef(reference: ValueShape.Reference): String
  def enumeration(enumRef: ValueShape.EnumRef): ContractEnum

object SemanticTypes:
  /** A field's type, `Option` when optional; a patch argument's `marcel.Patch[<shape>]`. */
  def expected(argument: Argument, references: ShapeReferences): String = argument match
    case field: Field =>
      val base = expected(field.`type`, references)
      if field.required then base else s"Option[$base]"
    case patch: PatchArgument => expected(patch.patch)

  def expected(patch: PatchOf): String = patchType(patch, _.contractName)

  private[cli] def source(patch: PatchOf): String = patchType(patch, _.sourceName)

  private def patchType(patch: PatchOf, qualified: QualifiedFrameworkType => String): String =
    s"${qualified(QualifiedFrameworkType.Patch)}[${patch.shape}]"

  /** The contract's type text: simple names, and `marcel.<Name>` for qualified framework types. */
  def expected(shape: ValueShape, references: ShapeReferences): String =
    render(shape, references, _.contractName)

  /** Scaffolded source spells qualified framework types by their import path. */
  private[cli] def source(shape: ValueShape, references: ShapeReferences): String =
    render(shape, references, _.sourceName)

  private val Instant = ImportedName.of(classOf[java.time.Instant])
  private val LocalDate = ImportedName.of(classOf[java.time.LocalDate])
  private val LocalTime = ImportedName.of(classOf[java.time.LocalTime])
  private val YearMonth = ImportedName.of(classOf[java.time.YearMonth])
  private val Json = ImportedName.of(classOf[io.circe.Json])

  /** The non-framework names a rendered value type can spell. */
  private[cli] val platformNames: Set[ImportedName] =
    Set(Instant, LocalDate, LocalTime, YearMonth, Json)

  // complexity-allow: one flat case per value shape and its facets.
  private def render(
      shape: ValueShape,
      references: ShapeReferences,
      qualified: QualifiedFrameworkType => String
  ): String =
    shape match
      case ValueShape.Text(TextFormatKind.Email, _, _, _) => "Email"
      case ValueShape.Text(TextFormatKind.Url, _, _, _) => "UrlString"
      case ValueShape.Text(TextFormatKind.Slug, _, _, _) => "Slug"
      case ValueShape.Text(TextFormatKind.Phone, _, _, _) => "PhoneNumber"
      case ValueShape.Text(TextFormatKind.HexColor, _, _, _) =>
        qualified(QualifiedFrameworkType.HexColor)
      case ValueShape.Text(_, Some(min), Some(max), _) =>
        s"LengthString[$min,$max]"
      case ValueShape.Text(_, Some(min), _, _) if min == 1 => "NonEmptyString"
      case ValueShape.Text(_, Some(min), _, _) => s"MinLengthString[$min]"
      case ValueShape.Text(_, None, Some(max), _) => s"MaxLengthString[$max]"
      case _: ValueShape.Text => "String"
      case ValueShape.Integer(NumericDomain.Range(Some(min), Some(max))) =>
        s"BoundedInt[$min,$max]"
      case ValueShape.Integer(NumericDomain.Range(Some(min), _)) if min == 1 => "PositiveInt"
      case ValueShape.Integer(NumericDomain.Range(Some(min), _)) if min == 0 => "NonNegativeInt"
      case _: ValueShape.Integer => "Long"
      case _: ValueShape.Decimal => "BigDecimal"
      case ValueShape.Money(currency, _, _) => s"MoneyCents[\"${currency.value}\"]"
      case ValueShape.Duration(_, domain) if requiresPositiveDuration(domain) =>
        qualified(QualifiedFrameworkType.PositiveDuration)
      case _: ValueShape.Duration => qualified(QualifiedFrameworkType.NonNegativeDuration)
      case ValueShape.Bool => "Boolean"
      case ValueShape.Date => LocalDate.name
      case ValueShape.Month => YearMonth.name
      case ValueShape.Week => qualified(QualifiedFrameworkType.YearWeek)
      case ValueShape.TimeOfDay => LocalTime.name
      case ValueShape.DateTime => Instant.name
      case ValueShape.DateTimeInterval => qualified(QualifiedFrameworkType.DateTimeInterval)
      case ValueShape.DateInterval(IntervalEnd.Inclusive) =>
        qualified(QualifiedFrameworkType.InclusiveDateInterval)
      case ValueShape.DateInterval(IntervalEnd.Exclusive) =>
        qualified(QualifiedFrameworkType.ExclusiveDateInterval)
      case ValueShape.MonthInterval(IntervalEnd.Inclusive) =>
        qualified(QualifiedFrameworkType.InclusiveMonthInterval)
      case ValueShape.MonthInterval(IntervalEnd.Exclusive) =>
        qualified(QualifiedFrameworkType.ExclusiveMonthInterval)
      case ValueShape.TimeOfDayInterval =>
        qualified(QualifiedFrameworkType.TimeOfDayInterval)
      case ValueShape.File => qualified(QualifiedFrameworkType.StoredFileRef)
      case ValueShape.FileContent => qualified(QualifiedFrameworkType.FileContent)
      case reference: ValueShape.Reference =>
        s"RefTo[${references.targetRef(reference)}]"
      case enumRef: ValueShape.EnumRef => references.enumeration(enumRef).ref
      case ValueShape.ListOf(items, _, _) => s"List[${render(items, references, qualified)}]"
      case ValueShape.ObjectOf(_) => "product"
      case _: ValueShape.JsonValue => Json.name

  /** A declared facet the emitted Scala type does not enforce. */
  final case class DegradedFacet(facet: String, emitted: String)

  /** Facet loss is advisory until a primitive can carry that constraint. */
  def degraded(shape: ValueShape, references: ShapeReferences): List[DegradedFacet] =
    val emitted = expected(shape, references)
    def drop(facets: String*): List[DegradedFacet] =
      facets.toList.map(DegradedFacet(_, emitted))
    shape match
      case ValueShape.Text(
            TextFormatKind.HexColor | TextFormatKind.Phone,
            minLength,
            maxLength,
            _
          ) =>
        drop(minLength.map(_ => "minLength").toList ++ maxLength.map(_ => "maxLength").toList*)
      case _: ValueShape.Text => Nil
      case ValueShape.Integer(domain) => degradedDomain(domain, emitted)
      case ValueShape.Duration(_, domain) => durationLoss(domain, emitted)
      case ValueShape.Decimal(min, max, scale) =>
        drop(
          (min.map(_ => "min").toList ++ max.map(_ => "max").toList ++
            scale.map(_ => "scale").toList)*
        )
      case ValueShape.Money(_, minCents, maxCents) =>
        drop((minCents.map(_ => "minCents").toList ++ maxCents.map(_ => "maxCents").toList)*)
      case ValueShape.ListOf(_, minItems, maxItems) =>
        drop((minItems.map(_ => "minItems").toList ++ maxItems.map(_ => "maxItems").toList)*)
      case _ => Nil

  private def requiresPositiveDuration(domain: NumericDomain): Boolean = domain match
    case NumericDomain.Range(Some(min), _) => min >= 1
    case NumericDomain.Allowed(values) => values.minimum >= 1
    case _ => false

  // Units are minutes or longer: a positive minimum exceeds 1 ms.
  private def durationLoss(domain: NumericDomain, emitted: String): List[DegradedFacet] =
    val lost = domain match
      case NumericDomain.Range(min, max) =>
        min.filter(_ > 0).map(_ => "min").toList ++ max.map(_ => "max").toList
      case NumericDomain.Allowed(_) => List("allowedValues")
      case NumericDomain.Unbounded => Nil
    lost.map(DegradedFacet(_, emitted))

  /** Domain integer primitives carry ranges; Long does not. */
  private def degradedDomain(domain: NumericDomain, emitted: String): List[DegradedFacet] =
    if emitted != "Long" then Nil
    else
      domain match
        case NumericDomain.Unbounded => Nil
        case NumericDomain.Range(min, max) =>
          (min.map(_ => "min").toList ++ max.map(_ => "max").toList)
            .map(DegradedFacet(_, emitted))
        case NumericDomain.Allowed(_) => List(DegradedFacet("allowedValues", emitted))
