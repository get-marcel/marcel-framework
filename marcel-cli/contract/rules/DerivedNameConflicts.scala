package marcel.cli.contract.rules

import marcel.cli.contract.model.*

private[cli] enum DerivedNameConflict:
  case Reserved(name: String, path: String, owner: String)

  case Divergent(name: String, path: String, otherPath: String)

private[cli] enum PatchShapeConflict:
  case Reserved(name: String, path: String, owner: String)

  case Divergent(name: String, path: String, otherPath: String, difference: PatchDifference)

private[cli] enum PatchDifference:
  case Entity, Fields, FieldOrder

/** Derived object-shape names that collide with another name the app needs. */
private[cli] object DerivedNameConflicts:
  import DerivedProducts.nested

  /** Reserve framework names only when scaffolding writes them here. */
  private val ScaffoldOwnedNames: Map[String, String] =
    val appOwned = List(
      "AppAccess",
      "AppMain",
      "AppPorts",
      "AppScenario",
      "AppScope",
      "Copy",
      "CommandPorts",
      "Ports",
      "PortFakes",
      "Schema"
    ).map(name => name -> s"the app's own $name declaration")
    val scaffolderOwned = List("ContractAccess", "ContractPolicies", "RuleErrors")
      .map(name => name -> s"the scaffolder-owned $name object")
    val frameworkOwned = List(
      "AccessRule",
      "AlreadyPast",
      "AsyncWriteScope",
      "AuthContext",
      "Authed",
      "AuthedLiveQuery",
      "AuthedQuery",
      "BoundedInt",
      "Clock",
      "CopyCatalog",
      "Db",
      "Email",
      "Entity",
      "EnumCodec",
      "EnumCopy",
      "EventDraft",
      "Handler",
      "HexColor",
      "Html",
      "Invariant",
      "Invariants",
      "Json",
      "LengthString",
      "Live",
      "LiveQueryHandler",
      "LiveQuerySpec",
      "MarcelCodec",
      "MarcelEntity",
      "MarcelEntityCompanion",
      "MarcelScope",
      "MaxLengthString",
      "MinLengthString",
      "MoneyCents",
      "NonEmptyString",
      "NonNegativeInt",
      "OperationError",
      "Patch",
      "PatchSchema",
      "PatchShape",
      "PageEffect",
      "PhoneNumber",
      "PositiveInt",
      "Public",
      "PublicLiveQuery",
      "PublicLiveQueryHandler",
      "PublicQuery",
      "ReadRule",
      "ReadRuleEntry",
      "ReadRules",
      "RefTo",
      "ScopeRegistry",
      "ServerQuery",
      "Slug",
      "Step",
      "TemporalRule",
      "TemporalRuleSet",
      "TemporalRules",
      "Transitions",
      "UrlString",
      "User",
      "Viewer",
      "WriteRule",
      "WriteRules",
      "YearWeek"
    ).map(name => name -> s"the framework type $name")
    (appOwned ++ scaffolderOwned ++ frameworkOwned).toMap

  private def reservedNames(document: ContractDocument): Map[String, String] =
    val entities = document.model.entities.flatMap(entity =>
      List(entity.ref -> s"entity ${entity.id}", s"New${entity.ref}" -> s"entity ${entity.id}")
    )
    val enums = document.model.enums.map(value => value.ref -> s"enum ${value.id}")
    val useCases = document.allCases.map(useCase => useCase.ref -> s"use case ${useCase.id}")
    val transitions = document.transitions.map((entity, transition) =>
      transition.ref -> s"transition ${entity.id}.${transition.id}"
    )
    ScaffoldOwnedNames ++ (entities ++ enums ++ useCases ++ transitions).toMap

  /** Equal names conflict unless they emit the same product structure. */
  def conflicts(references: ContractReferences): List[DerivedNameConflict] =
    val reserved = reservedNames(references.document)
    val derived = references.document.derivedProducts.zipWithIndex
    val firstByName = derived.foldLeft(Map.empty[String, (DerivedProductSite, Int)]) {
      case (found, (site, index)) =>
        found.updatedWith(site.product.name)(_.orElse(Some(site, index)))
    }
    derived.flatMap { case (site, index) =>
      val name = site.product.name
      reserved.get(name) match
        case Some(owner) => Some(DerivedNameConflict.Reserved(name, site.path, owner))
        case None =>
          firstByName.get(name).collect {
            case (first, firstIndex)
                if firstIndex != index &&
                  !hasSameRenderedStructure(first.product, site.product, references) =>
              DerivedNameConflict.Divergent(name, site.path, first.path)
          }
    }.distinct

  def patchShapeConflicts(document: ContractDocument): List[PatchShapeConflict] =
    val reserved = reservedNames(document) ++
      DerivedProducts.generatedHandlers(document) ++
      document.derivedProducts.map(site => site.product.name -> s"the object shape at ${site.path}")
    val patches = for
      command <- document.commands
      (argument, index) <- command.patchArguments
    yield argument.patch -> s"${document.useCasePath(command)}.args[$index].type.shape"
    val firstByShape = patches.groupMapReduce(_._1.shape)(identity)((first, _) => first)
    patches.flatMap { (patch, path) =>
      reserved.get(patch.shape) match
        case Some(owner) => Some(PatchShapeConflict.Reserved(patch.shape, path, owner))
        case None =>
          firstByShape.get(patch.shape).flatMap { (first, firstPath) =>
            difference(first, patch).map(
              PatchShapeConflict.Divergent(patch.shape, path, firstPath, _)
            )
          }
    }

  private def difference(
      first: PatchOf,
      other: PatchOf
  ): Option[PatchDifference] =
    if first.entity != other.entity then Some(PatchDifference.Entity)
    else if first.fields.toList.toSet != other.fields.toList.toSet then Some(PatchDifference.Fields)
    else Option.when(first.fields != other.fields)(PatchDifference.FieldOrder)

  /** Compare emitted fields, ignoring facets the scaffold does not render. */
  private def hasSameRenderedStructure(
      left: DerivedProduct,
      right: DerivedProduct,
      references: ContractReferences
  ): Boolean =
    def rendered(product: DerivedProduct): List[(String, Boolean, String)] =
      product.fields.map(field =>
        (
          field.name,
          field.required,
          renderedType(field.`type`, nested(product.name, field.name), references)
        )
      )
    rendered(left) == rendered(right)

  private def renderedType(
      shape: ValueShape,
      productName: String,
      references: ContractReferences
  ): String = shape match
    case _: ValueShape.ObjectOf => productName
    case ValueShape.ListOf(items, _, _) =>
      s"List[${renderedType(items, productName, references)}]"
    case other => SemanticTypes.expected(other, references)
