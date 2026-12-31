package marcel.cli.inspection.readers

import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.rules.*
import marcel.cli.inspection.tasty.*
import marcel.cli.workspace.*
import scala.quoted.Quotes

/** The app's declared types: products, entities, enums and the `Schema`. */
private[cli] final case class DeclarationSurface(
    declarations: List[ActualDeclaration],
    products: List[ActualProduct],
    entities: List[ActualEntity],
    enums: List[ActualEnum],
    schemaLabels: List[ActualSchemaLabel]
)

private[cli] object DeclarationReader:

  private final case class EntityMetadata(
      unique: List[ActualUnique],
      ownership: Option[String],
      boundedness: Boundedness
  )

  /** File and offset keep the first read rule per entity. */
  private final case class VisibilityEntry(
      entityRef: String,
      file: String,
      offset: Int,
      visibility: ActualVisibility
  )

  private val SystemFields: Set[String] = Set("id", "createdAt", "updatedAt")

  /** `Schema` accepts entity type names, never term names. */
  private def isEntityName(value: String): Boolean =
    value.nonEmpty && value.head.isUpper && value.tail.forall(_.isLetterOrDigit)

  def read(using quotes: Quotes)(tasty: WorkspaceTasty[quotes.type]): DeclarationSurface =
    import quotes.reflect.*

    val framework = tasty.framework

    // Companion symbols hold enum cases; offsets restore their order.
    val enumCases: Map[String, List[String]] =
      tasty.definitions
        .map(_.definition.symbol)
        .filter(AppDefinitions.isEnumCase(_))
        .map(symbol =>
          (
            AppDefinitions.refOf(symbol.owner),
            symbol.pos.map(_.start).getOrElse(Int.MaxValue),
            symbol.name
          )
        )
        .groupBy(_._1)
        .view
        .mapValues(_.sortBy(_._2).map(_._3).distinct)
        .toMap

    def kindOf(symbol: Symbol): DeclarationKind =
      if symbol.flags.is(Flags.Enum) then DeclarationKind.Enum
      else if AppDefinitions.isObject(symbol) then DeclarationKind.Object
      else if symbol.flags.is(Flags.Case) then DeclarationKind.CaseClass
      else DeclarationKind.Class

    def declarationOf(appClass: AppDefinition[ClassDef]): ActualDeclaration =
      val definition = appClass.definition
      val ref = AppDefinitions.refOf(definition.symbol)
      ActualDeclaration(
        ref = ref,
        symbol = AppDefinitions.symbolKey(definition.symbol),
        kind = kindOf(definition.symbol),
        source = appClass.location,
        methods = definition.body.collect {
          case method: DefDef if !method.symbol.flags.is(Flags.Synthetic) => method.name
        }.distinct,
        values = definition.body.collect {
          case value: ValDef if !value.symbol.flags.is(Flags.Synthetic) => value.name
        }.distinct,
        enumCases = enumCases.getOrElse(ref, Nil),
        isTopLevel = definition.symbol.owner.flags.is(Flags.Package),
        patchShape = Some(AppDefinitions.patchShapeOf(definition.symbol)).filter(_.entity.nonEmpty)
      )

    def annotationArguments(annotation: Term): List[String] =
      def literals(term: Term): List[String] =
        FrameworkCall.value(term) match
          case Repeated(elements, _) => elements.flatMap(literals)
          case other => FrameworkCall.stringLiteral(other).toList
      FrameworkCall.of(annotation).toList.flatMap(_.arguments).flatMap(literals)

    // Annotation argument and declaration order come from TASTy.
    def entityMetadata(symbol: Symbol): EntityMetadata =
      def isAnnotation(annotation: Term, marker: FrameworkMarker): Boolean =
        framework.isAnyMarkerClass(annotation.tpe.typeSymbol, Set(marker))
      val annotations = symbol.annotations.sortBy(_.pos.start)
      val unique = annotations.flatMap { annotation =>
        val isNormalized = isAnnotation(annotation, FrameworkMarker.UniqueKeysNormalized)
        Option.when(isNormalized || isAnnotation(annotation, FrameworkMarker.UniqueKeys))(
          ActualUnique(annotationArguments(annotation), isNormalized)
        )
      }
      val ownership = annotations
        .filter(isAnnotation(_, FrameworkMarker.OwnedBy))
        .flatMap(annotationArguments)
        .headOption
      val boundedness =
        if annotations.exists(isAnnotation(_, FrameworkMarker.Unbounded)) then Boundedness.Unbounded
        else Boundedness.Bounded
      EntityMetadata(unique, ownership, boundedness)

    def readVisibility(rule: Term): Option[ActualVisibility] =
      FrameworkCall.of(rule).flatMap(_.formIn(FrameworkTypes.ReadVisibilityForms))

    // Only a shared rule is enforced on both platforms.
    def visibilityEntry(apply: Apply): Option[VisibilityEntry] =
      for
        call <- FrameworkCall.of(apply).filter(_.isOneOf(FrameworkTypes.ReadRuleEntryOfForms))
        entityType <- call.typeArguments.lift(2)
        location <- tasty.sources.location(call.position).filter(SourceRoot.Shared.contains)
      yield VisibilityEntry(
        entityType.dealias.typeSymbol.name,
        location.file,
        call.position.start,
        call.arguments.headOption.flatMap(readVisibility).getOrElse(ActualVisibility.Custom)
      )

    val visibilityByEntity: Map[String, ActualVisibility] =
      tasty.applications
        .flatMap(application => visibilityEntry(application.apply))
        .sortBy(entry => (entry.file, entry.offset))
        .groupBy(_.entityRef)
        .view
        .mapValues(_.head.visibility)
        .toMap

    def entityOf(entityClass: AppDefinition[ClassDef]): ActualEntity =
      val ref = AppDefinitions.refOf(entityClass.definition.symbol)
      val metadata = entityMetadata(entityClass.definition.symbol)
      ActualEntity(
        ref,
        AppDefinitions
          .fieldsOf(entityClass.definition)
          .filterNot(field => SystemFields(field.name)),
        entityClass.location,
        unique = metadata.unique,
        ownership = metadata.ownership,
        boundedness = metadata.boundedness,
        visibility = visibilityByEntity.getOrElse(ref, ActualVisibility.Uninspectable)
      )

    def isAppEnum(enumClass: AppDefinition[ClassDef]): Boolean =
      val symbol = enumClass.definition.symbol
      symbol.flags.is(Flags.Enum) && symbol.owner.flags.is(Flags.Package) &&
      !framework.isClassDerivedFromAny(symbol, Set(FrameworkMarker.MarcelScope)) &&
      !FrontendBoundary.isEscapeHatchSource(enumClass.location.file)

    def namedTupleMembers(repr: TypeRepr): List[ActualSchemaLabel] =
      framework
        .tupleElements(repr)
        .map(_.dealias.typeSymbol.name)
        .zip(framework.tupleLabels(repr))
        .map(ActualSchemaLabel(_, _))

    val schemaAliasMembers = tasty.definitions.flatMap {
      case AppDefinition(definition: TypeDef, _, _) if definition.name == "Schema" =>
        definition.rhs match
          case tree: TypeTree => namedTupleMembers(tree.tpe)
          case _ => Nil
      case _ => Nil
    }
    val schemaClassMembers = tasty.classes
      .filter(schemaClass => AppDefinitions.refOf(schemaClass.definition.symbol) == "Schema")
      .flatMap(schemaClass =>
        AppDefinitions
          .constructorParams(schemaClass.definition)
          .map(param => ActualSchemaLabel(param.tpt.tpe.dealias.typeSymbol.name, param.name))
      )

    val classes = tasty.classes
    DeclarationSurface(
      declarations = classes
        .map(declarationOf)
        .distinctBy(_.symbol)
        .sortBy(declaration =>
          (declaration.source.file, declaration.source.line, declaration.symbol)
        ),
      // A later case class of the same name replaces an earlier one.
      products = classes
        .filter(_.definition.symbol.flags.is(Flags.Case))
        .map(productClass =>
          ActualProduct(
            AppDefinitions.refOf(productClass.definition.symbol),
            AppDefinitions.fieldsOf(productClass.definition),
            productClass.location
          )
        )
        .reverse
        .distinctBy(_.ref)
        .sortBy(_.ref),
      entities = classes
        .filter(entityClass =>
          framework
            .isClassDerivedFromAny(entityClass.definition.symbol, Set(FrameworkMarker.Entity))
        )
        .map(entityOf)
        .distinctBy(_.ref)
        .sortBy(_.ref),
      enums = classes
        .filter(isAppEnum)
        .map(enumClass =>
          val ref = AppDefinitions.refOf(enumClass.definition.symbol)
          ActualEnum(ref, enumCases.getOrElse(ref, Nil), enumClass.location)
        )
        .distinctBy(_.ref)
        .sortBy(_.ref),
      // An entity listed twice keeps its first label.
      schemaLabels = (schemaAliasMembers ++ schemaClassMembers)
        .filter(member => isEntityName(member.entityRef))
        .distinctBy(_.entityRef)
        .sortBy(_.entityRef)
    )
