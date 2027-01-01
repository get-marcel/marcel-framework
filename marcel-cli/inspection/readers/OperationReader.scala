package marcel.cli.inspection.readers

import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.tasty.*
import marcel.cli.report.*
import scala.quoted.Quotes

/** The app's operations, their handlers and what `AppMain` registers. */
private[cli] final case class OperationSurface(
    operations: List[ActualOperation],
    handlers: List[ActualHandler],
    registrations: List[ActualRegistration]
)

private enum MemberBody[+T]:
  case Abstract
  case Defined(rhs: T)

private[cli] object OperationReader:

  private final case class Spec(
      ref: String,
      kind: OperationKind,
      argumentRef: String,
      resultType: Option[ActualResultType],
      symbol: String,
      access: SpecAccess,
      source: SourceLocation,
      isOptimisticHintEmpty: Boolean,
      isConflictUndecided: Boolean
  )

  private final case class SpecShape(
      kind: OperationKind,
      marker: FrameworkMarker,
      resultTypeArgumentIndex: Option[Int],
      shouldInspectOptimisticHint: Boolean
  )

  private val SpecShapes = List(
    SpecShape(
      OperationKind.Command,
      FrameworkMarker.CommandSpec,
      resultTypeArgumentIndex = None,
      shouldInspectOptimisticHint = true
    ),
    SpecShape(
      OperationKind.ExternalQuery,
      FrameworkMarker.QuerySpec,
      resultTypeArgumentIndex = Some(4),
      shouldInspectOptimisticHint = false
    ),
    SpecShape(
      OperationKind.LiveQuery,
      FrameworkMarker.LiveQuerySpec,
      resultTypeArgumentIndex = Some(4),
      shouldInspectOptimisticHint = false
    )
  )

  private val RegistrationMembers: Set[String] = Set("handlers", "queries", "liveQueries")

  def read(using
      quotes: Quotes
  )(tasty: WorkspaceTasty[quotes.type], products: List[ActualProduct]): OperationSurface =
    import quotes.reflect.*

    val framework = tasty.framework

    def isHandler(symbol: Symbol): Boolean =
      framework.isClassDerivedFromAny(symbol, FrameworkMarker.operationHandlers)

    def member(definition: ClassDef, name: String): Option[MemberBody[Term]] =
      definition.body.collectFirst {
        case value: ValOrDefDef if value.name == name =>
          value.rhs.fold(MemberBody.Abstract)(MemberBody.Defined(_))
      }

    // Unsupported access is custom; absent access is uninspectable.
    def specAccess(definition: ClassDef): SpecAccess =
      member(definition, "access").fold(SpecAccess.Uninspectable) {
        case MemberBody.Defined(rhs) =>
          val rule = FrameworkCall.of(rhs)
          SpecAccess.Declared(AccessClassification.classify(using quotes)(rule, framework))
        case MemberBody.Abstract => SpecAccess.Declared(ActualAccess.Custom)
      }

    // Only provably empty hints trigger the no-persistence diagnostic.
    def isLiteralEmptyDrafts(term: Term): Boolean =
      FrameworkCall.of(term).exists { call =>
        if call.isOneOf(FrameworkTypes.ListApplyForms) then
          call.arguments.forall {
            case Repeated(Nil, _) => true
            case _ => false
          }
        else
          call
            .isOneOf(FrameworkTypes.NilForms) || call.isOneOf(FrameworkTypes.NotImplementedForms) ||
          call.isOneOf(FrameworkTypes.ListEmptyForms)
      }

    def decidesConflict(spec: Symbol): Boolean =
      spec.methodMember("whenDataChangedSinceSeen").exists { decision =>
        decision.owner.fullName != FrameworkMarker.CommandSpec.fullName &&
        !tasty.classes
          .find(_.definition.symbol == decision.owner)
          .flatMap(owner => member(owner.definition, decision.name))
          .exists {
            case MemberBody.Defined(rhs) => isNotImplemented(rhs)
            case MemberBody.Abstract => true
          }
      }

    def isNotImplemented(term: Term): Boolean =
      FrameworkCall.of(term).exists(_.isOneOf(FrameworkTypes.NotImplementedForms))

    def specsOf(specClass: AppDefinition[ClassDef]): List[Spec] =
      val symbol = specClass.definition.symbol
      if isHandler(symbol) then Nil
      else
        SpecShapes.flatMap(shape =>
          framework.baseType(symbol, shape.marker).collect {
            case AppliedType(_, arguments)
                if arguments.sizeIs > shape.resultTypeArgumentIndex.getOrElse(2) =>
              Spec(
                ref = AppDefinitions.refOf(symbol),
                kind = shape.kind,
                argumentRef = arguments(2).typeSymbol.name,
                resultType = shape.resultTypeArgumentIndex
                  .map(index =>
                    ActualResultType(
                      TypeRendering.render(using quotes)(arguments(index)),
                      TypeRendering.renderSource(using quotes)(arguments(index))
                    )
                  ),
                symbol = AppDefinitions.symbolKey(symbol),
                access = specAccess(specClass.definition),
                source = specClass.location,
                isOptimisticHintEmpty = shape.shouldInspectOptimisticHint &&
                  member(specClass.definition, "optimisticHint").exists {
                    case MemberBody.Defined(rhs) => isLiteralEmptyDrafts(rhs)
                    case MemberBody.Abstract => false
                  },
                isConflictUndecided =
                  shape.kind == OperationKind.Command && !decidesConflict(symbol)
              )
          }
        )

    // Link handler specs by symbol identity, never by spelling.
    def handlerOf(
        handlerClass: AppDefinition[ClassDef],
        registeredHandlerSymbols: Set[String],
        specRefBySymbol: Map[String, String]
    ): ActualHandler =
      val symbol = handlerClass.definition.symbol
      val operationRefs = handlerClass.definition.parents
        .collect { case parent: Term => parent }
        .flatMap(parent => FrameworkCall.of(parent).toList.flatMap(_.arguments))
        .flatMap(FrameworkCall.resultReference(_))
        .map(AppDefinitions.symbolKey(_))
        .flatMap(specRefBySymbol.get)
        .distinct
        .sorted
      ActualHandler(
        ref = AppDefinitions.refOf(symbol),
        symbol = AppDefinitions.symbolKey(symbol),
        operationRefs = operationRefs,
        source = handlerClass.location,
        registered = registeredHandlerSymbols(AppDefinitions.symbolKey(symbol)),
        isPure = framework.isClassDerivedFromAny(symbol, Set(FrameworkMarker.PureHandler))
      )

    def referencedSymbols(tree: Tree): List[String] =
      TreeSearch.collect(tree) {
        case reference @ (_: Ident | _: Select) if reference.symbol.exists =>
          List(AppDefinitions.symbolKey(reference.symbol))
        case _ => Nil
      }

    val appMainSource = tasty.appMain.map(_.location)
    val registeredSymbols = tasty.appMain.toList
      .flatMap(_.definition.body.collect {
        case value: ValOrDefDef if RegistrationMembers(value.name) => value.rhs.toList
      })
      .flatten
      .flatMap(referencedSymbols)
      .toSet

    // A later spec of the same name replaces an earlier one.
    val specs = tasty.classes.flatMap(specsOf).reverse.distinctBy(_.ref).sortBy(_.ref)
    val specRefBySymbol = specs.map(spec => spec.symbol -> spec.ref).toMap
    val handlers = tasty.classes
      .filter(handlerClass =>
        isHandler(handlerClass.definition.symbol) && AppDefinitions.isObject(
          handlerClass.definition.symbol
        )
      )
      .map(handlerOf(_, registeredSymbols, specRefBySymbol))
    val linkedHandlers = handlers.flatMap(handler =>
      handler.operationRefs match
        case operationRef :: Nil => Some(operationRef -> handler)
        case _ => None
    )
    val productsByRef = products.map(product => product.ref -> product).toMap
    val operations = specs.flatMap(spec =>
      productsByRef
        .get(spec.argumentRef)
        .map(argument =>
          ActualOperation(
            spec.ref,
            spec.kind,
            argument.fields,
            spec.resultType,
            spec.access,
            linkedHandlers.collectFirst { case (spec.ref, handler) => handler.source },
            spec.source,
            argument.source,
            isOptimisticHintEmpty = spec.isOptimisticHintEmpty,
            isConflictUndecided = spec.isConflictUndecided,
            argumentRef = Some(spec.argumentRef)
          )
        )
    )
    val registrations = operations.flatMap(operation =>
      linkedHandlers
        .collectFirst {
          case (operation.ref, handler) if registeredSymbols(handler.symbol) => handler
        }
        .flatMap(_ => appMainSource)
        .map(ActualRegistration(operation.ref, _))
    )
    OperationSurface(
      operations = operations,
      handlers = handlers.sortBy(handler => (handler.source.file, handler.source.line)),
      registrations = registrations.sortBy(_.ref)
    )
