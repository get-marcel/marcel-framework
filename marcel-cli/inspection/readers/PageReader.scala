package marcel.cli.inspection.readers

import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.tasty.*
import marcel.macros.RoutePatterns
import scala.quoted.Quotes

/** The Scala.js route table, static pages, page wiring and command handle builds. */
private[cli] final case class PageSurface(
    navigations: List[ActualNavigation],
    pageWirings: List[ActualPageWiring],
    builtCommandHandleRefs: List[String],
    staticPageRoutes: List[String]
)

private[cli] object PageSurface:
  val empty: PageSurface = PageSurface(Nil, Nil, Nil, Nil)

private[cli] object PageReader:

  private enum WiringFact:
    case CommandHandle(ref: String)
    case QueryHandle(ref: String)
    case AppType(ref: String)
    case MsgCase(offset: Int, name: String)

  private val HandleFactByBuilderForm: Map[String, String => WiringFact] =
    FrameworkTypes.QueryBuilderForms.map(_ -> WiringFact.QueryHandle.apply).toMap ++
      FrameworkTypes.CommandHandleBuilderForms.map(_ -> WiringFact.CommandHandle.apply).toMap

  private val HandleFactByMarker: Map[FrameworkMarker, String => WiringFact] = Map(
    FrameworkMarker.ActionHandle -> WiringFact.CommandHandle.apply,
    FrameworkMarker.CommandFormHandle -> WiringFact.CommandHandle.apply,
    FrameworkMarker.QueryHandle -> WiringFact.QueryHandle.apply
  )

  def read(using quotes: Quotes)(tasty: WorkspaceTasty[quotes.type]): PageSurface =
    import quotes.reflect.*

    val framework = tasty.framework

    /** Builder extensions take the app spec as their first argument. */
    def builderReceiver(call: FrameworkCall[quotes.type]): Option[String] =
      call.arguments.headOption
        .flatMap(FrameworkCall.reference(_))
        .filter(AppDefinitions.isAppOwned(_))
        .map(AppDefinitions.refOf(_))

    def builtHandle(apply: Apply): Option[WiringFact] =
      FrameworkCall
        .of(apply)
        .flatMap(call =>
          call.formIn(HandleFactByBuilderForm).flatMap(fact => builderReceiver(call).map(fact))
        )

    def watchReceiver(apply: Apply): Option[Term] =
      FrameworkCall
        .of(apply)
        .filter(call => FrameworkTypes.LiveQueryWatchForms(call.callee.fullName))
        .flatMap(_.arguments.headOption)

    def specObject(term: Term): Option[String] =
      Some(term.tpe.widen.dealias.typeSymbol)
        .filter(spec => AppDefinitions.isObject(spec) && AppDefinitions.isAppOwned(spec))
        .map(AppDefinitions.refOf(_))

    def appTypeName(repr: TypeRepr): Option[String] =
      val symbol = repr.dealias.typeSymbol
      Option.when(symbol.exists && !symbol.isTypeParam && AppDefinitions.isAppOwned(symbol))(
        AppDefinitions.refOf(symbol)
      )

    def handleFact(handle: Symbol): Option[String => WiringFact] =
      HandleFactByMarker.collectFirst {
        case (marker, fact) if framework.isAnyMarkerClass(handle, Set(marker)) => fact
      }

    /** Skip schema-wide types that credit every entity to every page. */
    def isSchemaWide(constructor: Symbol): Boolean =
      framework.isAnyMarkerClass(
        constructor,
        Set(FrameworkMarker.TypedDb)
      ) || framework.isNamedTuple(constructor)

    def appliedFacts(constructor: Symbol, arguments: List[TypeRepr]): List[WiringFact] =
      handleFact(constructor).filter(_ => arguments.sizeIs >= 3) match
        case Some(fact) =>
          appTypeName(arguments(2)).map(fact).toList ++ arguments.drop(2).flatMap(typeFacts)
        case None if isSchemaWide(constructor) => Nil
        case None => arguments.flatMap(typeFacts)

    def typeFacts(repr: TypeRepr): List[WiringFact] =
      val resolved = repr.dealias
      val own = appTypeName(resolved).map(WiringFact.AppType(_)).toList
      val nested = resolved match
        case AppliedType(constructor, arguments) => appliedFacts(constructor.typeSymbol, arguments)
        case AndType(left, right) => typeFacts(left) ++ typeFacts(right)
        case OrType(left, right) => typeFacts(left) ++ typeFacts(right)
        case AnnotatedType(underlying, _) => typeFacts(underlying)
        case ByNameType(underlying) => typeFacts(underlying)
        case _ => Nil
      own ++ nested

    def msgCase(symbol: Symbol): Option[WiringFact] =
      Option.when(
        AppDefinitions.isEnumCase(symbol) &&
          AppDefinitions.refOf(symbol.owner) == "Msg"
      )(
        WiringFact.MsgCase(
          symbol.pos.map(_.start).getOrElse(Int.MaxValue),
          AppDefinitions.refOf(symbol)
        )
      )

    def wiringFacts(tree: Tree): List[WiringFact] =
      tree match
        case term: Term =>
          val builtHandleFacts = term match
            case apply: Apply => builtHandle(apply).toList
            case _ => Nil
          typeFacts(term.tpe.widen) ++ builtHandleFacts
        case value: ValDef => typeFacts(value.tpt.tpe) ++ msgCase(value.symbol)
        case method: DefDef => typeFacts(method.returnTpt.tpe)
        case definition: ClassDef => msgCase(definition.symbol).toList
        case _ => Nil

    val appValueInitializers: Map[Symbol, Term] =
      tasty.members.flatMap {
        case AppDefinition(value: ValDef, _, _) if !value.symbol.flags.is(Flags.Mutable) =>
          value.rhs.map(initializer => value.symbol -> FrameworkCall.value(initializer))
        case _ => None
      }.toMap

    def isMessageType(repr: TypeRepr): Boolean =
      val symbol = repr.widen.dealias.typeSymbol
      AppDefinitions.isAppOwned(symbol) &&
      (AppDefinitions.refOf(symbol) == "Msg" || AppDefinitions.refOf(symbol.owner) == "Msg")

    // Assumes a lambda that returns no Msg runs while view runs.
    def runsWithEnclosingCode(node: Tree): Boolean = node match
      case definition: DefDef =>
        definition.symbol.isAnonymousFunction && !isMessageType(definition.returnTpt.tpe)
      case _ => true

    def nodesViewRuns(pageObject: ClassDef): List[Tree] =
      val views = pageObject.body.collect { case view: DefDef if view.name == "view" => view }
      tasty.methods.reachableNodes(views)(runsWithEnclosingCode)

    def watchedSpecs(viewNodes: List[Tree]): List[String] =
      val viewCalls = viewNodes.collect { case term: Term => term }.flatMap(tasty.methods.resolve)
      val viewArguments = viewCalls.flatMap(_.argumentsByParameter).groupMap(_._1)(_._2)
      def heldValues(reference: Ref): List[Term] =
        if reference.symbol.flags.is(Flags.Param) then
          viewArguments.getOrElse(reference.symbol, Nil)
        else appValueInitializers.get(reference.symbol).toList
      def specsOf(term: Term, followed: Set[Symbol]): List[String] =
        specObject(term) match
          case Some(spec) => List(spec)
          case None =>
            term match
              case reference: Ref if !followed(reference.symbol) =>
                heldValues(reference).flatMap(specsOf(_, followed + reference.symbol))
              case _ => Nil
      viewNodes
        .collect { case apply: Apply => watchReceiver(apply) }
        .flatten
        .flatMap(specsOf(_, Set.empty))

    def wiringOf(pageObject: AppDefinition[ClassDef]): ActualPageWiring =
      val facts = TreeSearch.collect(pageObject.definition)(wiringFacts)
      ActualPageWiring(
        ref = AppDefinitions.refOf(pageObject.definition.symbol),
        commandHandleRefs =
          facts.collect { case WiringFact.CommandHandle(ref) => ref }.distinct.sorted,
        queryHandleRefs = facts.collect { case WiringFact.QueryHandle(ref) => ref }.distinct.sorted,
        watchedLiveQueryRefs = watchedSpecs(nodesViewRuns(pageObject.definition)).distinct.sorted,
        referencedAppTypeRefs =
          facts.collect { case WiringFact.AppType(ref) => ref }.distinct.sorted,
        msgCases = facts
          .collect { case WiringFact.MsgCase(offset, name) => offset -> name }
          .sortBy(_._1)
          .map(_._2)
          .distinct,
        source = pageObject.location
      )

    def isPageObject(appClass: AppDefinition[ClassDef]): Boolean =
      val symbol = appClass.definition.symbol
      AppDefinitions.isObject(symbol) && symbol.owner.flags.is(Flags.Package) &&
      NavigationReader.PageObjectName.matches(AppDefinitions.refOf(symbol))

    // Collect routes from the table, not unreferenced builder values.
    val navigations = tasty.applications
      .flatMap(application =>
        NavigationReader
          .read(using quotes)(application.apply, tasty.sources.location(_), tasty.framework)
      )
      .map((offset, navigation) => (navigation.source.file, offset, navigation))
      .distinct
      .sortBy((file, offset, _) => (file, offset))
      .map(_._3)

    val staticPageRoutes = tasty.applications
      .flatMap(application => FrameworkCall.of(application.apply))
      .filter(_.isOneOf(FrameworkTypes.PublicPagesForms))
      .flatMap(_.literalElements.toList.flatten)
      .flatMap(FrameworkCall.of(_))
      .filter(_.isOneOf(FrameworkTypes.StaticPageForms))
      .flatMap(_.arguments.headOption)
      .flatMap(RoutePatterns.segmentsOf)
      .map(RoutePatterns.show)
      .distinct

    PageSurface(
      navigations = navigations,
      pageWirings = tasty.classes
        .filter(isPageObject)
        .map(wiringOf)
        .distinctBy(wiring => (wiring.ref, wiring.source))
        .sortBy(_.ref),
      builtCommandHandleRefs = tasty.applications
        .flatMap(application => builtHandle(application.apply))
        .collect { case WiringFact.CommandHandle(ref) => ref }
        .distinct
        .sorted,
      staticPageRoutes = staticPageRoutes
    )
