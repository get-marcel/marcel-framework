package marcel.cli.inspection.rules

import marcel.cli.inspection.tasty.*
import marcel.cli.report.*
import scala.quoted.Quotes

object FrontendBoundaryRule:

  private[cli] final class Collector(sources: WorkspaceSources)
      extends TastyPass[List[Diagnostic]](sources, Nil):

    protected def read(using quotes: Quotes)(tasty: WorkspaceTasty[quotes.type]): List[Diagnostic] =
      import quotes.reflect.*

      def locationOf(tree: Tree): Option[SourceLocation] = tasty.sources.spannedLocation(tree.pos)

      def declaringSourceOf(symbol: Symbol): Option[String] =
        symbol.pos.flatMap(position => tasty.sources.file(position))

      def displayName(symbol: Symbol): String = FrontendBoundary.normalize(symbol.fullName)

      def diagnostic(
          location: SourceLocation,
          violation: FrontendBoundaryViolation,
          message: String
      ): Diagnostic =
        Diagnostic(
          violation.code,
          location.file,
          message,
          hint = Some(violation.hint),
          source = Some(location)
        )

      def findingsIn(
          within: FrontendSource,
          tree: Tree,
          violation: FrontendBoundaryViolation,
          message: String
      ): List[Diagnostic] =
        locationOf(tree)
          .filter(location => FrontendBoundary.classify(location.file) == within)
          .map(diagnostic(_, violation, message))
          .toList

      def isHatchObjectClass(symbol: Symbol): Boolean =
        symbol.exists && symbol.isClassDef &&
          tasty.framework.isClassDerivedFromAny(symbol, FrameworkMarker.hatchBases)

      def hasAnyFlag(symbol: Symbol, flags: List[Flags]): Boolean = flags.exists(symbol.flags.is)

      def isDataShape(symbol: Symbol): Boolean =
        symbol.exists && symbol.isClassDef &&
          hasAnyFlag(symbol, List(Flags.Enum, Flags.Case, Flags.Sealed))

      def isDataCompanionClass(symbol: Symbol): Boolean =
        symbol.exists && symbol.isClassDef && symbol.flags.is(Flags.Module) &&
          isDataShape(symbol.companionClass)

      def isDataOwner(symbol: Symbol): Boolean =
        isDataShape(symbol) || isDataCompanionClass(symbol)

      def browserAccess(within: FrontendSource, subject: String)(
          tree: Tree,
          symbol: Symbol
      ): List[Diagnostic] =
        if symbol.exists && FrontendBoundary.isForbiddenSymbol(symbol.fullName) then
          findingsIn(
            within,
            tree,
            FrontendBoundaryViolation.BrowserAccessInPage,
            s"$subject references ${displayName(symbol)}"
          )
        else Nil

      def isDeclaredInHatchModule(symbol: Symbol): Boolean =
        symbol.exists &&
          declaringSourceOf(symbol)
            .exists(file => FrontendBoundary.classify(file) == FrontendSource.EscapeHatch)

      def declarationOfObjectTerm(symbol: Symbol): Symbol =
        if symbol.exists && symbol.flags.is(Flags.Module) && !symbol.isClassDef then
          symbol.moduleClass
        else symbol

      def isPageVisibleHatchData(symbol: Symbol): Boolean =
        val declaration = declarationOfObjectTerm(symbol)
        isDataOwner(declaration) &&
        !hasAnyFlag(declaration, List(Flags.Private, Flags.Protected)) &&
        declaration.owner.exists && (declaration.owner.isPackageDef ||
          declaration.owner.flags.is(Flags.Package) || isPageVisibleHatchData(declaration.owner))

      def isHatchObjectItself(symbol: Symbol): Boolean =
        symbol.flags.is(Flags.Module) && isHatchObjectClass(symbol.moduleClass)

      def isAllowedHatchReference(symbol: Symbol): Boolean =
        isHatchObjectItself(symbol) || isPageVisibleHatchData(symbol) ||
          isPageVisibleHatchData(symbol.owner)

      def hatchReference(tree: Tree, symbol: Symbol): List[Diagnostic] =
        if isDeclaredInHatchModule(symbol) && !isAllowedHatchReference(symbol) then
          findingsIn(
            FrontendSource.Page,
            tree,
            FrontendBoundaryViolation.HatchLeak,
            s"page code names ${displayName(symbol)} from a hatch module"
          )
        else Nil

      def isAppAddedPublicMember(symbol: Symbol): Boolean =
        !hasAnyFlag(
          symbol,
          List(Flags.Private, Flags.Protected, Flags.Synthetic, Flags.Artifact)
        ) &&
          symbol.name != "<init>"

      def isAppAddedPublicHatchObjectMember(symbol: Symbol): Boolean =
        isAppAddedPublicMember(symbol) && !symbol.flags.is(Flags.Given)

      def publicMembers(hatchObject: ClassDef): List[Diagnostic] =
        hatchObject.body.flatMap {
          case member @ (_: DefDef | _: ValDef | _: TypeDef | _: ClassDef)
              if isAppAddedPublicHatchObjectMember(member.symbol) =>
            locationOf(member).map(location =>
              diagnostic(
                location,
                FrontendBoundaryViolation.PublicHatchMember,
                s"${displayName(hatchObject.symbol)} adds public member ${member.symbol.name}"
              )
            )
          case _ => None
        }

      def isPackagePath(tree: Tree): Boolean =
        tree.symbol.exists && (tree.symbol.isPackageDef || tree.symbol.flags.is(Flags.Package))

      def boundaryFindings(within: FrontendSource, subject: String, tree: Tree): List[Diagnostic] =
        def referenced(node: Tree): List[Diagnostic] =
          browserAccess(within, subject)(node, node.symbol) ++ hatchReference(node, node.symbol)
        TreeSearch.collectPruned(tree) {
          case _: Inferred | _: Import | _: Ident | _: TypeIdent => false
          case selection: Select => !isPackagePath(selection.qualifier)
          case selection: TypeSelect => !isPackagePath(selection.qualifier)
          case _ => true
        } {
          case importTree: Import =>
            browserAccess(within, subject)(importTree, importTree.expr.symbol)
          case name @ (_: Ident | _: TypeIdent | _: Select | _: TypeSelect) => referenced(name)
          case _ => Nil
        }

      def builderSpelling(builder: Symbol, nameForm: AttributeNameForm): String =
        val owner = builder.owner.name.stripSuffix("$")
        nameForm match
          case AttributeNameForm.ByName if builder.isClassConstructor || builder.name == "apply" =>
            s"$owner(\"href\", ...)"
          case AttributeNameForm.ByName => s"${builder.name}(\"href\", ...)"
          case AttributeNameForm.ByPairs => s"${builder.name}(\"href\" -> ...)"
          case AttributeNameForm.BySpec => s"$owner.fromString(\"href=...\")"

      def pairName(pair: Term): Option[Term] =
        FrameworkCall.of(pair).flatMap { pairCall =>
          FrontendBoundary.pairFormOf(pairCall.callee.fullName).flatMap {
            case PairForm.Arrow => pairCall.receiverCall.flatMap(_.arguments.headOption)
            case PairForm.Tuple => pairCall.arguments.headOption
          }
        }

      def pairNamesHref(argument: Term): Boolean =
        TreeSearch.hasMatch(argument) {
          case pair: Term =>
            pairName(pair)
              .flatMap(FrameworkCall.stringConstant(_))
              .exists(FrontendBoundary.isHrefName)
          case _ => false
        }

      def namesHref(call: FrameworkCall[quotes.type], nameForm: AttributeNameForm): Boolean =
        nameForm match
          case AttributeNameForm.ByName =>
            call
              .argument(call.method.parameter("name"))
              .toOption
              .flatMap(FrameworkCall.stringConstant(_))
              .exists(FrontendBoundary.isHrefName)
          case AttributeNameForm.ByPairs => call.arguments.exists(pairNamesHref)
          case AttributeNameForm.BySpec =>
            call.arguments.headOption
              .flatMap(FrameworkCall.stringConstant(_))
              .exists(FrontendBoundary.isHrefSpec)

      def hrefSpellingOfBuilder(term: Term): Option[String] =
        FrameworkCall.of(term).flatMap { call =>
          FrontendBoundary
            .attributeNameFormOf(call.callee.fullName)
            .filter(namesHref(call, _))
            .map(builderSpelling(call.callee, _))
        }

      def stringUrlFindings(within: FrontendSource, subject: String, tree: Tree): List[Diagnostic] =
        def stringUrl(site: Tree, use: String): List[Diagnostic] =
          findingsIn(within, site, FrontendBoundaryViolation.StringUrlInPage, s"$subject $use")
        def stringHref(site: Tree, spelling: String): List[Diagnostic] =
          stringUrl(site, s"sets a link URL as a string with $spelling")
        TreeSearch.collect(tree) {
          case reference @ (_: Ident | _: Select)
              if reference.symbol.exists &&
                FrontendBoundary.isHrefAttribute(reference.symbol.fullName) =>
            stringHref(reference, "Tyrian's href attribute")
          case reference @ (_: Ident | _: Select)
              if reference.symbol.exists &&
                FrontendBoundary.isStringNavigation(reference.symbol.fullName) =>
            stringUrl(reference, s"navigates to a string URL with Nav.${reference.symbol.name}")
          case application: Apply =>
            hrefSpellingOfBuilder(application).toList.flatMap(stringHref(application, _))
          case lifted @ Block(_, _: Apply) =>
            hrefSpellingOfBuilder(lifted).toList.flatMap(stringHref(lifted, _))
          case _ => Nil
        }

      def pageVisibleDataFindings(dataShape: ClassDef): List[Diagnostic] =
        dataShape.body.flatMap {
          case member @ (_: DefDef | _: ValDef) if isAppAddedPublicMember(member.symbol) =>
            val subject =
              s"${displayName(dataShape.symbol)}.${member.symbol.name}, which page code can name,"
            boundaryFindings(FrontendSource.EscapeHatch, subject, member) ++
              stringUrlFindings(FrontendSource.EscapeHatch, subject, member)
          case _ => Nil
        }

      def hatchFindings(tree: Tree): List[Diagnostic] =
        def isHatchFindingOwner(node: Tree): Boolean = node match
          case definition: ClassDef =>
            isHatchObjectClass(definition.symbol) || isPageVisibleHatchData(definition.symbol)
          case _ => false
        TreeSearch.collectPruned(tree)(!isHatchFindingOwner(_)) {
          case hatchObject: ClassDef if isHatchObjectClass(hatchObject.symbol) =>
            publicMembers(hatchObject)
          case dataShape: ClassDef if isPageVisibleHatchData(dataShape.symbol) =>
            pageVisibleDataFindings(dataShape)
          case _ => Nil
        }

      Diagnostic.firstPerSite(tasty.trees.flatMap { tree =>
        locationOf(tree).toList.flatMap { location =>
          FrontendBoundary.classify(location.file) match
            case FrontendSource.Page =>
              boundaryFindings(FrontendSource.Page, "page code", tree) ++
                stringUrlFindings(FrontendSource.Page, "page code", tree)
            case FrontendSource.EscapeHatch => hatchFindings(tree)
            case FrontendSource.Outside => Nil
        }
      })
