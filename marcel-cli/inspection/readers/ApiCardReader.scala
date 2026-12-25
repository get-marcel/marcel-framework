package marcel.cli.inspection.readers

import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.tasty.*
import marcel.cli.report.*
import scala.quoted.Quotes

final case class ExtractedEffect(
    ref: String,
    fields: List[ActualField],
    delivery: EffectDeliveryDeclaration,
    source: SourceLocation
)

final case class ExtractedErrorCode(
    code: String,
    variant: OperationErrorVariant,
    owner: Option[String],
    source: SourceLocation
)

// Card-only facts stay out of the serialized contract snapshot.
final case class ApiCardFacts(
    effects: List[ExtractedEffect] = Nil,
    errorCodes: List[ExtractedErrorCode] = Nil,
    specNameDeclarations: List[SpecNameDeclaration] = Nil
)

object ApiCardReader:

  // Bound malformed TASTy owner chains.
  private val MaxOwnerDepth = 64

  private val SpecMarkers: Set[FrameworkMarker] =
    Set(FrameworkMarker.CommandSpec, FrameworkMarker.QuerySpec, FrameworkMarker.LiveQuerySpec)

  private[cli] final class Collector(sources: WorkspaceSources)
      extends TastyPass[ApiCardFacts](sources, ApiCardFacts()):

    protected def read(using quotes: Quotes)(tasty: WorkspaceTasty[quotes.type]): ApiCardFacts =
      import quotes.reflect.*

      def specNameLiteral(term: Term): Option[String] =
        FrameworkCall
          .stringConstant(term)
          .orElse(
            FrameworkCall
              .of(term)
              .filter(_.isOneOf(FrameworkTypes.SpecNameApplyForms))
              .flatMap(_.arguments.headOption)
              .flatMap(FrameworkCall.stringConstant(_))
          )

      // Attribute to the lexical app owner, not the called framework method.
      def enclosingAppDeclaration(from: Symbol): Option[String] =
        Iterator
          .iterate(from)(symbol => if symbol.exists then symbol.owner else symbol)
          .take(MaxOwnerDepth)
          .takeWhile(_.exists)
          .find(symbol => symbol.isClassDef && AppDefinitions.isAppOwned(symbol))
          .map(AppDefinitions.refOf(_))

      // Locate `code` by parameter name because OperationError has overloads.
      def errorCode(apply: Apply, owner: Symbol): Option[ExtractedErrorCode] =
        for
          call <- FrameworkCall.of(apply)
          variant <- FrameworkTypes.OperationErrorVariantForms.get(call.callee.owner.fullName)
          parameter <- FrameworkTypes
            .operationErrorCodeParameters(variant)
            .find(_.method == call.method)
          argument <- call.argument(parameter).toOption
          code <- FrameworkCall.stringConstant(argument)
          location <- tasty.sources.location(apply.pos)
        yield ExtractedErrorCode(code, variant, enclosingAppDeclaration(owner), location)

      // Classify the delivery mode by resolved symbol, not by its spelling.
      def readDelivery(tree: Term): EffectDeliveryDeclaration =
        FrameworkCall.resultOf(tree).fold(EffectDeliveryDeclaration.Undeclared) { call =>
          def mode(parameter: FrameworkParameter): Option[EffectDelivery] =
            call.enumCase(parameter, FrameworkTypes.EffectDeliveryModeForms).toOption
          val declared =
            if call.method == FrameworkTypes.EffectCapturedDeliveryMode.method then
              mode(FrameworkTypes.EffectCapturedDeliveryMode)
                .map(EffectDeliveryDeclaration.Captured(_))
            else if call.method == FrameworkTypes.EffectMaterializedDeliveryMode.method then
              mode(FrameworkTypes.EffectMaterializedDeliveryMode)
                .map(EffectDeliveryDeclaration.Materialized(_))
            else None
          declared.getOrElse(EffectDeliveryDeclaration.Undeclared)
        }

      // TASTy keeps these inline constructor calls before expansion.
      def delivery(definition: ValOrDefDef): Option[(String, EffectDeliveryDeclaration)] =
        definition.tpt.tpe.dealias match
          case AppliedType(constructor, argument :: Nil)
              if tasty.framework.isTypeOfAnyMarker(
                constructor,
                Set(FrameworkMarker.EffectRequestedMeta)
              ) &&
                AppDefinitions.isAppOwned(argument.dealias.typeSymbol) =>
            Some(
              AppDefinitions.refOf(argument.dealias.typeSymbol) ->
                definition.rhs.map(readDelivery).getOrElse(EffectDeliveryDeclaration.Undeclared)
            )
          case _ => None

      // Any override suppresses the framework's derived wire name.
      def specName(definition: ClassDef): Option[SpecNameDeclaration] =
        val symbol = definition.symbol
        val ref = AppDefinitions.refOf(definition.symbol)
        val isSpec = tasty.framework.isClassDerivedFromAny(symbol, SpecMarkers)
        val isHandler =
          tasty.framework.isClassDerivedFromAny(symbol, FrameworkMarker.operationHandlers)
        if !isSpec || isHandler then None
        else
          definition.body
            .collectFirst {
              case value: ValDef if value.name == "name" => value.rhs
              case method: DefDef if method.name == "name" => method.rhs
            }
            .map(nameBody =>
              nameBody
                .flatMap(specNameLiteral)
                .map(SpecNameDeclaration.Literal(ref, _))
                .getOrElse(SpecNameDeclaration.Uninspectable(ref))
            )

      val deliveries = tasty.members.flatMap(member => delivery(member.definition)).toMap
      val effects = tasty.classes
        .filter(found =>
          !AppDefinitions.isObject(found.definition.symbol) &&
            tasty.framework
              .isClassDerivedFromAny(found.definition.symbol, Set(FrameworkMarker.EffectRequested))
        )
        .map { found =>
          val ref = AppDefinitions.refOf(found.definition.symbol)
          ExtractedEffect(
            ref,
            AppDefinitions.fieldsOf(found.definition),
            deliveries.getOrElse(ref, EffectDeliveryDeclaration.Undeclared),
            found.location
          )
        }
      ApiCardFacts(
        effects = effects
          .distinctBy(effect => (effect.ref, effect.source.file, effect.source.line))
          .sortBy(_.ref),
        // A repeated source position is one declaration.
        errorCodes = tasty.applications
          .flatMap(application => errorCode(application.apply, application.owner))
          .distinctBy(entry => (entry.code, entry.source.file, entry.source.line))
          .sortBy(entry => (entry.code, entry.source.file, entry.source.line)),
        specNameDeclarations =
          tasty.classes.flatMap(found => specName(found.definition)).distinct.sortBy(_.specRef)
      )
