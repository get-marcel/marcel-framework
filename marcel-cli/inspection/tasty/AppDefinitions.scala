package marcel.cli.inspection.tasty

import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import scala.quoted.Quotes

/** A definition the app declares, with where its source puts it. */
private[cli] final case class AppDefinition[+D](
    definition: D,
    location: SourceLocation,
    root: SourceRoot
)

private[cli] object AppDefinitions:

  /** Every app source declares `package app`. */
  def isAppOwned(using quotes: Quotes)(symbol: quotes.reflect.Symbol): Boolean =
    symbol.exists && symbol.fullName.startsWith("app.")

  def isAppMain(using quotes: Quotes)(symbol: quotes.reflect.Symbol): Boolean =
    import quotes.reflect.*
    symbol.exists && symbol.flags.is(Flags.Module) && symbolKey(symbol) == "app.AppMain"

  def isAppMainMember(using quotes: Quotes)(symbol: quotes.reflect.Symbol): Boolean =
    isAppMain(symbol.owner)

  def isObject(using quotes: Quotes)(symbol: quotes.reflect.Symbol): Boolean =
    import quotes.reflect.*
    symbol.isClassDef && symbol.flags.is(Flags.Module)

  def isEnumCase(using quotes: Quotes)(symbol: quotes.reflect.Symbol): Boolean =
    import quotes.reflect.*
    symbol.exists && symbol.flags.is(Flags.Enum) && symbol.flags.is(Flags.Case)

  /** A class's constructor value parameters, in declaration order. */
  def constructorParams(using
      quotes: Quotes
  )(definition: quotes.reflect.ClassDef): List[quotes.reflect.ValDef] =
    import quotes.reflect.*
    definition.constructor.paramss.flatMap(_.params).collect { case value: ValDef => value }

  /** A class's constructor fields, each with its canonical and source type spellings. */
  def fieldsOf(using quotes: Quotes)(definition: quotes.reflect.ClassDef): List[ActualField] =
    import quotes.reflect.*
    constructorParams(definition).map { value =>
      val fieldType = value.tpt.tpe
      ActualField(
        value.name,
        TypeRendering.render(using quotes)(fieldType),
        TypeRendering.renderAppSource(using quotes)(fieldType),
        fieldType.dealias match
          case AppliedType(constructor, List(shape))
              if constructor.typeSymbol == TypeRepr.of[marcel.entity.Patch[?]].typeSymbol =>
            Some(patchShapeOf(shape.typeSymbol))
          case _ => None
      )
    }

  /** A class's patch facts; `entity` is `E` when it extends `PatchShape[E]`. */
  def patchShapeOf(using quotes: Quotes)(shape: quotes.reflect.Symbol): ActualPatchShape =
    import quotes.reflect.*
    val entity = shape.typeRef.baseType(TypeRepr.of[marcel.entity.PatchShape[?]].typeSymbol) match
      case AppliedType(_, List(entityType)) => Some(refOf(entityType.typeSymbol))
      case _ => None
    ActualPatchShape(refOf(shape), entity, shape.caseFields.map(_.name))

  /** A symbol's full name, a module's without its final `$`. */
  def symbolKey(using quotes: Quotes)(symbol: quotes.reflect.Symbol): String =
    symbol.fullName.stripSuffix("$")

  /** A declaration's name as app code spells it, a module's without `$`. */
  def refOf(using quotes: Quotes)(symbol: quotes.reflect.Symbol): String =
    symbol.name.stripSuffix("$")

  /** Every app-owned definition with a workspace source, in traversal order. */
  def read(using
      quotes: Quotes
  )(
      trees: List[quotes.reflect.Tree],
      sources: WorkspaceSources
  ): List[AppDefinition[quotes.reflect.Definition]] =
    import quotes.reflect.*
    trees.flatMap(tree =>
      TreeSearch.collect(tree) {
        case definition: Definition if isAppOwned(definition.symbol) =>
          definition.symbol.pos
            .flatMap(sources.location(_))
            .flatMap(location =>
              SourceRoot.values
                .find(_.contains(location))
                .map(AppDefinition(definition, location, _))
            )
            .toList
        case _ => Nil
      }
    )
