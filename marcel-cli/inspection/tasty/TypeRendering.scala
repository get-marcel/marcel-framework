package marcel.cli.inspection.tasty

import scala.quoted.Quotes

import marcel.cli.contract.model.QualifiedFrameworkType

/** Owners whose types use the contract's simple-name dialect. */
private[cli] val DialectOwners: List[String] =
  List("scala.", "java.lang.", "java.time.", "io.circe.", "marcel.", "app.")

/** Shared canonical type rendering for contract checks and API cards. */
object TypeRendering:

  // complexity-allow: an exhaustive match pairs each case with its type.
  /** App namesakes of these types must never satisfy a contract. */
  private def qualifiedFrameworkTypes(using
      quotes: Quotes
  ): Map[quotes.reflect.Symbol, QualifiedFrameworkType] =
    import quotes.reflect.*
    QualifiedFrameworkType.values.toList
      .map: frameworkType =>
        val repr = frameworkType match
          case QualifiedFrameworkType.HexColor => TypeRepr.of[marcel.values.HexColor]
          case QualifiedFrameworkType.YearWeek => TypeRepr.of[marcel.values.YearWeek]
          case QualifiedFrameworkType.PositiveDuration =>
            TypeRepr.of[marcel.values.PositiveDuration]
          case QualifiedFrameworkType.NonNegativeDuration =>
            TypeRepr.of[marcel.values.NonNegativeDuration]
          case QualifiedFrameworkType.DateTimeInterval =>
            TypeRepr.of[marcel.values.DateTimeInterval]
          case QualifiedFrameworkType.InclusiveDateInterval =>
            TypeRepr.of[marcel.values.DateInterval.Inclusive]
          case QualifiedFrameworkType.ExclusiveDateInterval =>
            TypeRepr.of[marcel.values.DateInterval.Exclusive]
          case QualifiedFrameworkType.InclusiveMonthInterval =>
            TypeRepr.of[marcel.values.MonthInterval.Inclusive]
          case QualifiedFrameworkType.ExclusiveMonthInterval =>
            TypeRepr.of[marcel.values.MonthInterval.Exclusive]
          case QualifiedFrameworkType.TimeOfDayInterval =>
            TypeRepr.of[marcel.values.TimeOfDayInterval]
          case QualifiedFrameworkType.StoredFileRef => TypeRepr.of[marcel.entity.StoredFileRef]
          case QualifiedFrameworkType.FileContent => TypeRepr.of[marcel.forms.FileContent]
          case QualifiedFrameworkType.Patch => TypeRepr.of[marcel.entity.Patch[?]]
        repr.typeSymbol -> frameworkType
      .toMap

  /** Render structurally, preserving opaque and foreign type identities. */
  def render(using quotes: Quotes)(repr: quotes.reflect.TypeRepr): String =
    val frameworkTypes = qualifiedFrameworkTypes
    renderWith(repr) { symbol =>
      frameworkTypes.get(symbol) match
        case Some(frameworkType) => frameworkType.contractName
        case None if symbol.isTypeParam || DialectOwners.exists(symbol.fullName.startsWith) =>
          AppDefinitions.refOf(symbol)
        case None => symbol.fullName
    }

  /** The type as a scaffolded handler annotation spells it without imports: names outside `app` and
    * the default scope are fully qualified, e.g. `List[marcel.core.RefTo[Ticket]]`. App-owned types
    * keep their simple name, so a nested one such as `Options.Result` stays an unqualified
    * `Result`.
    */
  def renderSource(using quotes: Quotes)(repr: quotes.reflect.TypeRepr): String =
    renderSourceWith(repr)(AppDefinitions.refOf)

  /** As [[renderSource]], but a nested app-owned type keeps its owners: `Options.Result`. */
  def renderAppSource(using quotes: Quotes)(repr: quotes.reflect.TypeRepr): String =
    import quotes.reflect.*
    def appPath(symbol: Symbol): String =
      val owner = symbol.owner
      val name = AppDefinitions.refOf(symbol)
      val enclosingPackage =
        if owner.name.stripSuffix("$").endsWith("$package") then owner.owner else owner
      if !enclosingPackage.isPackageDef then s"${appPath(owner)}.$name"
      else if enclosingPackage.fullName == "app" then name
      else s"${enclosingPackage.fullName}.$name"
    renderSourceWith(repr)(appPath)

  private def renderSourceWith(using
      quotes: Quotes
  )(repr: quotes.reflect.TypeRepr)(
      appName: quotes.reflect.Symbol => String
  ): String =
    import quotes.reflect.*
    val frameworkTypes = qualifiedFrameworkTypes
    val defaultAliasOwners =
      List("scala.package", "scala.Predef").map(Symbol.requiredModule(_).moduleClass)

    def isInScopeByDefault(symbol: Symbol): Boolean =
      Set("scala", "java.lang").contains(symbol.owner.fullName) ||
        defaultAliasOwners.exists { owner =>
          val alias = owner.typeMember(symbol.name)
          alias.exists && alias.typeRef.dealias.typeSymbol == symbol
        }

    def sourcePath(symbol: Symbol): String =
      val owner = symbol.owner
      val prefix =
        if owner.isPackageDef then owner.fullName
        else if owner.name.stripSuffix("$").endsWith("$package") then owner.owner.fullName
        else sourcePath(owner)
      s"$prefix.${AppDefinitions.refOf(symbol)}"

    renderWith(repr) { symbol =>
      frameworkTypes.get(symbol) match
        case Some(frameworkType) => frameworkType.sourceName
        case None if symbol.isTypeParam || isInScopeByDefault(symbol) =>
          AppDefinitions.refOf(symbol)
        case None if AppDefinitions.isAppOwned(symbol) => appName(symbol)
        case None => sourcePath(symbol)
    }

  private def renderWith(using
      quotes: Quotes
  )(repr: quotes.reflect.TypeRepr)(
      name: quotes.reflect.Symbol => String
  ): String =
    import quotes.reflect.*

    def named(value: TypeRepr): String =
      val symbol = value.typeSymbol
      if symbol == Symbol.noSymbol then value.show else name(symbol)

    // Opaque names tell apart contract types that share a representation.
    def resolve(value: TypeRepr): TypeRepr =
      val symbol = value.typeSymbol
      if symbol != Symbol.noSymbol && symbol.flags.is(Flags.Opaque) then value
      else value.dealias

    def spell(value: TypeRepr): String =
      def andOperand(operand: TypeRepr): String = resolve(operand) match
        case _: OrType => s"(${spell(operand)})"
        case _ => spell(operand)
      resolve(value) match
        case ConstantType(StringConstant(text)) => "\"" + text + "\""
        case ConstantType(constant) => constant.value.toString
        case AppliedType(constructor, arguments) =>
          s"${named(constructor)}[${arguments.map(spell).mkString(",")}]"
        case AndType(left, right) => s"${andOperand(left)}&${andOperand(right)}"
        case OrType(left, right) => s"${spell(left)}|${spell(right)}"
        case AnnotatedType(underlying, _) => spell(underlying)
        case ByNameType(underlying) => spell(underlying)
        case other => named(other)

    spell(repr)
