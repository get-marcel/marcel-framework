package marcel.i18n

import marcel.core.EnumName

import scala.quoted.*

/** The compile-time half of the copy manifest.
  *
  * Everything here is a LOCAL check over the expression it is expanded on: a literal, a placeholder
  * name, an enum case, the fields of the enclosing object. Nothing reads a file, resolves a
  * workspace, takes a lock or writes JSON — an app's `web/i18n/<locale>.json` is data that
  * `marcel i18n` owns, and a compile that produced no diagnostics has changed nothing in the
  * workspace.
  *
  * Public rather than private because the client's `t` / `tn` live in a Scala.js-only file (their
  * result mentions `I18n.current`, which does not exist on the JVM) and reuse every check here. Not
  * part of an app's API: nothing an app writes ever names it, since a splice is erased at
  * expansion.
  */
object CopyMacro:

  /** The count a plural renderer injects. Reserved: a caller never supplies it, and a definition
    * never has to declare it.
    */
  val CountPlaceholder = "n"

  /** The two objects an English sentence may be written in, by full name.
    *
    * An app's is `app.Copy` and the framework's is [[FrameworkCopy]]. A sentence declared anywhere
    * else is a sentence no manifest lists, which means `marcel i18n` never asks a translator for it
    * and it renders English forever — so `copy` / `plural` / `withLabels` refuse to expand outside
    * these two. This is what makes the manifest COMPLETE rather than merely conventional.
    */
  val ManifestOwners: List[String] = List("app.Copy", "marcel.i18n.FrameworkCopy")

  def copyImpl(source: Expr[String], context: Expr[Option[String]])(using
      quotes: Quotes
  ): Expr[CopyText[?]] =
    import quotes.reflect.*
    val literal = literalOf(source, "copy(...)")
    val contextValue = contextOf(context)
    if literal.isBlank then
      report.errorAndAbort("copy(...) needs a non-empty English sentence — it is the catalog key.")
    val names = placeholderNames(literal, "copy(...)")
    requireManifestOwner("copy(...)")
    (tupleTypeOf(names), constantStringType(CopyKey.text(literal, contextValue))) match
      case (
            '[
            type names <: Tuple; names],
            '[
            type key <: String; key]
          ) =>
        '{
          CopyText.of[names, key]($source, $context, ${ Expr(names) })
        }
      case _ => report.errorAndAbort("copy(...): could not build the definition's type")

  def typedCopyImpl(
      source: Expr[String],
      first: Expr[(String, CopyParam[?])],
      rest: Expr[Seq[(String, CopyParam[?])]]
  )(using quotes: Quotes): Expr[TypedCopy[?]] =
    import quotes.reflect.*
    val literal = literalOf(source, "copy(...)")
    if literal.isBlank then
      report.errorAndAbort("copy(...) needs a non-empty English sentence — it is the catalog key.")
    val placeholders = placeholderNames(literal, "copy(...)")
    val restPairs = rest match
      case Varargs(items) => items.toList
      case _ =>
        report.errorAndAbort(
          "copy(...)'s parameters must be written out as \"name\" -> param[...] pairs."
        )
    val declared = argumentPairs((first :: restPairs).map(pair => pair: Expr[(String, Any)]))
    val names = declared.map((name, _) => name)
    val duplicates =
      names.groupBy(identity).collect { case (name, group) if group.sizeIs > 1 => name }
    if duplicates.nonEmpty then
      report.errorAndAbort(
        s"copy(...) declares ${renderNames(duplicates.toList.sorted)} more than once."
      )
    val undeclared = placeholders.filterNot(names.contains)
    if undeclared.nonEmpty then
      report.errorAndAbort(
        s"copy(...) uses ${renderNames(undeclared)} in the sentence but declares no parameter " +
          "for it. Add \"name\" -> param[Type] for every placeholder."
      )
    val unused = names.filterNot(placeholders.contains)
    if unused.nonEmpty then
      report.errorAndAbort(
        s"copy(...) declares ${renderNames(unused)}, which the sentence has no placeholder for."
      )
    requireManifestOwner("copy(...)")
    val (argsType, params) =
      declared.foldRight[(TypeRepr, Expr[Any])]((TypeRepr.of[EmptyTuple], '{ CopyParams.Empty })) {
        case ((name, param), (tailType, tailParams)) =>
          val paramTerm = underlying(param.asTerm)
          val inputType = paramTerm.tpe.widen.dealias.simplified match
            case AppliedType(_, List(input)) => input.dealias.simplified
            case other =>
              report.errorAndAbort(s"{$name} needs a param[...], got ${other.show}")
          (inputType.asType, tailType.asType) match
            case (
                  '[head],
                  '[
                  type tail <: Tuple; tail]
                ) =>
              val cons = '{
                CopyParams.Cons[head, tail](
                  ${ Expr(name) },
                  ${ paramTerm.asExprOf[CopyParam[head]] },
                  ${ tailParams.asExprOf[CopyParams[tail]] }
                )
              }
              (TypeRepr.of[head *: tail], cons)
            case _ => report.errorAndAbort("copy(...): could not build the parameter types")
      }
    (argsType.asType, constantStringType(CopyKey.text(literal, None))) match
      case (
            '[
            type args <: Tuple; args],
            '[
            type key <: String; key]
          ) =>
        '{
          TypedCopy.of[args, key](
            $source,
            ${ Expr(placeholders) },
            ${ params.asExprOf[CopyParams[args]] }
          )
        }
      case _ => report.errorAndAbort("copy(...): could not build the definition's type")

  private def underlying(using quotes: Quotes)(term: quotes.reflect.Term): quotes.reflect.Term =
    import quotes.reflect.*
    term match
      case Inlined(_, Nil, inner) => underlying(inner)
      case Typed(inner, _) => underlying(inner)
      case Block(Nil, inner) => underlying(inner)
      case other => other

  def pluralImpl(one: Expr[String], other: Expr[String], context: Expr[Option[String]])(using
      quotes: Quotes
  ): Expr[CopyPlural[?]] =
    import quotes.reflect.*
    val oneForm = literalOf(one, "plural(...)'s `one` form")
    val otherForm = literalOf(other, "plural(...)'s `other` form")
    val contextValue = contextOf(context)
    if oneForm.isBlank || otherForm.isBlank then
      report.errorAndAbort("plural(...) needs both a non-empty `one` and a non-empty `other` form")
    // `{n}` is the count the renderer injects, so it is neither declared nor supplied: it is
    // dropped from both forms before they are compared and before the argument tuple is built.
    val oneNames =
      placeholderNames(oneForm, "plural(...)'s `one` form").filterNot(_ == CountPlaceholder)
    val otherNames =
      placeholderNames(otherForm, "plural(...)'s `other` form").filterNot(_ == CountPlaceholder)
    if oneNames.toSet != otherNames.toSet then
      report.errorAndAbort(
        s"the plural's forms declare different placeholders: '$oneForm' has " +
          s"${renderNames(oneNames)} and '$otherForm' has ${renderNames(otherNames)}. " +
          "One translation covers both forms, so both must take the same arguments."
      )
    requireManifestOwner("plural(...)")
    (tupleTypeOf(oneNames), constantStringType(CopyKey.text(oneForm, contextValue))) match
      case (
            '[
            type names <: Tuple; names],
            '[
            type key <: String; key]
          ) =>
        '{
          CopyPlural.of[names, key]($one, $other, $context, ${ Expr(oneNames) })
        }
      case _ => report.errorAndAbort("plural(...): could not build the definition's type")

  /** `enumCopy[E].withLabels(E.A -> "…", E.B -> "…")`. The overrides are checked here — literal,
    * non-blank, no case named twice — and applied by ordinary code.
    */
  def withLabelsImpl[E: Type](
      definition: Expr[EnumCopy[E]],
      overrides: Expr[Seq[(E, String)]]
  )(using quotes: Quotes): Expr[EnumCopy[E]] =
    import quotes.reflect.*
    val pairs = overrides match
      case Varargs(items) => items.toList
      case _ =>
        report.errorAndAbort(
          "withLabels(...) needs its overrides written out, one `Case -> \"Label\"` per case — " +
            "a computed sequence cannot be checked against the enum."
        )
    val described = pairs.map { pair =>
      val (caseTerm, labelExpr) = pair match
        case '{ ($left: E) -> ($right: String) } => (left.asTerm, right)
        case '{ Tuple2($left: E, $right: String) } => (left.asTerm, right)
        case _ =>
          report.errorAndAbort(
            "withLabels(...) takes `Case -> \"Label\"` pairs written out at the call site."
          )
      val label = literalOf(labelExpr, "an enum label")
      if label.isBlank then
        report.errorAndAbort("an enum label cannot be empty — omit the case to keep its default.")
      (enumCaseName[E](caseTerm), label)
    }
    val duplicates = described.map(_._1).groupBy(identity).collect {
      case (name, group) if group.sizeIs > 1 => name
    }
    if duplicates.nonEmpty then
      report.errorAndAbort(
        s"withLabels(...) overrides ${duplicates.toList.sorted.mkString(", ")} more than once."
      )
    requireManifestOwner("withLabels(...)")
    '{ overrideLabels($definition, $overrides*) }

  /** The CASE a `Case -> "Label"` pair names — and a compile error for anything that is not one
    * written out at the call site.
    *
    * The name of the resolved symbol is what the override is keyed by, so anything else silently
    * keys it by the wrong name: `alias -> "Real"` (where `val alias = Currency.BRL`) used to be
    * accepted and recorded as an override of a case called `alias`, which no duplicate check could
    * then catch, and `Currency.values(0) -> "Real"` used to run app code during expansion. Only a
    * direct reference to one of the enum's own case values is a name this macro can trust.
    */
  private def enumCaseName[E: Type](using
      quotes: Quotes
  )(term: quotes.reflect.Term): String =
    import quotes.reflect.*
    val enumSymbol = TypeRepr.of[E].typeSymbol
    val cases = enumSymbol.companionModule.declaredFields
    def resolve(current: Term): Option[Symbol] = current match
      case Inlined(_, _, inner) => resolve(inner)
      case Typed(inner, _) => resolve(inner)
      case Block(Nil, inner) => resolve(inner)
      case selection: Select => Some(selection.symbol)
      case identifier: Ident => Some(identifier.symbol)
      case _ => None
    resolve(term).filter(cases.contains) match
      case Some(symbol) => symbol.name.stripSuffix("$")
      case None =>
        report.errorAndAbort(
          s"withLabels(...) takes a case of ${enumSymbol.name} written out — " +
            s"`${enumSymbol.name}.SomeCase -> \"Label\"`. A value that merely HAS that type " +
            "(an alias, a call, an element of `values`) is keyed by the name of the expression, " +
            "not of the case, so the label would land on nothing."
        )

  /** `CopyCatalog.complete[Schema](...)` in an app's `app.Copy`. */
  def appCompleteImpl[S: Type](
      definitions: Expr[Seq[CopyDefinition]]
  )(using quotes: Quotes): Expr[CopyCatalog] =
    complete(definitions, "app.Copy", Some(schemaEnumTypes[S]))

  /** The framework's own manifest. Same field rules, no schema to cover. */
  def frameworkCompleteImpl(
      definitions: Expr[Seq[CopyDefinition]]
  )(using quotes: Quotes): Expr[CopyCatalog] =
    complete(definitions, "marcel.i18n.FrameworkCopy", None)

  private def complete(using
      quotes: Quotes
  )(
      definitions: Expr[Seq[CopyDefinition]],
      expectedOwner: String,
      schemaEnums: Option[List[quotes.reflect.TypeRepr]]
  ): Expr[CopyCatalog] =
    import quotes.reflect.*

    val receiver = enclosingField(expectedOwner)
    val module = receiver.owner
    if module.fullName.stripSuffix("$") != expectedOwner then
      report.errorAndAbort(
        s"CopyCatalog.complete belongs to `$expectedOwner` and nowhere else — " +
          s"it closes that object's manifest. Found it in `${module.fullName.stripSuffix("$")}`."
      )

    // Every DECLARATION of the object, not only its definition-typed fields: a `def hidden =
    // copy(...)`, an arbitrary `val` whose initializer runs when `CopyCatalogPrinter` touches the
    // module, a nested object — none of them is a member the manifest can carry, and each is
    // invisible to a check that filters to copy definitions first.
    val members = module.declarations.flatMap(member(module, receiver, _))
    val listed = definitions match
      case Varargs(items) => items.toList
      // A splatted sequence has no arguments to look at; the rule below is what reports it.
      case _ => Nil
    val arguments = definitions match
      case Varargs(_) =>
        ManifestArguments.Written(listed.map(item => listedReference(module, item)))
      case _ => ManifestArguments.Splatted
    manifestProblems(members, arguments).headOption.foreach(problem =>
      report.errorAndAbort(problem.render(expectedOwner))
    )

    // Past the rule every argument is a plain reference to a field of this very object, which is
    // what makes this resolution total.
    val listedSymbols = listed.flatMap(item => resolveReference(item))
    val entries = listedSymbols.zip(listed).map((symbol, expr) => entryOf(module, symbol, expr))
    rejectDuplicateKeys(expectedOwner, entries.map((name, key, _) => (name, key)))
    schemaEnums.foreach(types => requireSchemaEnumCoverage(module, types))

    '{ CopyCatalog.registered(${ Expr.ofList(entries.map((_, _, entry) => entry)) }) }

  /** The `CopyEntry` a listed field contributes, plus the catalog key it claims. The key is read
    * from the definition's `Key` type member — the declaration macros put it there precisely so
    * that a collision is a compile error rather than a surprise at boot.
    */
  private def entryOf(using
      quotes: Quotes
  )(
      module: quotes.reflect.Symbol,
      field: quotes.reflect.Symbol,
      reference: Expr[CopyDefinition]
  ): (String, String, Expr[CopyEntry]) =
    import quotes.reflect.*
    val id = Expr(field.name)
    val fieldType = module.typeRef.memberType(field).widen
    fieldType.asType match
      case '[EnumCopy[e]] =>
        val enumName = TypeRepr.of[e].typeSymbol.name.stripSuffix("$")
        val section = '{ $reference.asInstanceOf[EnumCopy[e]] }
        (
          field.name,
          CopyKey.enumSection(EnumName(enumName)),
          '{ CopyEntry.Enum($id, $section.enumName, $section.caseLabels) }
        )
      case '[CopyText[names]] =>
        val text = '{ $reference.asInstanceOf[CopyText[names]] }
        (
          field.name,
          runtimeKeyOf(module, field),
          '{ CopyEntry.Text($id, $text.source, $text.context, $text.placeholders) }
        )
      case '[TypedCopy[args]] =>
        val typed = '{ $reference.asInstanceOf[TypedCopy[args]] }
        (
          field.name,
          runtimeKeyOf(module, field),
          '{ CopyEntry.Text($id, $typed.source, None, $typed.placeholders) }
        )
      case '[CopyPlural[names]] =>
        val plural = '{ $reference.asInstanceOf[CopyPlural[names]] }
        (
          field.name,
          runtimeKeyOf(module, field),
          '{
            CopyEntry
              .Plural($id, $plural.one, $plural.other, $plural.context, $plural.placeholders)
          }
        )
      case _ =>
        report.errorAndAbort(
          s"${field.name} is not a copy definition: declare it with copy(...), plural(...) " +
            "or enumCopy[...]."
        )

  /** The runtime key a text/plural field claims, off its `Key` type member. An explicit type
    * ascription (`val greeting: CopyText["name" *: EmptyTuple] = copy(...)`) throws that member
    * away, which is the one way this can fail — and the fix is to let the type be inferred.
    */
  private def runtimeKeyOf(using
      quotes: Quotes
  )(
      module: quotes.reflect.Symbol,
      field: quotes.reflect.Symbol
  ): String =
    import quotes.reflect.*
    val fieldType = module.typeRef.memberType(field).widen
    val member = fieldType.typeSymbol.typeMember("Key")
    fieldType.select(member).dealias.simplified match
      case ConstantType(StringConstant(key)) => key
      case _ =>
        report.errorAndAbort(
          s"${field.name}'s catalog key is not known at compile time. Drop the explicit type " +
            s"annotation and let `val ${field.name} = copy(...)` infer it — the inferred type is " +
            "what carries the key."
        )

  private def rejectDuplicateKeys(using
      quotes: Quotes
  )(
      owner: String,
      entries: List[(String, String)]
  ): Unit =
    import quotes.reflect.*
    entries
      .groupBy((_, key) => key)
      .toList
      .sortBy(_._1)
      .foreach { (key, group) =>
        if group.sizeIs > 1 then
          val names = group.map((name, _) => s"$owner.$name").sorted
          report.errorAndAbort(
            s"${names.mkString(" and ")} both produce the catalog key '$key'. " +
              "One entry cannot carry two meanings — give one of them a context, " +
              "e.g. copy(\"Open\", context = \"verb\")."
          )
      }

  private def requireSchemaEnumCoverage(using
      quotes: Quotes
  )(
      module: quotes.reflect.Symbol,
      enumTypes: List[quotes.reflect.TypeRepr]
  ): Unit =
    import quotes.reflect.*
    val covered = module.declaredFields.flatMap { field =>
      module.typeRef.memberType(field).widen.asType match
        case '[EnumCopy[e]] => Some(TypeRepr.of[e])
        case _ => None
    }
    enumTypes.distinctBy(_.typeSymbol.fullName).foreach { enumType =>
      if !covered.exists(_ =:= enumType) then
        val name = enumType.typeSymbol.name
        report.errorAndAbort(
          s"the schema renders `$name`, but app.Copy has no EnumCopy for it. Add " +
            s"`given ${lowercaseFirst(name)}: EnumCopy[$name] = enumCopy[$name]` and list it in " +
            "definitions."
        )
    }

  private def lowercaseFirst(name: String): String =
    if name.isEmpty then name else name.head.toLower.toString + name.tail

  /** Every enum type an app's schema stores, so the manifest can be required to translate it. */
  private def schemaEnumTypes[S: Type](using quotes: Quotes): List[quotes.reflect.TypeRepr] =
    import quotes.reflect.*
    marcel.macros.SchemaEntitiesMacro
      .schemaElementTypes[S]
      .flatMap(entity => entity.typeSymbol.caseFields.map(entity.memberType))
      .flatMap(unwrapContainers)
      .filter(marcel.macros.MarcelEntityMacro.isStringEnumType)

  private def unwrapContainers(using
      quotes: Quotes
  )(tpe: quotes.reflect.TypeRepr): List[quotes.reflect.TypeRepr] =
    import quotes.reflect.*
    val containers =
      Set(
        TypeRepr.of[Option[Any]].typeSymbol,
        TypeRepr.of[List[Any]].typeSymbol,
        TypeRepr.of[Set[Any]].typeSymbol
      )
    tpe.dealias match
      case AppliedType(ctor, List(inner)) if containers.contains(ctor.typeSymbol) =>
        unwrapContainers(inner)
      case other => List(other)

  private def isCopyDefinition(using
      quotes: Quotes
  )(
      module: quotes.reflect.Symbol,
      field: quotes.reflect.Symbol
  ): Boolean =
    import quotes.reflect.*
    module.typeRef.memberType(field).widen <:< TypeRepr.of[CopyDefinition]

  /** One declaration of a manifest object as [[manifestProblems]] sees it — or nothing, for the
    * declarations the compiler made up (a module class, a `var`'s setter, `writeReplace`).
    */
  private def member(using
      quotes: Quotes
  )(
      module: quotes.reflect.Symbol,
      receiver: quotes.reflect.Symbol,
      symbol: quotes.reflect.Symbol
  ): Option[ManifestMember] =
    import quotes.reflect.*
    val flags = symbol.flags
    val name = symbol.name
    if symbol == receiver then Some(ManifestMember.Manifest(name))
    else if flags.is(Flags.Synthetic) || flags.is(Flags.Artifact) then None
    // The constructor, and the setter a `var` comes with: the `var` itself is the declaration the
    // author wrote and the one the diagnostic must name.
    else if name == "<init>" || flags.is(Flags.FieldAccessor) then None
    // A nested object declares both a value and its module class; the value is reported.
    else if symbol.isClassDef && flags.is(Flags.Module) then None
    else if symbol.isTypeDef then Some(ManifestMember.Foreign(name, "a type"))
    else if symbol.isClassDef then
      Some(ManifestMember.Foreign(name, if flags.is(Flags.Trait) then "a trait" else "a class"))
    else if symbol.isDefDef then Some(ManifestMember.Foreign(name, "a def"))
    else if !symbol.isValDef then None
    else if flags.is(Flags.Module) then Some(ManifestMember.Foreign(name, "an object"))
    else if flags.is(Flags.Mutable) then Some(ManifestMember.MutableDefinition(name))
    else if !isCopyDefinition(module, symbol) then
      Some(ManifestMember.Foreign(name, "a val that is not a copy definition"))
    // A `given` is compiled to a lazy val by Scala 3 itself, so laziness there is not the author's
    // doing. Anything else lazy is: it makes the manifest's content depend on when it is read.
    else if flags.is(Flags.Lazy) && !flags.is(Flags.Given) then
      Some(ManifestMember.LazyDefinition(name))
    else if flags.is(Flags.Given) && name.startsWith(AnonymousGivenPrefix) then
      Some(ManifestMember.AnonymousDefinition(name))
    else Some(ManifestMember.Definition(name))

  /** How Scala 3 names an unnamed `given`: `given EnumCopy[Currency] = …` is compiled to a field
    * called `given_EnumCopy_Currency`, which is not a name anything can list.
    */
  private val AnonymousGivenPrefix = "given_"

  /** One declaration of a copy manifest object, as the completeness rule sees it.
    *
    * The rule is a decision over this list and nothing else, so it can be unit-tested. It has to
    * be: `CopyCatalog.complete` is legal in exactly one place (`app.Copy`), and a `compileErrors`
    * snippet is never at that address — the compile-time half of these checks can only be exercised
    * through a fixture that COMPILES, which is the positive path.
    */
  enum ManifestMember:
    def name: String

    /** The field `CopyCatalog.complete(...)` is assigned to. */
    case Manifest(override val name: String)

    /** An eager, stable, named field of a definition type — what belongs in a manifest. */
    case Definition(override val name: String)

    /** A definition-typed `var`. */
    case MutableDefinition(override val name: String)

    /** A definition-typed `lazy val` the author wrote as one. */
    case LazyDefinition(override val name: String)

    /** A definition-typed `given` with no name of its own. */
    case AnonymousDefinition(override val name: String)

    case Foreign(override val name: String, what: String)

  /** One argument of the `CopyCatalog.complete(...)` call. Only a plain reference to a field of the
    * very object being closed can be registered: the field NAME is the definition's stable id, and
    * an expression has none.
    */
  enum ListedReference:
    /** A reference to a `val` (or named `given`) of the manifest object itself. */
    case Field(name: String)

    /** A member of the manifest object that is not a field — a `def`, typically. */
    case NotAField(name: String)

    case Foreign(name: String, owner: String)

    /** Anything that is not a reference at all: a call, a conditional, a fresh `copy(...)`. */
    case Computed

  /** How the manifest's arguments were written. A splatted sequence is a shape of its own because
    * nothing about it can be checked — not the names, not the count, not even that its elements
    * belong to this object.
    */
  enum ManifestArguments:
    case Written(references: List[ListedReference])
    case Splatted

  /** Why an object is not a manifest. Reported at the `CopyCatalog.complete(...)` call site, in
    * declaration order, and only the first is shown — the rest usually follow from it.
    */
  enum ManifestProblem:
    case NotADefinition(name: String, what: String)
    case Mutable(name: String)
    case Lazy(name: String)
    case Anonymous(name: String)
    case MisnamedManifest(name: String)
    case ManifestNotLast(next: String)
    case Unlisted(name: String)
    case ListedTwice(name: String, times: Int)
    case ListedNotAField(name: String)
    case ListedForeign(name: String, owner: String)
    case ListedExpression
    case SplattedArguments

    def render(owner: String): String = this match
      case NotADefinition(name, what) =>
        s"$owner.$name is $what. $owner declares copy definitions and nothing else: every one of " +
          "its members is registered in `definitions`, is read by `marcel i18n` out of the " +
          "packaged app, and is evaluated the moment anything touches the object. Move it to " +
          "another object."
      case Mutable(name) =>
        s"$owner.$name is a `var`. A copy definition is fixed English source — make it a val."
      case Lazy(name) =>
        s"$owner.$name is a `lazy val`. A copy definition is fixed English source — make it a val."
      case Anonymous(name) =>
        s"$owner declares an anonymous `given` ($name). A definition is addressed by its field " +
          "name — give it one: `given bookingStatus: EnumCopy[BookingStatus] = " +
          "enumCopy[BookingStatus]`."
      case MisnamedManifest(name) =>
        s"the manifest field must be named `definitions`, not `$name`: " +
          "`val definitions = CopyCatalog.complete[...](...)`."
      case ManifestNotLast(next) =>
        s"`definitions` must be the LAST member of $owner so the manifest is visibly complete. " +
          s"Move `$next` above it."
      case Unlisted(name) =>
        s"$owner.$name is not listed in $owner.definitions. Add `$name` to the final " +
          "CopyCatalog.complete(...) call."
      case ListedTwice(name, times) =>
        s"$owner.$name is listed $times times in $owner.definitions. Every definition appears " +
          "exactly once."
      case ListedNotAField(name) =>
        s"$owner.definitions lists `$name`, which is not a val. A copy definition is a val or a " +
          "named given."
      case ListedForeign(name, from) =>
        s"$owner.definitions may only list definitions declared in $owner; `$name` belongs to " +
          s"$from."
      case ListedExpression =>
        s"$owner.definitions takes plain references to its own definitions, not expressions."
      case SplattedArguments =>
        "CopyCatalog.complete takes the definitions written out, one per line — a computed " +
          "sequence would defeat the completeness check."

  /** Everything that stops an object from being a manifest, in reporting order: declarations that
    * do not belong first, then the manifest field's own name and position, then what the call lists
    * and what it leaves out.
    *
    * The whole completeness decision, as a pure function over what the object declares and what the
    * call carries. It is a function and not a walk through the macro because `CopyCatalog.complete`
    * is legal at exactly one address (`app.Copy`), which no `compileErrors` snippet can be at — a
    * compile-time abort here would be untestable, and the negative cases are the entire point.
    */
  def manifestProblems(
      members: List[ManifestMember],
      arguments: ManifestArguments
  ): List[ManifestProblem] =
    val declarationProblems = members.collect {
      case ManifestMember.Foreign(name, what) => ManifestProblem.NotADefinition(name, what)
      case ManifestMember.MutableDefinition(name) => ManifestProblem.Mutable(name)
      case ManifestMember.LazyDefinition(name) => ManifestProblem.Lazy(name)
      case ManifestMember.AnonymousDefinition(name) => ManifestProblem.Anonymous(name)
    }
    val placementProblems = members.zipWithIndex.collect {
      case (ManifestMember.Manifest(name), index) =>
        val misnamed =
          if name == ManifestFieldName then Nil else List(ManifestProblem.MisnamedManifest(name))
        val trailing = members
          .drop(index + 1)
          .headOption
          .map(next => ManifestProblem.ManifestNotLast(next.name))
        misnamed ++ trailing
    }.flatten
    val registrationProblems = arguments match
      case ManifestArguments.Splatted => List(ManifestProblem.SplattedArguments)
      case ManifestArguments.Written(references) =>
        val argumentProblems = references.collect {
          case ListedReference.NotAField(name) => ManifestProblem.ListedNotAField(name)
          case ListedReference.Foreign(name, from) => ManifestProblem.ListedForeign(name, from)
          case ListedReference.Computed => ManifestProblem.ListedExpression
        }
        val counts = references
          .collect { case ListedReference.Field(name) => name }
          .groupBy(identity)
          .view
          .mapValues(_.size)
          .toMap
        val coverageProblems = members.collect { case ManifestMember.Definition(name) =>
          counts.getOrElse(name, 0) match
            case 0 => List(ManifestProblem.Unlisted(name))
            case 1 => Nil
            case more => List(ManifestProblem.ListedTwice(name, more))
        }.flatten
        argumentProblems ++ coverageProblems
    declarationProblems ++ placementProblems ++ registrationProblems

  /** The one field name a manifest may be assigned to. */
  val ManifestFieldName = "definitions"

  /** The object an English sentence is being written in must be a manifest — [[ManifestOwners]].
    *
    * Checked AFTER the literal, placeholder and label rules: those describe the expression itself
    * and are what the author most needs to read, wherever it was written. This one describes where
    * it was written, and is what closes the manifest: with `copy(...)` legal anywhere, `t(copy("Not
    * translated"))` in a page compiles, no manifest lists it, no translator is ever asked for it,
    * and the page renders English in every locale.
    */
  private def requireManifestOwner(what: String)(using quotes: Quotes): Unit =
    import quotes.reflect.*
    def enclosingModule(symbol: Symbol): Option[Symbol] =
      if symbol == Symbol.noSymbol || symbol.isPackageDef then None
      else if symbol.isClassDef then Some(symbol)
      else enclosingModule(symbol.maybeOwner)
    val owner = enclosingModule(Symbol.spliceOwner).map(manifestName)
    if !owner.exists(ManifestOwners.contains) then
      report.errorAndAbort(
        s"$what may only be declared in `app.Copy` — the app's whole translatable surface is that " +
          s"one object, and English written anywhere else (here: ${owner.getOrElse("no object")}) " +
          "is never offered to a translator. Declare it there and refer to it: " +
          "`val slotTaken = copy(\"That slot is taken.\")` in `shared/Copy.scala`, then " +
          "`t(Copy.slotTaken)`."
      )

  /** Aborts unless `definition` is a field of a [[ManifestOwners]] object. */
  def requireManifestFieldImpl[E: Type](definition: Expr[EnumCopy[E]], user: Expr[String])(using
      quotes: Quotes
  ): Expr[Unit] =
    import quotes.reflect.*
    def fieldOf(term: Term): Option[Symbol] = term match
      case Inlined(_, _, inner) => fieldOf(inner)
      case Typed(inner, _) => fieldOf(inner)
      case reference: Ident if reference.symbol.isValDef => Some(reference.symbol)
      case reference: Select if reference.symbol.isValDef => Some(reference.symbol)
      case _ => None
    val owner = fieldOf(definition.asTerm).map(field => manifestName(field.owner))
    if !owner.exists(ManifestOwners.contains) then
      val enumName = TypeRepr.of[E].typeSymbol.name
      report.errorAndAbort(
        s"${user.valueOrAbort} needs the EnumCopy[$enumName] given declared in app.Copy, where " +
          s"`definitions` lists it and `marcel i18n` translates it; found " +
          s"`${definition.asTerm.show(using Printer.TreeShortCode)}`" +
          owner.fold("")(name => s" declared in $name") + ". Declare " +
          s"`given ${lowercaseFirst(enumName)}: EnumCopy[$enumName] = enumCopy[$enumName]` in " +
          "app.Copy instead, list it in `definitions`, and `import app.Copy.given` where " +
          s"$enumName is declared."
      )
    '{ () }

  private def manifestName(using quotes: Quotes)(module: quotes.reflect.Symbol): String =
    module.fullName.stripSuffix("$")

  /** The field the completed manifest is assigned to, found by walking out of the splice. */
  private def enclosingField(using quotes: Quotes)(expectedOwner: String): quotes.reflect.Symbol =
    import quotes.reflect.*
    def walk(symbol: Symbol): Symbol =
      if symbol == Symbol.noSymbol || symbol.isPackageDef then
        report.errorAndAbort(
          s"CopyCatalog.complete must be the right-hand side of `val definitions` in $expectedOwner."
        )
      else if symbol.isValDef && !symbol.flags.is(Flags.Macro) then symbol
      else walk(symbol.maybeOwner)
    walk(Symbol.spliceOwner)

  /** The field a listed argument refers to, if it refers to one at all. */
  private def resolveReference(using
      quotes: Quotes
  )(argument: Expr[CopyDefinition]): Option[quotes.reflect.Symbol] =
    import quotes.reflect.*
    def resolve(term: Term): Option[Symbol] = term match
      case Inlined(_, _, inner) => resolve(inner)
      case Typed(inner, _) => resolve(inner)
      case Block(Nil, inner) => resolve(inner)
      case identifier: Ident => Some(identifier.symbol)
      case select: Select => Some(select.symbol)
      case _ => None
    resolve(argument.asTerm)

  /** One argument of the `CopyCatalog.complete(...)` call, as the rule below sees it. */
  private def listedReference(using
      quotes: Quotes
  )(
      module: quotes.reflect.Symbol,
      argument: Expr[CopyDefinition]
  ): ListedReference =
    resolveReference(argument) match
      case Some(symbol) if symbol.owner == module && symbol.isValDef =>
        ListedReference.Field(symbol.name)
      case Some(symbol) if symbol.owner == module => ListedReference.NotAField(symbol.name)
      case Some(symbol) =>
        ListedReference.Foreign(symbol.name, symbol.owner.fullName.stripSuffix("$"))
      case None => ListedReference.Computed

  def readNames(using quotes: Quotes)(tpe: quotes.reflect.TypeRepr): List[String] =
    import quotes.reflect.*
    tpe.dealias.simplified match
      case AppliedType(_, List(head, tail)) =>
        val name = head.dealias.simplified match
          case ConstantType(StringConstant(value)) => value
          case other =>
            report.errorAndAbort(s"expected a placeholder name, got ${other.show}")
        name :: readNames(tail)
      case other if other =:= TypeRepr.of[EmptyTuple] => Nil
      case other =>
        report.errorAndAbort(
          s"the definition's placeholder names are not known here (${other.show}). " +
            "Pass a definition declared in Copy rather than a computed value."
        )

  /** The placeholder names a definition's type declares, in declaration order. */
  def namesOf(using quotes: Quotes)(tpe: quotes.reflect.TypeRepr): List[String] =
    import quotes.reflect.*
    tpe.widen.dealias.simplified match
      case AppliedType(_, names :: _) => readNames(names)
      case other =>
        report.errorAndAbort(
          s"expected a copy definition declared in Copy, got ${other.show}"
        )

  def argsImpl[Names <: Tuple: Type](
      pairs: Expr[Seq[(String, ArgValue)]]
  )(using quotes: Quotes): Expr[CopyArgs[Names]] =
    import quotes.reflect.*
    checkArguments(
      "args(...)",
      readNames(TypeRepr.of[Names]),
      pairs,
      isCountInjected = false
    )
    '{ CopyArgs.of[Names](Message.argMap($pairs)) }

  /** Every expected placeholder supplied exactly once, nothing else, and none carrying
    * [[Translated]] text.
    */
  def checkArguments(using
      quotes: Quotes
  )(
      what: String,
      expected: List[String],
      args: Expr[Seq[(String, ArgValue)]],
      isCountInjected: Boolean
  ): Unit =
    import quotes.reflect.*
    val pairs = argumentPairs(args)
    val supplied = pairs.map((name, _) => name)
    val duplicates =
      supplied.groupBy(identity).collect { case (name, group) if group.sizeIs > 1 => name }
    if duplicates.nonEmpty then
      report.errorAndAbort(
        s"$what supplies ${renderNames(duplicates.toList.sorted)} more than once."
      )
    if isCountInjected && supplied.contains(CountPlaceholder) then
      report.errorAndAbort(
        s"$what supplies {$CountPlaceholder}, which the plural renderer injects from the count."
      )
    val unsupplied = expected.filterNot(supplied.contains)
    val unused = supplied.filterNot(expected.contains)
    if unsupplied.nonEmpty then
      report.errorAndAbort(
        s"$what declares ${renderNames(unsupplied)} but supplies no such argument"
      )
    if unused.nonEmpty then
      report.errorAndAbort(
        s"$what has no ${renderNames(unused)} placeholder for the argument supplied"
      )
    pairs
      .collectFirst { case (name, value) if carriesTranslated(value) => name }
      .foreach(name =>
        report.errorAndAbort(
          s"$what passes translated text as {$name}. ${Translated.PlaceholderAdvice}"
        )
      )

  /** Reports an error when any part of `value` is typed [[Translated]] (`t(x).toLowerCase`,
    * `s"${t(x)}"`); a number or Boolean computed from it (`label.length`) is data. `what` names the
    * call in the error.
    */
  def reportTranslated(using quotes: Quotes)(value: Expr[Any], what: String): Unit =
    if carriesTranslated(value) then
      quotes.reflect.report.error(
        s"$what receives translated text. ${Translated.PlaceholderAdvice}"
      )

  def checkTypedArguments[Args <: Tuple: Type](args: Expr[Args])(using Quotes): Expr[Args] =
    reportTranslated(args, "A typed copy")
    args

  private def carriesTranslated(using quotes: Quotes)(value: Expr[Any]): Boolean =
    import quotes.reflect.*
    val translated = TypeRepr.of[Translated]
    val primitive = TypeRepr.of[AnyVal]
    val search = new TreeAccumulator[Boolean]:
      def foldTree(isFound: Boolean, tree: Tree)(owner: Symbol): Boolean =
        isFound || (tree match
          case term: Term if term.tpe.widen <:< primitive => false
          case term: Term if term.tpe.widen <:< translated => true
          case _ => foldOverTree(false, tree)(owner))
    search.foldTree(false, value.asTerm)(Symbol.spliceOwner)

  private def argumentPairs(using
      quotes: Quotes
  )(args: Expr[Seq[(String, ArgValue)]]): List[(String, Expr[Any])] =
    import quotes.reflect.*
    args match
      case Varargs(pairs) => argumentPairs(pairs.toList)
      case _ =>
        report.errorAndAbort(
          "the arguments must be written out as \"name\" -> value pairs — a splatted sequence " +
            "cannot be matched against the definition's placeholders."
        )

  private def argumentPairs(using
      quotes: Quotes
  )(pairs: List[Expr[(String, Any)]]): List[(String, Expr[Any])] =
    import quotes.reflect.*
    pairs.map { pair =>
      val named = pair match
        case '{ ($key: String) -> $value } => key.value.map(_ -> value)
        case '{ Tuple2($key: String, $value) } => key.value.map(_ -> value)
        case _ => None
      named.getOrElse(
        report.errorAndAbort(
          "an argument NAME must be a literal — it is matched against the definition's " +
            "{placeholders}, so a computed one leaves the call unchecked. " +
            "Write the pair as \"name\" -> value."
        )
      )
    }

  /** The literal behind an argument, or a compile error naming what the argument is for. */
  def literalOf(source: Expr[String], what: String)(using quotes: Quotes): String =
    source.value match
      case Some(literal) => literal
      case None =>
        quotes.reflect.report.errorAndAbort(
          s"$what needs a literal English string — it becomes the catalog key, so it cannot be " +
            "computed. Put the dynamic part in a {placeholder} and pass it as an argument."
        )

  private def contextOf(context: Expr[Option[String]])(using quotes: Quotes): Option[String] =
    context.value match
      case Some(value) =>
        value.foreach(literal =>
          if literal.isBlank then
            quotes.reflect.report.errorAndAbort(
              "a context cannot be empty — omit it, or say what distinguishes this meaning."
            )
        )
        value
      case None =>
        quotes.reflect.report.errorAndAbort(
          "a context needs a literal string — it becomes part of the catalog key."
        )

  /** The `{name}` tokens of a template, in order of first appearance, and a compile error for
    * anything that opens a brace and is not one.
    */
  private def placeholderNames(template: String, what: String)(using quotes: Quotes): List[String] =
    val malformed = Catalog.BracedPattern
      .findAllMatchIn(template)
      .map(_.group(1))
      .filterNot(name => Catalog.PlaceholderNamePattern.matches(name))
      .toList
    if malformed.nonEmpty then
      quotes.reflect.report.errorAndAbort(
        s"$what has ${malformed.map(name => s"'{$name}'").mkString(", ")}, which is not a " +
          "placeholder. A placeholder is {name}: a letter or underscore, then letters, digits " +
          "or underscores."
      )
    Catalog.placeholderNames(template)

  private def tupleTypeOf(names: List[String])(using quotes: Quotes): Type[?] =
    import quotes.reflect.*
    names
      .foldRight(TypeRepr.of[EmptyTuple]) { (name, tail) =>
        TypeRepr.of[*:].appliedTo(List(ConstantType(StringConstant(name)), tail))
      }
      .asType

  private def constantStringType(value: String)(using quotes: Quotes): Type[?] =
    import quotes.reflect.*
    ConstantType(StringConstant(value)).asType

  private def renderNames(names: List[String]): String =
    names.map(name => s"{$name}").mkString(", ")

  private[i18n] def overrideLabels[E](
      definition: EnumCopy[E],
      overrides: (E, String)*
  ): EnumCopy[E] =
    val overridden: Map[String, String] =
      overrides.iterator.map((value, label) => definition.caseName(value) -> label).toMap
    EnumCopy.of(
      definition.enumName,
      definition.nonEmptyCases,
      definition.caseName,
      value => overridden.getOrElse(definition.caseName(value), definition.label(value))
    )

// `MessageMacro` shares this FILE with `CopyMacro` on purpose. A macro implementation that calls
// another object needs that object's class file at expansion, and the compiler only guarantees it
// for the unit that defines the macro it was asked to expand: split across two files, a build that
// happened to reach `Message(...)` before anything referenced `CopyMacro` failed with a
// `NoClassDefFoundError` inside the splicer. One unit, one guarantee.

/** The use-site half of the copy manifest: turning a declared definition plus a call's arguments
  * into a [[Message]], with the arguments checked name by name.
  *
  * The declaration side (`copy`, `plural`, `enumCopy`, `CopyCatalog.complete`) lives in
  * [[CopyMacro]]. This file keeps what only a CALL can be judged on: which arguments it supplies,
  * and — on the client — whether the call sits in a field that is evaluated before the shell has
  * installed the catalog.
  *
  * Public rather than private because the client's `t` / `tn` / `fmt` live in a Scala.js-only file
  * (their result mentions `I18n.current`, which does not exist on the JVM) and reuse every check
  * here. Not part of an app's API: nothing an app writes ever names it, since a splice is erased at
  * expansion.
  */
object MessageMacro:

  def messageImpl[Names <: Tuple: Type](
      definition: Expr[CopyText[Names]],
      args: Expr[Seq[(String, ArgValue)]]
  )(using quotes: Quotes): Expr[Message] =
    import quotes.reflect.*
    CopyMacro.checkArguments(
      "Message(...)",
      CopyMacro.readNames(TypeRepr.of[Names]),
      args,
      isCountInjected = false
    )
    '{ Message.fromChecked($definition, Message.argMap($args)) }

  def pluralMessageImpl[Names <: Tuple: Type](
      count: Expr[Long],
      definition: Expr[CopyPlural[Names]],
      args: Expr[Seq[(String, ArgValue)]]
  )(using quotes: Quotes): Expr[Message] =
    import quotes.reflect.*
    CopyMacro.checkArguments(
      "Message.plural(...)",
      CopyMacro.readNames(TypeRepr.of[Names]),
      args,
      isCountInjected = true
    )
    '{ Message.pluralFromChecked($count, $definition, Message.argMap($args)) }

  /** A refusal reports without aborting, so an enclosing message call still names its placeholder.
    */
  def textArgImpl(value: Expr[String])(using quotes: Quotes): Expr[Arg.Text] =
    CopyMacro.reportTranslated(value, "Arg.Text(...)")
    '{ Arg.Text.checked($value) }

  def fromArgImpl(value: Expr[ArgValue])(using quotes: Quotes): Expr[Arg] =
    CopyMacro.reportTranslated(value, "Arg.from(...)")
    '{ Arg.fromData($value) }

  /** One link of the chain of owners above a splice, as the eager-field rule sees it. The rule is a
    * decision over this list and nothing else, so it can be unit-tested — a compile-time abort
    * inside `compileErrors` cannot be, on the Scala.js side: it makes Zinc fail to hash the
    * enclosing suite (`Failed to find name hashes for ...`), which fails the whole build.
    */
  enum SpliceOwner:
    /** A name the compiler made up, in angle brackets. The `<local Foo>` dummy that owns a class
      * body's STATEMENTS is the one that matters: a by-name argument (`test("…") { t(…) }`, a
      * lazily-built UI node) is typed under it and is not evaluated at construction at all.
      */
    case Synthesized

    /** A `val` or `lazy val`. `isClassMember` is what decides: a field of a class or object is
      * evaluated when its owner is constructed, a local inside a method on every call.
      */
    case Field(name: String, isClassMember: Boolean)

    /** A `def`, including the `$anonfun` a lambda becomes — it runs when it is called. */
    case Method

    /** A class, an object, a package: not a definition that evaluates anything by itself. */
    case Container

  /** The field whose CONSTRUCTION would freeze the text, walking outwards from the splice.
    *
    * `I18n.current` is the English SOURCE until the Tyrian shell installs the fetched catalog, so a
    * field evaluated when its owner is constructed captures that English once and never re-reads it
    * — the page renders English forever while every `def` beside it renders Portuguese. A local
    * `def` or a lambda inside the field is fine, which is why the walk stops at the first method.
    *
    * Installing a SOURCE catalog does not make this safe: the source catalog fixes the English
    * fallback, not the locale the reader asked for.
    */
  def eagerFieldOf(chain: List[SpliceOwner]): Option[String] = chain match
    case Nil => None
    case SpliceOwner.Method :: _ => None
    case SpliceOwner.Field(name, true) :: _ => Some(name)
    case _ :: rest => eagerFieldOf(rest)

  /** [[eagerFieldOf]] over the real owner chain, reported at the call site. */
  def requireLazyEvaluation()(using quotes: Quotes): Unit =
    import quotes.reflect.*
    def describe(symbol: Symbol): SpliceOwner =
      if symbol.name.startsWith("<") then SpliceOwner.Synthesized
      else if symbol.isDefDef then SpliceOwner.Method
      else if symbol.isValDef then SpliceOwner.Field(symbol.name, symbol.maybeOwner.isClassDef)
      else SpliceOwner.Container
    def chainOf(symbol: Symbol, collected: List[SpliceOwner]): List[SpliceOwner] =
      if symbol == Symbol.noSymbol || symbol.isPackageDef then collected.reverse
      else chainOf(symbol.maybeOwner, describe(symbol) :: collected)
    eagerFieldOf(chainOf(Symbol.spliceOwner, Nil)).foreach(name =>
      report.errorAndAbort(
        s"'$name' is evaluated when its owner is constructed, before the shell installs the " +
          "catalog, so this text would freeze as English. Make it a def."
      )
    )
