package marcel.cli.scaffold

import cats.data.NonEmptyList
import marcel.cli.inspection.inventory.{ActualDeclaration, DeclarationKind}

import scala.annotation.tailrec
import scala.meta.*
import scala.meta.tokens.Token
import scala.util.Try

enum ScaffoldAnchor:
  case SchemaDeclaration
  case AppMainHandlerType
  case AppMainHandlerValue
  case Registry(call: RegistryCall)

  override def toString: String = this match
    case SchemaDeclaration => "top-level `case class Schema(...)` or `type Schema = (...)`"
    case AppMainHandlerType =>
      "handler tuple type as the last type argument of `object AppMain extends MarcelApp[...]`"
    case AppMainHandlerValue =>
      "`val handlers` tuple (`EmptyTuple`, `Tuple1(...)` or `(...)`) in `object AppMain`"
    case Registry(call) => s"`${call.owner}.${call.method}(...)` call"

enum RegistryCall(val owner: String, val method: String):
  case ReadRules extends RegistryCall("ReadRules", "exhaustive")
  case WriteRules extends RegistryCall("WriteRules", "exhaustive")
  case Invariants extends RegistryCall("Invariants", "exhaustive")
  case CopyDefinitions extends RegistryCall("CopyCatalog", "complete")

enum ScaffoldEditFailure:
  case Unparseable(line: Int, parserMessage: String)
  case AnchorNotFound(anchor: ScaffoldAnchor)
  case UnsupportedShape(anchor: ScaffoldAnchor, foundSource: String)
  case AmbiguousAnchor(anchor: ScaffoldAnchor, lines: NonEmptyList[Int])
  case NameTaken(anchor: ScaffoldAnchor, name: String)
  case EditBrokeSource(parserMessage: String)
  case ParserCrashed(crash: String)

  /** Why the file resisted the edit, phrased to follow "could not edit <file>: ". */
  override def toString: String = this match
    case Unparseable(line, parserMessage) => s"it does not parse at line $line: $parserMessage"
    case EditBrokeSource(parserMessage) => s"the edit would leave it unparseable ($parserMessage)"
    case ParserCrashed(crash) => s"the Scala parser failed on it ($crash)"
    case AnchorNotFound(anchor) => s"no $anchor found"
    case UnsupportedShape(anchor, foundSource) =>
      s"$anchor is `${foundSource.linesIterator.mkString(" ").take(80)}`"
    case AmbiguousAnchor(anchor, lines) =>
      s"it declares a $anchor at each of lines ${lines.toList.mkString(", ")}"
    case NameTaken(anchor, name) =>
      s"the $anchor needs a new member but `$name` is already declared"

/** Source edits located by the scalameta parser, never by text search. */
private[cli] object SourceEdit:
  type Edited = Either[ScaffoldEditFailure, String]

  def checkParses(source: String): Either[ScaffoldEditFailure, Unit] = parse(source).map(_ => ())

  /** Only a top-level Schema: new blocks are written at column 0. */
  def insertBeforeSchema(source: String, block: String): Edited =
    edit(source) { parsed =>
      schemaDeclaration(source, parsed.tree).flatMap { declaration =>
        val schema = declaration.tree
        if schema.pos.startColumn != 0 then
          Left(unsupported(ScaffoldAnchor.SchemaDeclaration, source, schema))
        else Right(List(blockAbove(source, parsed.tokens, schema.pos.start, block)))
      }
    }

  def addSchemaEntity(source: String, label: String, entityRef: String): Edited =
    val member = s"$label: $entityRef"
    edit(source) { parsed =>
      schemaDeclaration(source, parsed.tree).flatMap {
        case SchemaDeclaration.CaseClass(schema) =>
          schema.ctor.paramClauses.headOption.flatMap(_.values.lastOption) match
            case Some(lastField) => Right(List(Patch.insert(lastField.pos.end, s", $member")))
            case None =>
              parenthesesAfter(parsed.tokens, schema.name.pos.end)
                .map(parentheses =>
                  if isBlank(source, parentheses) then
                    List(Patch(parentheses.open.end, parentheses.close.start, member))
                  else
                    List(
                      Patch(
                        contentEnd(source, parentheses),
                        parentheses.close.start,
                        entryLayout(source, parentheses, member)
                      )
                    )
                )
                .toRight(unsupported(ScaffoldAnchor.SchemaDeclaration, source, schema))
        case SchemaDeclaration.TypeAlias(schema) =>
          schema.body match
            case tuple: Type.Tuple =>
              Right(List(Patch.insert(tuple.args.last.pos.end, s", $member")))
            case other => Left(unsupported(ScaffoldAnchor.SchemaDeclaration, source, other))
      }
    }

  /** The handler tuple is the last type argument of `MarcelApp`. */
  def addHandlerTypes(source: String, handlers: List[String]): Edited =
    val anchor = ScaffoldAnchor.AppMainHandlerType
    edit(source) { parsed =>
      for
        appMain <- appMainObject(parsed.tree, anchor)
        handlerType <- appMain.templ.inits
          .map(_.tpe)
          .collectFirst {
            case applied: Type.Apply if hasName(applied.tpe, "MarcelApp") => applied
          }
          .flatMap(_.argClause.values.lastOption)
          .toRight(ScaffoldEditFailure.AnchorNotFound(anchor))
        shape <- typeTuple(handlerType).toRight(unsupported(anchor, source, handlerType))
      yield missingElements(source, shape, handlers.map(_ + ".type")) match
        case Nil => Nil
        case additions => extendTuple(parsed.tokens, shape, additions, TupleSpelling.Type)
    }

  /** Drops the `val handlers` ascription, which the grown tuple outgrows. */
  def addHandlerRegistration(source: String, handlers: List[String]): Edited =
    val anchor = ScaffoldAnchor.AppMainHandlerValue
    edit(source) { parsed =>
      for
        appMain <- appMainObject(parsed.tree, anchor)
        registration <- appMain.templ.body.stats
          .collectFirst {
            case value: Defn.Val if value.pats.exists(isVariable(_, "handlers")) => value
          }
          .toRight(ScaffoldEditFailure.AnchorNotFound(anchor))
        shape <- termTuple(registration.rhs)
          .toRight(unsupported(anchor, source, registration.rhs))
      yield missingElements(source, shape, handlers) match
        case Nil => Nil
        case additions =>
          val ascriptionRemoval = registration.decltpe.map(ascription =>
            Patch(registration.pats.last.pos.end, ascription.pos.end, "")
          )
          extendTuple(parsed.tokens, shape, additions, TupleSpelling.Value) ++
            ascriptionRemoval.toList
    }

  def insertIntoCall(source: String, call: RegistryCall, entry: String): Edited =
    edit(source) { parsed =>
      registryCall(parsed.tree, call).flatMap(application =>
        if hasArgument(source, application, entry) then Right(Nil)
        else
          appendArgument(source, parsed.tokens, application, ScaffoldAnchor.Registry(call), entry)
      )
    }

  /** The 1-based line naming `declaration` in `source`, found by its TASTy symbol key
    * (`app.AppAccess$.AppScope`) and kind, or `None` unless exactly one declaration matches.
    */
  def declarationLine(source: String, declaration: ActualDeclaration): Option[Int] =
    val path = declaration.symbol.split('.').toList.map(_.stripSuffix("$"))
    parse(source).toOption.flatMap { parsed =>
      parsed.tree.collect(Function.unlift { (tree: Tree) =>
        declaredName(tree, declaration.kind)
          .filter(_ => declaredPath(tree) == path)
          .map(_.pos.startLine + 1)
      }) match
        case List(line) => Some(line)
        case _ => None
    }

  /** Lists the catalog's `EnumCopy[E]` given in `definitions`, declaring it first when the
    * catalog's object has none. An existing given matches only when it spells `enumPath`, with or
    * without the `app` package.
    */
  def addCopyEnum(source: String, enumPath: NonEmptyList[String]): Edited =
    val anchor = ScaffoldAnchor.Registry(RegistryCall.CopyDefinitions)
    val enumRef = enumPath.toList.mkString(".")
    edit(source) { parsed =>
      for
        (catalog, application) <- single(
          anchor,
          parsed.tree
            .collect { case value: Defn.Val =>
              registryApplication(value.rhs, RegistryCall.CopyDefinitions).map(value -> _)
            }
            .flatten
            .map((catalog, application) => catalog -> (catalog, application))
        )
        existingCopy = catalog.parent.toList
          .flatMap(_.children)
          .collectFirst {
            case declaration: Defn.GivenAlias
                if isEnumCopyOf(declaration.decltpe, enumPath.toList) =>
              declaration
          }
        name <- existingCopy match
          case None => freeCopyName(catalog, enumPath.last, anchor).map(ScalaIdentifier.render)
          case Some(copy) =>
            termName(copy.name)
              .map(ScalaIdentifier.render)
              .toRight(unsupported(anchor, source, copy))
        registration <-
          if hasArgument(source, application, name) then Right(Nil)
          else appendArgument(source, parsed.tokens, application, anchor, name)
      yield
        val indentation = lineIndentation(source, catalog.pos.start)
        val declaration = s"${indentation}given $name: EnumCopy[$enumRef] = enumCopy[$enumRef]"
        val copyDeclaration = Option.when(existingCopy.isEmpty)(
          blockAbove(source, parsed.tokens, catalog.pos.start, declaration)
        )
        copyDeclaration.toList ++ registration
    }

  /** `status`, or `statusCopy` when a sibling already takes `status`. */
  private def freeCopyName(
      catalog: Tree,
      enumName: String,
      anchor: ScaffoldAnchor
  ): Either[ScaffoldEditFailure, String] =
    val taken = catalog.parent.toList.flatMap(_.children).flatMap(declaredNames).toSet
    val derived = ScalaIdentifier.lowercaseFirst(enumName)
    List(derived, s"${derived}Copy")
      .find(name => !taken(name))
      .toRight(ScaffoldEditFailure.NameTaken(anchor, s"${derived}Copy"))

  private def declaredNames(statement: Tree): List[String] = statement match
    case value: Defn.Val => value.pats.flatMap(boundNames)
    case variable: Defn.Var => variable.pats.flatMap(boundNames)
    case definition: Defn.Class => List(definition.name.value)
    case definition: Defn.Enum => List(definition.name.value)
    case definition: Defn.Def => List(definition.name.value)
    case definition: Defn.Object => List(definition.name.value)
    case definition: Defn.GivenAlias => termName(definition.name).toList
    case definition: Defn.Given => termName(definition.name).toList
    case _ => Nil

  private def boundNames(pattern: Pat): List[String] =
    pattern.collect { case variable: Pat.Var => variable.name.value }

  private def termName(name: Name): Option[String] = name match
    case named: Term.Name => Some(named.value)
    case _ => None

  private final case class ParsedSource(tree: Source, tokens: Tokens)

  private final case class Patch(start: Int, end: Int, replacement: String)

  private object Patch:
    def insert(offset: Int, text: String): Patch = Patch(offset, offset, text)

    // Patches never overlap; later offsets go first so earlier ones stay valid.
    def applyAll(source: String, patches: List[Patch]): String =
      patches
        .sortBy(_.start)
        .reverse
        .foldLeft(source)((text, patch) =>
          text.substring(0, patch.start) + patch.replacement + text.substring(patch.end)
        )

  private enum SchemaDeclaration(val tree: Defn):
    case CaseClass(declaration: Defn.Class) extends SchemaDeclaration(declaration)
    case TypeAlias(declaration: Defn.Type) extends SchemaDeclaration(declaration)

  private final case class Parentheses(open: Token, close: Token)

  private enum TupleSpelling(val singletonOpen: String, val singletonClose: String):
    case Type extends TupleSpelling("Tuple1[", "]")
    case Value extends TupleSpelling("Tuple1(", ")")

  private enum TupleShape:
    case Empty(tree: Tree)
    case Singleton(tree: Tree, element: Tree)
    case Elements(elements: List[Tree])

  /** Applies the located patches and re-parses the result. */
  private def edit(source: String)(
      locate: ParsedSource => Either[ScaffoldEditFailure, List[Patch]]
  ): Edited =
    for
      parsed <- parse(source)
      patches <- locate(parsed)
      edited = Patch.applyAll(source, patches)
      _ <- parse(edited).left.map {
        case ScaffoldEditFailure.Unparseable(_, message) =>
          ScaffoldEditFailure.EditBrokeSource(message)
        case other => other
      }
    yield edited

  // scalameta throws on some malformed input instead of answering Parsed.Error.
  private def parse(source: String): Either[ScaffoldEditFailure, ParsedSource] =
    Try(dialects.Scala3(source).parse[Source]).toEither.left
      .map(crash => ScaffoldEditFailure.ParserCrashed(crash.toString))
      .flatMap {
        case Parsed.Success(tree) => Right(ParsedSource(tree, tree.tokens))
        case error: Parsed.Error =>
          Left(ScaffoldEditFailure.Unparseable(error.pos.startLine + 1, error.message))
      }

  private def schemaDeclaration(
      source: String,
      tree: Source
  ): Either[ScaffoldEditFailure, SchemaDeclaration] =
    val anchor = ScaffoldAnchor.SchemaDeclaration
    val candidates = tree.collect {
      case declaration: Defn.Class if declaration.name.value == "Schema" =>
        SchemaDeclaration.CaseClass(declaration)
      case declaration: Defn.Type if declaration.name.value == "Schema" =>
        SchemaDeclaration.TypeAlias(declaration)
    }
    candidates.filterNot(candidate => isNested(candidate.tree)) match
      case Nil =>
        candidates.headOption match
          case Some(nested) =>
            Left(unsupported(anchor, source, nested.tree))
          case None => Left(ScaffoldEditFailure.AnchorNotFound(anchor))
      case topLevel => single(anchor, topLevel.map(candidate => candidate.tree -> candidate))

  @tailrec
  private def isNested(tree: Tree): Boolean = tree.parent match
    case Some(_: Template | _: Term.Block) => true
    case Some(parent) => isNested(parent)
    case None => false

  private def appMainObject(
      tree: Source,
      anchor: ScaffoldAnchor
  ): Either[ScaffoldEditFailure, Defn.Object] =
    single(
      anchor,
      tree.collect {
        case appMain: Defn.Object if appMain.name.value == "AppMain" && !isNested(appMain) =>
          appMain -> appMain
      }
    )

  private def registryCall(
      tree: Source,
      call: RegistryCall
  ): Either[ScaffoldEditFailure, Term.Apply] =
    single(
      ScaffoldAnchor.Registry(call),
      tree
        .collect { case term: Term.Apply => registryApplication(term, call) }
        .flatten
        .map(application => application -> application)
    )

  /** Exactly one candidate, each paired with the tree that locates it. */
  private def single[Candidate](
      anchor: ScaffoldAnchor,
      candidates: List[(Tree, Candidate)]
  ): Either[ScaffoldEditFailure, Candidate] = candidates match
    case List((_, only)) => Right(only)
    case Nil => Left(ScaffoldEditFailure.AnchorNotFound(anchor))
    case first :: rest =>
      Left(
        ScaffoldEditFailure.AmbiguousAnchor(
          anchor,
          NonEmptyList(first, rest).map((tree, _) => tree.pos.startLine + 1)
        )
      )

  private def registryApplication(term: Term, call: RegistryCall): Option[Term.Apply] =
    @tailrec
    def isCallee(function: Term): Boolean = function match
      case applied: Term.ApplyType => isCallee(applied.fun)
      case selection: Term.Select =>
        selection.name.value == call.method && (selection.qual match
          case owner: Term.Name => owner.value == call.owner
          case _ => false)
      case _ => false
    term match
      case application: Term.Apply if isCallee(application.fun) => Some(application)
      case _ => None

  private def isEnumCopyOf(declaredType: Type, enumPath: List[String]): Boolean =
    declaredType match
      case applied: Type.Apply =>
        hasName(applied.tpe, "EnumCopy") && (applied.argClause.values match
          case List(argument) =>
            typePath(argument).exists(path => path == enumPath || path == "app" :: enumPath)
          case _ => false)
      case _ => false

  private def declaredPath(tree: Tree): List[String] =
    (tree :: ancestors(tree)).reverse.flatMap {
      case pkg: Pkg => termPath(pkg.ref).getOrElse(Nil)
      case declaration: Defn.Object => List(declaration.name.value)
      case declaration: Defn.Class => List(declaration.name.value)
      case declaration: Defn.Trait => List(declaration.name.value)
      case declaration: Defn.Enum => List(declaration.name.value)
      case _ => Nil
    }

  private def declaredName(tree: Tree, kind: DeclarationKind): Option[Name] =
    (tree, kind) match
      case (declaration: Defn.Object, DeclarationKind.Object) => Some(declaration.name)
      case (declaration: Defn.Enum, DeclarationKind.Enum) => Some(declaration.name)
      case (declaration: Defn.Class, DeclarationKind.CaseClass | DeclarationKind.Class) =>
        Some(declaration.name)
      case _ => None

  private def ancestors(tree: Tree): List[Tree] =
    tree.parent.toList.flatMap(parent => parent :: ancestors(parent))

  private def typePath(tpe: Type): Option[List[String]] = tpe match
    case name: Type.Name => Some(List(name.value))
    case selection: Type.Select => termPath(selection.qual).map(_ :+ selection.name.value)
    case _ => None

  private def termPath(term: Term): Option[List[String]] = term match
    case name: Term.Name => Some(List(name.value))
    case selection: Term.Select => termPath(selection.qual).map(_ :+ selection.name.value)
    case _ => None

  private def typeTuple(tpe: Type): Option[TupleShape] = tpe match
    case name: Type.Name if name.value == "EmptyTuple" => Some(TupleShape.Empty(name))
    case applied: Type.Apply if hasName(applied.tpe, "Tuple1") =>
      applied.argClause.values match
        case List(element) => Some(TupleShape.Singleton(applied, element))
        case _ => None
    case tuple: Type.Tuple => Some(TupleShape.Elements(tuple.args))
    case _ => None

  private def termTuple(term: Term): Option[TupleShape] = term match
    case name: Term.Name if name.value == "EmptyTuple" => Some(TupleShape.Empty(name))
    case applied: Term.Apply if hasName(applied.fun, "Tuple1") =>
      applied.argClause.values match
        case List(element) => Some(TupleShape.Singleton(applied, element))
        case _ => None
    case tuple: Term.Tuple => Some(TupleShape.Elements(tuple.args))
    case _ => None

  private def hasName(tree: Tree, name: String): Boolean = tree match
    case typeName: Type.Name => typeName.value == name
    case selection: Type.Select => selection.name.value == name
    case termName: Term.Name => termName.value == name
    case _ => false

  private def isVariable(pattern: Pat, name: String): Boolean = pattern match
    case variable: Pat.Var => variable.name.value == name
    case _ => false

  private def missingElements(
      source: String,
      shape: TupleShape,
      additions: List[String]
  ): List[String] =
    val present = (shape match
      case TupleShape.Empty(_) => Nil
      case TupleShape.Singleton(_, element) => List(element)
      case TupleShape.Elements(elements) => elements
    ).map(element => withoutWhitespace(sourceOf(source, element))).toSet
    additions.distinct.filterNot(addition => present(withoutWhitespace(addition)))

  /** Comments around the tuple's elements stay where they are. */
  private def extendTuple(
      tokens: Tokens,
      shape: TupleShape,
      additions: List[String],
      spelling: TupleSpelling
  ): List[Patch] =
    val addition = additions.mkString(", ")
    shape match
      case TupleShape.Empty(tree) =>
        val rendered = additions match
          case List(single) => s"${spelling.singletonOpen}$single${spelling.singletonClose}"
          case _ => additions.mkString("(", ", ", ")")
        List(Patch(tree.pos.start, tree.pos.end, rendered))
      case TupleShape.Singleton(tree, element) =>
        val closeStart = tree.pos.end - 1
        val opening = Patch(tree.pos.start, element.pos.start, "(")
        if element.pos.end == closeStart then
          List(opening, Patch(element.pos.end, tree.pos.end, s", $addition)"))
        else
          List(
            opening,
            Patch.insert(element.pos.end, s", $addition"),
            Patch(closeStart, tree.pos.end, ")")
          )
      case TupleShape.Elements(elements) =>
        val last = elements.last
        nextCodeToken(tokens, last.pos.end) match
          case Some(comma: Token.Comma) => List(Patch.insert(comma.end, s" $addition"))
          case _ => List(Patch.insert(last.pos.end, s", $addition"))

  private def appendArgument(
      source: String,
      tokens: Tokens,
      application: Term.Apply,
      anchor: ScaffoldAnchor,
      entry: String
  ): Either[ScaffoldEditFailure, List[Patch]] =
    nextCodeToken(tokens, application.fun.pos.end)
      .filter(_.is[Token.LeftParen])
      .flatMap(open => matchingClose(tokens, open).map(Parentheses(open, _)))
      .filter(_.close.end == application.pos.end)
      .toRight(unsupported(anchor, source, application))
      .map { parentheses =>
        val closeStart = parentheses.close.start
        val end = contentEnd(source, parentheses)
        val layout = entryLayout(source, parentheses, entry)
        application.argClause.values.lastOption match
          case Some(last) if !nextCodeToken(tokens, last.pos.end).exists(_.is[Token.Comma]) =>
            if end == last.pos.end then List(Patch(end, closeStart, "," + layout))
            else List(Patch.insert(last.pos.end, ","), Patch(end, closeStart, layout))
          case _ => List(Patch(end, closeStart, layout))
      }

  /** One entry per line, one step past the line that opens the parentheses. */
  private def entryLayout(source: String, parentheses: Parentheses, entry: String): String =
    val baseIndent = lineIndentation(source, parentheses.open.start)
    val indentedEntry = entry.linesIterator.map(line => s"$baseIndent  $line").mkString("\n")
    s"\n$indentedEntry\n$baseIndent"

  private def contentEnd(source: String, parentheses: Parentheses): Int =
    source.substring(0, parentheses.close.start).stripTrailing.length

  private def isBlank(source: String, parentheses: Parentheses): Boolean =
    source.substring(parentheses.open.end, parentheses.close.start).isBlank

  private def hasArgument(source: String, application: Term.Apply, entry: String): Boolean =
    val entryCode =
      withoutWhitespace(entry.linesIterator.filterNot(_.trim.startsWith("//")).mkString)
    application.argClause.values.exists(argument =>
      withoutWhitespace(sourceOf(source, argument)) == entryCode
    )

  private def withoutWhitespace(text: String): String = text.filterNot(_.isWhitespace)

  private def parenthesesAfter(tokens: Tokens, offset: Int): Option[Parentheses] =
    for
      open <- tokens.find(token => token.start >= offset && token.is[Token.LeftParen])
      close <- matchingClose(tokens, open)
    yield Parentheses(open, close)

  private def matchingClose(tokens: Tokens, open: Token): Option[Token] =
    tokens
      .filter(token => token.start >= open.start)
      .scanLeft((0, Option.empty[Token])) { case ((depth, _), token) =>
        token match
          case _: Token.LeftParen => (depth + 1, None)
          case close: Token.RightParen => (depth - 1, Option.when(depth == 1)(close))
          case _ => (depth, None)
      }
      .collectFirst { case (_, Some(close)) => close }

  private def nextCodeToken(tokens: Tokens, offset: Int): Option[Token] =
    tokens.find(token => token.start >= offset && !token.is[Token.Trivia])

  private def sourceOf(source: String, tree: Tree): String =
    source.substring(tree.pos.start, tree.pos.end)

  private def unsupported(
      anchor: ScaffoldAnchor,
      source: String,
      tree: Tree
  ): ScaffoldEditFailure =
    ScaffoldEditFailure.UnsupportedShape(anchor, sourceOf(source, tree))

  private def lineIndentation(source: String, offset: Int): String =
    source.substring(source.lastIndexOf('\n', offset - 1) + 1).takeWhile(" \t".contains(_))

  /** Puts `text` above the declaration and the comments attached to it. */
  private def blockAbove(
      source: String,
      tokens: Tokens,
      declarationStart: Int,
      text: String
  ): Patch =
    val lineStart = attachedCommentStart(source, tokens, declarationStart)
    val prefixEnd = source.substring(0, lineStart).stripTrailing.length
    val separator = if prefixEnd == 0 then "" else "\n\n"
    Patch(prefixEnd, lineStart, s"$separator$text\n\n")

  // A comment attaches when only whitespace and one line break separate them.
  private def attachedCommentStart(source: String, tokens: Tokens, offset: Int): Int =
    def lineStart(at: Int): Int = source.lastIndexOf('\n', at - 1) + 1
    @tailrec
    def startOfBlock(start: Int): Int =
      tokens.reverseIterator.find(token => token.end <= start && !token.is[Token.Whitespace]) match
        case Some(comment: Token.Comment)
            if source.substring(comment.end, start).count(_ == '\n') <= 1 &&
              source.substring(lineStart(comment.start), comment.start).isBlank =>
          startOfBlock(comment.start)
        case _ => start
    lineStart(startOfBlock(offset))
