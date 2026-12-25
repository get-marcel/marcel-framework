package marcel.cli.inspection.rules

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import marcel.cli.inspection.tasty.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import scala.quoted.Quotes
import scala.util.matching.Regex

/** Warns on domain writes outside aggregate services. */
object DomainWriteRule:
  val Code = InspectionCode.DirectDomainWriteOutsideService

  private val Message =
    "domain draft write appears outside jvm/services while an aggregate service exists"

  private val Hint =
    "Reuse the owning <Root>Service. If this is deliberately service-free framework CRUD or a " +
      "mechanical migration backfill, keep it explicit and let review dismiss this advisory."

  private val ServicesDirectory = SourceRoot.Jvm.subdirectory("services")

  private val DraftWrite: Regex =
    raw"\b([A-Z][A-Za-z0-9_]*)\.(create|update)\s*\(|\b(EventDraft)\.(?:createEntity|updateEntity|deleteEntity)(?:\[[^]]+\])?\s*\(".r

  /** Scanner state preserves offsets and newlines while masking text. */
  private enum EraseState:
    case Code
    case LineComment
    case BlockComment(depth: Int)
    case Quoted(active: Char, isEscaped: Boolean)

  private final case class EraseStep(
      rendered: String,
      nextState: EraseState,
      charactersConsumed: Int = 1
  )

  private def diagnostic(location: SourceLocation): Diagnostic =
    Diagnostic(Code, location.file, Message, hint = Some(Hint), source = Some(location))

  /** Symbol-based JVM inspection; only resolved framework writes count. */
  private[cli] final class Collector(workspace: WorkspaceLayout, sources: WorkspaceSources)
      extends TastyPass[List[Diagnostic]](sources, Nil):

    protected def read(using quotes: Quotes)(tasty: WorkspaceTasty[quotes.type]): List[Diagnostic] =
      import quotes.reflect.*

      def isMigration(tree: Tree): Boolean = tree match
        case definition: ClassDef =>
          tasty.framework.isClassDerivedFromAny(definition.symbol, Set(FrameworkMarker.Migration))
        case _ => false

      def writeOutsideServices(tree: Tree): Option[SourceLocation] = tree match
        case _: Ident | _: Select
            if tree.pos.start >= 0 && tree.symbol.exists &&
              FrameworkTypes.DomainWriteForms(tree.symbol.fullName) =>
          tasty.sources
            .location(tree.pos)
            .filter(location =>
              SourceRoot.Jvm.contains(location) &&
                !location.file.startsWith(ServicesDirectory)
            )
        case _ => None

      if !hasServiceLayer(workspace) then Nil
      else
        tasty.trees
          .flatMap(tree =>
            TreeSearch.collectPruned(tree)(!isMigration(_))(writeOutsideServices(_).toList)
          )
          .distinct
          .sortBy(location => (location.file, location.line))
          .map(diagnostic)

  /** The compile-free pass masks comments/strings and finds migrations. */
  def inspect(workspace: WorkspaceLayout): List[Diagnostic] =
    if !hasServiceLayer(workspace) then Nil
    else
      val services = workspace.resolve(ServicesDirectory)
      workspace
        .scalaSources(SourceRoot.Jvm)
        .filterNot(_.startsWith(services))
        .flatMap(path => inspectFile(workspace, path))

  private def hasServiceLayer(workspace: WorkspaceLayout): Boolean =
    WorkspaceLayout
      .filesUnder(workspace.resolve(ServicesDirectory))
      .exists(_.getFileName.toString.endsWith("Service.scala"))

  private def inspectFile(workspace: WorkspaceLayout, path: Path): List[Diagnostic] =
    val source = Files.readString(path, StandardCharsets.UTF_8)
    val code = eraseCommentsAndStrings(source)
    if isMigrationSource(path, code) then Nil
    else
      DraftWrite
        .findAllMatchIn(code)
        .filterNot { found =>
          val receiver = Option(found.group(1)).orElse(Option(found.group(3))).getOrElse("")
          receiver.endsWith("Service") || receiver.endsWith("Repository")
        }
        .map { found =>
          val line = code.substring(0, found.start).count(_ == '\n') + 1
          diagnostic(SourceLocation(workspace.relativePath(path), line))
        }
        .toList

  private def isMigrationSource(path: Path, code: String): Boolean =
    path.getFileName.toString.toLowerCase.contains("migration") ||
      raw"\bextends\s+Migration(?:\s*\[|\s*\()".r.findFirstIn(code).nonEmpty

  /** Masks comments and strings while preserving offsets. */
  private[cli] def eraseCommentsAndStrings(source: String): String =
    val out = new StringBuilder(source.length)
    var index = 0
    var state: EraseState = EraseState.Code
    while index < source.length do
      val step = eraseStep(source, index, state)
      out.append(step.rendered)
      state = step.nextState
      index += step.charactersConsumed
    out.result()

  private def eraseStep(
      source: String,
      index: Int,
      state: EraseState
  ): EraseStep =
    val char = source.charAt(index)
    val next = Option.when(index + 1 < source.length)(source.charAt(index + 1))
    state match
      case EraseState.Code => eraseCodeCharacter(char, next)
      case EraseState.LineComment => eraseLineCommentCharacter(char)
      case EraseState.BlockComment(depth) => eraseBlockCommentCharacter(char, next, depth)
      case EraseState.Quoted(active, isEscaped) =>
        eraseQuotedCharacter(char, active, isEscaped)

  private def eraseCodeCharacter(
      char: Char,
      next: Option[Char]
  ): EraseStep =
    if char == '/' && next.contains('/') then
      EraseStep("  ", EraseState.LineComment, charactersConsumed = 2)
    else if char == '/' && next.contains('*') then
      EraseStep("  ", EraseState.BlockComment(depth = 1), charactersConsumed = 2)
    else if char == '"' || char == '\'' then
      EraseStep(" ", EraseState.Quoted(char, isEscaped = false))
    else EraseStep(char.toString, EraseState.Code)

  private def eraseLineCommentCharacter(char: Char): EraseStep =
    if char == '\n' then EraseStep("\n", EraseState.Code)
    else EraseStep(" ", EraseState.LineComment)

  private def eraseBlockCommentCharacter(
      char: Char,
      next: Option[Char],
      depth: Int
  ): EraseStep =
    if char == '/' && next.contains('*') then
      EraseStep("  ", EraseState.BlockComment(depth + 1), charactersConsumed = 2)
    else if char == '*' && next.contains('/') then
      val nextState =
        if depth == 1 then EraseState.Code else EraseState.BlockComment(depth - 1)
      EraseStep("  ", nextState, charactersConsumed = 2)
    else
      val rendered = if char == '\n' then "\n" else " "
      EraseStep(rendered, EraseState.BlockComment(depth))

  private def eraseQuotedCharacter(
      char: Char,
      activeQuote: Char,
      isEscaped: Boolean
  ): EraseStep =
    val rendered = if char == '\n' then "\n" else " "
    val nextState =
      if isEscaped then EraseState.Quoted(activeQuote, isEscaped = false)
      else if char == '\\' then EraseState.Quoted(activeQuote, isEscaped = true)
      else if char == activeQuote then EraseState.Code
      else EraseState.Quoted(activeQuote, isEscaped = false)
    EraseStep(rendered, nextState)
