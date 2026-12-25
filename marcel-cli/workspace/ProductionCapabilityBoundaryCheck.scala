package marcel.cli.workspace

import marcel.cli.report.*
import scala.meta.*
import scala.meta.tokens.Token

/** Production code gets only its framework-owned capability and never sits in the framework's
  * package.
  */
object ProductionCapabilityBoundaryCheck:

  val Code = InspectionCode.ProductionCapabilityBoundary

  private val TestGrant = "TestOnlyEffectCapabilities"
  private val FrameworkPackage = "marcel"

  def inspect(workspace: WorkspaceLayout): List[Diagnostic] =
    val sourcePaths = SourceRoot.application.flatMap(root =>
      workspace.scalaSources(root).map(workspace.relativePath)
    )
    (sourcePaths :+ WorkspaceLayout.ProjectFile).flatMap(path =>
      workspace
        .read(path)
        .toList
        .flatMap(text => violations(text).map(violation => diagnostic(path, violation)))
    )

  private[workspace] enum Violation(val line: Int):
    case TestGrantMentioned(override val line: Int) extends Violation(line)
    case FrameworkPackageDeclared(override val line: Int) extends Violation(line)

  private def violations(text: String): List[Violation] =
    dialects.Scala3(text).tokenize.toOption match
      case Some(tokens) => tokenViolations(tokens)
      case None => lineViolations(text)

  private def tokenViolations(tokens: Tokens): List[Violation] =
    val significant = tokens.filterNot(isTrivia)
    significant
      .zip(significant.drop(1).map(Some(_)) :+ None)
      .collect {
        case (identifier: Token.Ident, _) if identifier.value == TestGrant =>
          Violation.TestGrantMentioned(lineOf(identifier))
        case (keyword: Token.KwPackage, Some(name: Token.Ident))
            if name.value == FrameworkPackage =>
          Violation.FrameworkPackageDeclared(lineOf(keyword))
      }
      .toList

  // Source the lexer rejects cannot compile, but must still be checked.
  private[workspace] def lineViolations(text: String): List[Violation] =
    text.linesIterator.zipWithIndex.flatMap { (line, index) =>
      val isTestGrantMentioned = line.contains(TestGrant)
      val isFrameworkPackageDeclared = declaresFrameworkPackage(line.trim)
      List(
        Option.when(isTestGrantMentioned)(Violation.TestGrantMentioned(index + 1)),
        Option.when(isFrameworkPackageDeclared)(Violation.FrameworkPackageDeclared(index + 1))
      ).flatten
    }.toList

  private def declaresFrameworkPackage(trimmedLine: String): Boolean =
    trimmedLine.startsWith("package ") && {
      val packageName = trimmedLine.drop("package ".length).trim
      packageName.startsWith(FrameworkPackage) &&
      !packageName.drop(FrameworkPackage.length).headOption.exists(Character.isJavaIdentifierPart)
    }

  private def isTrivia(token: Token): Boolean =
    token.is[Token.Trivia] || token.is[Token.BOF] || token.is[Token.EOF]

  private def lineOf(token: Token): Int = token.pos.startLine + 1

  private def diagnostic(path: String, violation: Violation): Diagnostic =
    val (message, hint) = violation match
      case Violation.TestGrantMentioned(_) =>
        (
          s"${path} uses $TestGrant, which only tests under test/ and test-js/ may import",
          "Remove it from production code: handlers receive only their framework-owned capability."
        )
      case Violation.FrameworkPackageDeclared(_) =>
        (
          s"${path} declares a package under `$FrameworkPackage`, which belongs to the framework",
          "Move the file to the app's own package; an app never declares sources in `marcel`."
        )
    Diagnostic(
      Code,
      path,
      message,
      hint = Some(hint),
      source = Some(SourceLocation(path, violation.line))
    )
