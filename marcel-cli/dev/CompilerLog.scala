package marcel.cli.dev

import cats.data.NonEmptyList
import marcel.cli.compile.ScalaCliCompiler
import marcel.cli.workspace.WorkspaceLayout

/** The part of a build tool's output that explains a failure. */
object CompilerLog:
  private val FallbackLines = 40
  private val SourcePositions = List(".scala:", ".java:")

  /** The compiler's own findings, or the end of the output when it has none. */
  def findings(output: String): String =
    val lines = plainLines(output)
    val reported = lines.filter(line => line.startsWith("[error]") || line.startsWith("[warn]"))
    (if reported.nonEmpty then reported else lines.takeRight(FallbackLines)).mkString("\n")

  /** Whether a finding is in the app's own code. A failed download names a `project.scala`, which
    * the framework writes.
    */
  def blamesSource(output: String): Boolean =
    plainLines(output).exists(line =>
      line.startsWith("[error]") && !line.contains(s"${WorkspaceLayout.ProjectFile}:") &&
        SourcePositions.exists(line.contains)
    )

  private def plainLines(output: String): List[String] =
    ScalaCliCompiler.stripAnsiEscapes(output).linesIterator.toList

  /** Drops equal problems, and the page's findings when the server's repeat them all. */
  def withoutRepeats(problems: NonEmptyList[DevProblem]): NonEmptyList[DevProblem] =
    val serverLines = problems
      .filter(_.step == DevStep.CompileServer)
      .flatMap(_.output.linesIterator)
      .toSet
    def isRepeat(problem: DevProblem): Boolean =
      problem.step == DevStep.BuildPage && serverLines.nonEmpty &&
        problem.output.linesIterator.forall(serverLines)
    NonEmptyList.fromList(problems.toList.distinct.filterNot(isRepeat)).getOrElse(problems)
