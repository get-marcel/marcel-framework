package marcel.cli.dev

import cats.data.NonEmptyList
import marcel.cli.compile.ScalaCliCompiler

/** The part of a build tool's output that explains a failure. */
object CompilerLog:
  private val FallbackLines = 40

  /** The compiler's own findings, or the end of the output when it has none. */
  def findings(output: String): String =
    val lines = ScalaCliCompiler.stripAnsiEscapes(output).linesIterator.toList
    val reported = lines.filter(line => line.startsWith("[error]") || line.startsWith("[warn]"))
    (if reported.nonEmpty then reported else lines.takeRight(FallbackLines)).mkString("\n")

  /** Drops the page's findings when the server's repeat them all. */
  def withoutRepeats(problems: NonEmptyList[DevProblem]): NonEmptyList[DevProblem] =
    val serverLines = problems
      .filter(_.step == DevStep.CompileServer)
      .flatMap(_.output.linesIterator)
      .toSet
    def isRepeat(problem: DevProblem): Boolean =
      problem.step == DevStep.BuildPage && serverLines.nonEmpty &&
        problem.output.linesIterator.forall(serverLines)
    NonEmptyList.fromList(problems.filterNot(isRepeat)).getOrElse(problems)
