import java.io.File
import java.io.PrintWriter
import java.util.Locale
import scoverage.domain.MeasuredClass
import scala.xml.{Group, Node}
import scoverage.reporter.{CoverageAggregator, CoberturaXmlWriter, ScoverageXmlWriter}

@main def genCoverageReport(dataDir: String, sourceRoot: String, outputDir: String): Unit =
  val root = new File(sourceRoot)
  val out = new File(outputDir)
  out.mkdirs()

  val dataDirs = Option(new File(dataDir).listFiles).toSeq.flatten.filter(_.isDirectory)
  CoverageAggregator.aggregate(dataDirs, root) match
    case None =>
      System.err.println(
        s"No coverage data found under $dataDir — was MARCEL_COVERAGE_OUT set on the test run?"
      )
      sys.exit(1)
    case Some(coverage) =>
      new SourceFileCoberturaXmlWriter(root, out).write(coverage)
      new ScoverageXmlWriter(root, out, false, None).write(coverage)

      // CI reads this summary without parsing the full XML reports.
      val summaryJson =
        s"""{
           |  "statementsCovered": ${coverage.invokedStatementCount},
           |  "statementsTotal": ${coverage.statementCount},
           |  "statementPct": ${coverage.statementCoveragePercent},
           |  "branchesCovered": ${coverage.invokedBranchesCount},
           |  "branchesTotal": ${coverage.branchCount},
           |  "branchPct": ${coverage.branchCoveragePercent}
           |}
           |""".stripMargin
      val writer = new PrintWriter(new File(out, "summary.json"))
      try writer.write(summaryJson)
      finally writer.close()

      println(
        String.format(
          Locale.US,
          "Statement coverage: %.2f%% (%d/%d)",
          coverage.statementCoveragePercent,
          coverage.invokedStatementCount,
          coverage.statementCount
        )
      )
      println(
        String.format(
          Locale.US,
          "Branch coverage: %.2f%% (%d/%d)",
          coverage.branchCoveragePercent,
          coverage.invokedBranchesCount,
          coverage.branchCount
        )
      )
      println(s"Reports written to $outputDir")

/** Keeps same-named anonymous classes from assigning lines to another source file. */
class SourceFileCoberturaXmlWriter(root: File, out: File)
    extends CoberturaXmlWriter(root, out, None):
  override def klass(measuredClass: MeasuredClass): Node =
    Group(measuredClass.statements.groupBy(_.source).toSeq.sortBy(_._1).map {
      case (_, statements) => super.klass(MeasuredClass(measuredClass.fullClassName, statements))
    })
