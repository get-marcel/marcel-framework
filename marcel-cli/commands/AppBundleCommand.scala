package marcel.cli.commands

import io.circe.parser.decode
import marcel.cli.compile.*
import marcel.cli.page.*
import marcel.cli.report.*
import marcel.cli.workspace.*

import java.util.UUID

/** `marcel app bundle`: the page as a build publishes it. */
object AppBundleCommand:
  private val JsProjectFile = s"${SourceRoot.Js.directory}/project.scala"
  private val HeaderDirective = "//> using jsHeader "

  /** Writes `web/app.js` and the Brotli copy of each shell asset that `web/` holds. */
  def run(workspace: WorkspaceLayout): ContractReport =
    val bundled = for
      linker <- linkerWithLicense(workspace).left.map(ContractReport.toolError)
      written <- ScalaCliCompiler
        .withCompiled(workspace, Platform.ScalaJs)(linkAndWrite(workspace, linker, _))
        .left
        .map(compileFailure)
      _ <- written.left.map(ContractReport.toolError)
    yield ContractReport(status = ReportStatus.Clean)
    bundled.merge

  // The linker ignores the app's jsHeader directive.
  private def linkerWithLicense(workspace: WorkspaceLayout): Either[String, PageLinker] =
    for
      project <- workspace
        .read(JsProjectFile)
        .toRight(s"${workspace.root} is not a Marcel app: it has no $JsProjectFile")
      directive <- project.linesIterator
        .find(_.startsWith(HeaderDirective))
        .toRight(s"$JsProjectFile has no jsHeader")
      license <- decode[String](directive.stripPrefix(HeaderDirective)).left
        .map(error => s"$JsProjectFile has a bad jsHeader: ${error.getMessage}")
      linker <- PageLinker
        .forRelease(license)
        .left
        .map(reason => s"$JsProjectFile has a bad jsHeader: $reason")
    yield linker

  private def compileFailure(failure: ScalaCliCompiler.Failure): ContractReport = failure match
    case ScalaCliCompiler.Failure.SourcesRejected(log) =>
      ContractReport(
        status = ReportStatus.CompileError,
        issues = List(
          Diagnostic(
            InspectionCode.PageCompileFailed,
            Platform.ScalaJs.cliName,
            "the page does not compile"
          )
        ),
        compilerOutput = Some(log)
      )
    case ScalaCliCompiler.Failure.DestinationUnavailable(reason) =>
      ContractReport.toolError(s"the page could not be compiled: $reason")
    case ScalaCliCompiler.Failure.CompilerUnavailable(reason) =>
      ContractReport.toolError(s"the page could not be compiled: $reason")

  private def linkAndWrite(
      workspace: WorkspaceLayout,
      linker: PageLinker,
      page: ScalaCliCompiler.Output
  ): Either[String, Unit] =
    val linkDirectory = workspace.compileOutputs.resolve(s"linked-${UUID.randomUUID}")
    try
      linker
        .link(page.classpath, linkDirectory)
        .flatMap(ReleasePage.write(workspace, _))
    finally ScalaCliCompiler.cleanupBestEffort(linkDirectory)
