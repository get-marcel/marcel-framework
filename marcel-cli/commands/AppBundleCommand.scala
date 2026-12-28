package marcel.cli.commands

import io.circe.parser.decode
import marcel.cli.compile.*
import marcel.cli.inspection.{AppInspection, InspectingCommand, InspectionFailure}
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
      _ <- ScalaCliCompiler
        .withCompiled(workspace, Platform.ScalaJs)(linkAndWrite(workspace, linker, _))
        .left
        .map(AppInspection.compileFailure(Platform.ScalaJs, _).report(InspectingCommand.Bundle))
        .flatten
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

  private def linkAndWrite(
      workspace: WorkspaceLayout,
      linker: PageLinker,
      page: ScalaCliCompiler.Output
  ): Either[ContractReport, Unit] =
    val linkDirectory = workspace.compileOutputs.resolve(s"linked-${UUID.randomUUID}")
    try
      linker
        .link(page.classpath, linkDirectory)
        .left
        .map(
          InspectionFailure.AppDoesNotCompile(Platform.ScalaJs, _).report(InspectingCommand.Bundle)
        )
        .flatMap(ReleasePage.write(workspace, _).left.map(ContractReport.toolError))
    finally ScalaCliCompiler.cleanupBestEffort(linkDirectory)
