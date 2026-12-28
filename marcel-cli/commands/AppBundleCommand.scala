package marcel.cli.commands

import io.circe.parser.decode
import marcel.cli.compile.*
import marcel.cli.page.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import marcel.runtime.publication.ShellAsset

import java.nio.file.{Files, StandardCopyOption}
import scala.util.control.NonFatal

/** `marcel app bundle`: the page as a build publishes it. */
object AppBundleCommand:
  private val JsProjectFile = s"${SourceRoot.Js.directory}/project.scala"
  private val HeaderDirective = "//> using jsHeader "

  // Chrome reads this only on the first line, and compiles off the main thread.
  private val CompileHint = "//# allFunctionsCalledOnLoad\n"

  /** Writes `web/app.js` and the Brotli copy of each shell asset that `web/` holds. */
  def run(workspace: WorkspaceLayout): ContractReport =
    val bundled = for
      license <- licenseHeader(workspace).left.map(ContractReport.toolError)
      linked <- ScalaCliCompiler
        .withCompiled(workspace, Platform.ScalaJs)(link(workspace, license, _))
        .left
        .map(compileFailure)
      _ <- linked.left.map(ContractReport.toolError)
      _ <- compress(workspace).left.map(ContractReport.toolError)
    yield ContractReport(status = ReportStatus.Clean)
    bundled.merge

  // The linker ignores the app's jsHeader directive.
  private def licenseHeader(workspace: WorkspaceLayout): Either[String, String] =
    for
      project <- workspace
        .read(JsProjectFile)
        .toRight(s"${workspace.root} is not a Marcel app: it has no $JsProjectFile")
      directive <- project.linesIterator
        .find(_.startsWith(HeaderDirective))
        .toRight(s"$JsProjectFile has no jsHeader")
      license <- decode[String](directive.stripPrefix(HeaderDirective)).left
        .map(error => s"$JsProjectFile has a bad jsHeader: ${error.getMessage}")
    yield license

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

  private def link(
      workspace: WorkspaceLayout,
      license: String,
      page: ScalaCliCompiler.Output
  ): Either[String, Unit] =
    val linkDirectory = Files.createTempDirectory("marcel-app-bundle-")
    try
      PageLinker(PageLinker.releaseConfig(CompileHint + license), "marcel build", largerHeap = "4g")
        .link(page.classpath, linkDirectory)
        .map { script =>
          val target = workspace.resolve(WorkspaceLayout.webFile(ShellAsset.AppJs.fileName))
          val web = Files.createDirectories(target.getParent)
          BrotliCopy.deleteAll(web)
          val _ = Files.copy(script, target, StandardCopyOption.REPLACE_EXISTING)
        }
    finally ScalaCliCompiler.cleanupBestEffort(linkDirectory)

  private def compress(workspace: WorkspaceLayout): Either[String, Unit] =
    val web = workspace.resolve(WorkspaceLayout.webFile(ShellAsset.AppJs.fileName)).getParent
    try Right(BrotliCopy.writeAll(web))
    catch
      case NonFatal(error) => Left(s"compressing the page failed: $error")
      case error: UnsatisfiedLinkError => Left(s"Brotli does not run on this machine: $error")
