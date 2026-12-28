package marcel.cli.inspection

import cats.data.NonEmptyList
import cats.syntax.all.*
import marcel.cli.compile.*
import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.readers.*
import marcel.cli.inspection.rules.*
import marcel.cli.inspection.tasty.*
import marcel.cli.report.*
import marcel.cli.workspace.*

import scala.collection.mutable
import scala.quoted.Quotes
import scala.tasty.inspector.{Inspector, Tasty, TastyInspector}
import scala.util.control.NonFatal

enum InspectionPass:
  case ContractInventory, ApiCardFacts, EffectBoundary, DomainWrites, FrontendBoundary, PublicPages

enum InspectionStage:
  case VersionCheck
  case Compilation(platform: Platform)
  case TastyReading(platform: Platform)
  case Pass(platform: Platform, pass: InspectionPass)

enum InspectingCommand(val compileFailedCode: InspectionCode):
  case Contract extends InspectingCommand(InspectionCode.ContractCompileFailed)
  case ApiCard extends InspectingCommand(InspectionCode.ApiCardCompileFailed)
  case Bundle extends InspectingCommand(InspectionCode.PageCompileFailed)

enum InspectionFailure:
  case AppDoesNotCompile(platform: Platform, log: String)
  case InspectorIncompatible(appScala: String, cliScala: String)
  case ToolFailed(stage: InspectionStage, reason: String)
  case UndecodableCalls(
      platform: Platform,
      pass: InspectionPass,
      faults: NonEmptyList[InspectorFault]
  )

  def report(command: InspectingCommand): ContractReport = this match
    case AppDoesNotCompile(platform, log) =>
      ContractReport(
        status = ReportStatus.CompileError,
        issues = List(
          Diagnostic(
            command.compileFailedCode,
            platform.cliName,
            s"${platform.cliName} compilation failed"
          )
        ),
        compilerOutput = Some(log)
      )
    case InspectorIncompatible(appScala, cliScala) =>
      ContractReport.toolError(
        s"App Scala $appScala is incompatible with the TASTy inspector $cliScala; " +
          "use the same Scala major.minor line."
      )
    case ToolFailed(stage, reason) =>
      val failedStep = stage match
        case InspectionStage.VersionCheck => "the Scala version check could not read project.scala"
        case InspectionStage.Compilation(platform) =>
          s"${platform.cliName} compilation could not run"
        case InspectionStage.TastyReading(platform) => s"${platform.cliName} TASTy reading failed"
        case InspectionStage.Pass(platform, pass) => passFailed(platform, pass)
      ContractReport.toolError(s"$failedStep: $reason")
    case UndecodableCalls(platform, pass, faults) =>
      ContractReport.toolError(s"${passFailed(platform, pass)}: ${inspectorFaultReason(faults)}")

  private def passFailed(platform: Platform, pass: InspectionPass): String =
    s"$pass inspection of ${platform.cliName} TASTy failed"

  private def inspectorFaultReason(faults: NonEmptyList[InspectorFault]): String =
    val calls = faults.toList.map { fault =>
      val parameter = fault.error.parameter
      val problem = fault.error match
        case CallDecodeError.NotDeclared(_) =>
          "the method declares no such parameter, " +
            "so the inspector may not match the framework the app compiles against"
        case CallDecodeError.NotSupplied(_) => "the call supplies no argument for it"
        case CallDecodeError.Omitted(_) => "the argument is a default the inspector does not read"
      s"'${parameter.name}' of ${parameter.method.fullName} at " +
        s"${fault.source.file}:${fault.source.line}: $problem"
    }
    s"the inspector cannot read ${calls.mkString("; ")}"

type PassOutcome[A] = Either[InspectionFailure.ToolFailed, A]

final case class RuleFindings(
    effectBoundary: PassOutcome[List[Diagnostic]],
    frontendBoundary: PassOutcome[List[Diagnostic]],
    domainWrites: PassOutcome[List[Diagnostic]],
    publicPages: PassOutcome[List[Diagnostic]]
)

final case class InspectedApp(
    contract: Either[NonEmptyList[Diagnostic], AppContractSnapshot],
    rules: RuleFindings
)

final case class InspectedJvm(contract: AppContractSnapshot, cardFacts: ApiCardFacts)

object AppInspection:

  def inspect(workspace: WorkspaceLayout): Either[InspectionFailure, InspectedApp] =
    for
      _ <- requireCompatibleScala(workspace)
      jvm <- inspectJvmPlatform(workspace)
      scalaJs <- inspectScalaJsPlatform(workspace)
    yield InspectedApp(
      SourceRootOwnership.inspected(jvm.contract, scalaJs.contract),
      RuleFindings(
        jvm.effectBoundary,
        scalaJs.frontendBoundary,
        jvm.domainWrites,
        List(jvm.publicPages, scalaJs.publicPages).flatSequence
      )
    )

  def inspectJvm(workspace: WorkspaceLayout): Either[InspectionFailure, InspectedJvm] =
    for
      _ <- requireCompatibleScala(workspace)
      jvm <- inspectJvmPlatform(workspace)
      cardFacts <- jvm.cardFacts
    yield InspectedJvm(jvm.contract, cardFacts)

  private[cli] final case class JvmPlatform(
      contract: AppContractSnapshot,
      cardFacts: PassOutcome[ApiCardFacts],
      effectBoundary: PassOutcome[List[Diagnostic]],
      domainWrites: PassOutcome[List[Diagnostic]],
      publicPages: PassOutcome[List[Diagnostic]]
  )

  private[cli] final case class ScalaJsPlatform(
      contract: AppContractSnapshot,
      frontendBoundary: PassOutcome[List[Diagnostic]],
      publicPages: PassOutcome[List[Diagnostic]]
  )

  private[cli] def inspectJvmPlatform(
      workspace: WorkspaceLayout
  ): Either[InspectionFailure, JvmPlatform] =
    val sources = WorkspaceSources(workspace)
    val platform = Platform.Jvm
    val contract = GuardedPass(
      platform,
      InspectionPass.ContractInventory,
      ContractInventory.Collector(sources, platform)
    )
    val cardFacts =
      GuardedPass(platform, InspectionPass.ApiCardFacts, ApiCardReader.Collector(sources))
    val effectBoundary = GuardedPass(
      platform,
      InspectionPass.EffectBoundary,
      EffectBoundaryRule.Collector(sources)
    )
    val domainWrites = GuardedPass(
      platform,
      InspectionPass.DomainWrites,
      DomainWriteRule.Collector(workspace, sources)
    )
    val publicPages = GuardedPass(
      platform,
      InspectionPass.PublicPages,
      PublicPagesRule.Collector(sources, platform)
    )
    for
      _ <- read(
        workspace,
        platform,
        List(contract, cardFacts, effectBoundary, domainWrites, publicPages)
      )
      snapshot <- contract.decoded(contract.pass.result)
    yield JvmPlatform(
      snapshot,
      cardFacts.outcome(cardFacts.pass.result),
      effectBoundary.outcome(effectBoundary.pass.result),
      domainWrites.outcome(domainWrites.pass.result),
      publicPages.outcome(publicPages.pass.result)
    )

  private[cli] def inspectScalaJsPlatform(
      workspace: WorkspaceLayout
  ): Either[InspectionFailure, ScalaJsPlatform] =
    val sources = WorkspaceSources(workspace)
    val platform = Platform.ScalaJs
    val contract = GuardedPass(
      platform,
      InspectionPass.ContractInventory,
      ContractInventory.Collector(sources, platform)
    )
    val frontendBoundary = GuardedPass(
      platform,
      InspectionPass.FrontendBoundary,
      FrontendBoundaryRule.Collector(sources)
    )
    val publicPages = GuardedPass(
      platform,
      InspectionPass.PublicPages,
      PublicPagesRule.Collector(sources, platform)
    )
    for
      _ <- read(workspace, platform, List(contract, frontendBoundary, publicPages))
      snapshot <- contract.decoded(contract.pass.result)
    yield ScalaJsPlatform(
      snapshot,
      frontendBoundary.outcome(frontendBoundary.pass.result),
      publicPages.outcome(publicPages.pass.result)
    )

  private[cli] def read(
      workspace: WorkspaceLayout,
      platform: Platform,
      passes: List[GuardedPass[?]]
  ): Either[InspectionFailure, Unit] =
    ScalaCliCompiler
      .withCompiled(workspace, platform) { output =>
        val readFailure = InspectionFailure.ToolFailed(InspectionStage.TastyReading(platform), _)
        try
          val wasRead = TastyInspector.inspectAllTastyFiles(
            output.tastyFiles.map(_.toString),
            Nil,
            output.classpath.map(_.toString)
          )(AllPasses(passes))
          Either.cond(wasRead, (), readFailure("the TASTy inspector reported errors"))
        catch case NonFatal(error) => Left(readFailure(error.toString))
      }
      .left
      .map(compileFailure(platform, _))
      .flatten

  private[cli] def compileFailure(
      platform: Platform,
      failure: ScalaCliCompiler.Failure
  ): InspectionFailure =
    failure match
      case ScalaCliCompiler.Failure.SourcesRejected(log) =>
        InspectionFailure.AppDoesNotCompile(platform, log)
      case ScalaCliCompiler.Failure.DestinationUnavailable(reason) =>
        InspectionFailure.ToolFailed(InspectionStage.Compilation(platform), reason)
      case ScalaCliCompiler.Failure.CompilerUnavailable(reason) =>
        InspectionFailure.ToolFailed(InspectionStage.Compilation(platform), reason)

  private[cli] final class GuardedPass[P <: Inspector](
      platform: Platform,
      name: InspectionPass,
      val pass: P
  ) extends Inspector:
    // Inspector.inspect returns Unit, so a crash can only be recorded here.
    private val crashes = mutable.ListBuffer.empty[InspectionFailure.ToolFailed]

    private def crash(error: Throwable): InspectionFailure.ToolFailed =
      InspectionFailure.ToolFailed(InspectionStage.Pass(platform, name), error.toString)

    def outcome[A](result: => A): PassOutcome[A] =
      crashes.headOption.toLeft(()).flatMap { _ =>
        try Right(result)
        catch case NonFatal(error) => Left(crash(error))
      }

    def decoded[A](
        result: => Either[NonEmptyList[InspectorFault], A]
    ): Either[InspectionFailure, A] =
      outcome(result).flatMap(_.left.map(InspectionFailure.UndecodableCalls(platform, name, _)))

    def inspect(using quotes: Quotes)(tastys: List[Tasty[quotes.type]]): Unit =
      try pass.inspect(using quotes)(tastys)
      catch case NonFatal(error) => crashes += crash(error)

  private final class AllPasses(passes: List[GuardedPass[?]]) extends Inspector:
    def inspect(using quotes: Quotes)(tastys: List[Tasty[quotes.type]]): Unit =
      passes.foreach(_.inspect(using quotes)(tastys))

  private def requireCompatibleScala(workspace: WorkspaceLayout): Either[InspectionFailure, Unit] =
    val projectSource =
      try Right(workspace.read(WorkspaceLayout.ProjectFile))
      catch
        case NonFatal(error) =>
          Left(InspectionFailure.ToolFailed(InspectionStage.VersionCheck, error.toString))
    projectSource.flatMap {
      case None => Right(())
      case Some(source) => scalaCompatibility(source, scala.util.Properties.versionNumberString)
    }

  private val ScalaDirective = "(?m)^//>\\s+using\\s+scala\\s+\"?([^\"\\s]+)\"?\\s*$".r

  /** TASTy is readable only by an inspector on the app's Scala major.minor. */
  def scalaCompatibility(
      projectSource: String,
      inspectorScala: String
  ): Either[InspectionFailure.InspectorIncompatible, Unit] =
    def binaryVersion(version: String): String = version.split('.').take(2).mkString(".")
    ScalaDirective.findFirstMatchIn(projectSource).map(_.group(1)) match
      case None => Right(())
      case Some(appScala) =>
        Either.cond(
          binaryVersion(appScala) == binaryVersion(inspectorScala),
          (),
          InspectionFailure.InspectorIncompatible(appScala, inspectorScala)
        )
