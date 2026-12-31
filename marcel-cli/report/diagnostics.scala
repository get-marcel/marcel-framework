package marcel.cli.report

import io.circe.{Codec, Decoder, Encoder, Json}
import marcel.cli.naming.*

enum Severity extends KebabWireName:
  case Error, Warning

object Severity extends KebabWireNameCodecs[Severity]

final case class Diagnostic(
    code: DiagnosticCode,
    path: String,
    message: String,
    hint: Option[String] = None,
    expected: Option[Json] = None,
    actual: Option[Json] = None,
    source: Option[SourceLocation] = None
) derives Decoder:
  def severity: Severity = code.severity

object Diagnostic:
  private val fieldsEncoder: Encoder.AsObject[Diagnostic] = Encoder.AsObject.derived[Diagnostic]

  given Encoder.AsObject[Diagnostic] = Encoder.AsObject.instance { diagnostic =>
    fieldsEncoder
      .encodeObject(diagnostic)
      .add("severity", Encoder[Severity].apply(diagnostic.severity))
  }

  def hasError(diagnostics: Iterable[Diagnostic]): Boolean =
    diagnostics.exists(_.severity == Severity.Error)

  /** The first of each code at each source, ordered by file, line and code. */
  def firstPerSite(diagnostics: List[Diagnostic]): List[Diagnostic] =
    inSiteOrder(diagnostics.distinctBy(diagnostic => (diagnostic.code, diagnostic.source)))

  private[cli] def inSiteOrder(diagnostics: List[Diagnostic]): List[Diagnostic] =
    diagnostics.sortBy(diagnostic =>
      (
        diagnostic.source.map(_.file).getOrElse(diagnostic.path),
        diagnostic.source.map(_.line).getOrElse(0),
        diagnostic.code.wireName
      )
    )

final case class SourceLocation(file: String, line: Int) derives Codec.AsObject

enum FileChangeKind extends KebabWireName:
  case Scaffold, ManagedComments, ContractPolicies, RuleErrors, ContractAccess, I18nCreated
  case I18nUpdated

object FileChangeKind extends KebabWireNameCodecs[FileChangeKind]

final case class FileChange(
    path: String,
    kind: FileChangeKind,
    declarations: List[String] = Nil
) derives Codec.AsObject

enum ReportStatus extends KebabWireName:
  case Clean, Changed, Conflict, InvalidContract, CompileError, ToolError

object ReportStatus extends KebabWireNameCodecs[ReportStatus]

/** The command a human-readable report answers for. */
enum ReportSubject(
    val noun: String,
    val cleanVerdict: String = "up to date",
    val conflictVerdict: String = "blocking findings",
    val compileErrorVerdict: String = "Scala compilation failed before inspection",
    val footer: Option[String] = None
):
  case Contract extends ReportSubject("Contract", cleanVerdict = "valid")
  case Scaffold
      extends ReportSubject(
        "Scaffold",
        cleanVerdict = "nothing to write",
        footer =
          Some("Scaffolding is not the publish gate: run `marcel app verify` before finishing.")
      )
  case PublishGate
      extends ReportSubject("Publish gate", cleanVerdict = "passed", conflictVerdict = "blocked")
  case ApiCard extends ReportSubject("API card")
  case Snapshot extends ReportSubject("App snapshot")
  case Bundle
      extends ReportSubject(
        "Page bundle",
        cleanVerdict = "written",
        compileErrorVerdict = "the page does not compile or link"
      )
  case Translations extends ReportSubject("Translations")

final case class ContractReport(
    reportVersion: Int = 1,
    status: ReportStatus,
    contractHash: Option[ContractHash] = None,
    issues: List[Diagnostic] = Nil,
    changes: List[FileChange] = Nil,
    pending: List[String] = Nil,
    compilerOutput: Option[String] = None
) derives Codec.AsObject:
  def isBlocking: Boolean = Diagnostic.hasError(issues) || pending.nonEmpty

  def withIssues(externalIssues: List[Diagnostic]): ContractReport =
    if externalIssues.isEmpty then this
    else amend(_.copy(issues = issues ++ externalIssues))

  /** Re-derives a sync verdict after the update; a failure verdict stands. */
  def amend(update: ContractReport => ContractReport): ContractReport =
    val amended = update(this)
    amended.status match
      case ReportStatus.Clean | ReportStatus.Changed | ReportStatus.Conflict =>
        ContractReport.from(amended.contractHash, amended.issues, amended.changes, amended.pending)
      case ReportStatus.InvalidContract | ReportStatus.CompileError | ReportStatus.ToolError =>
        amended

  def exitCode: Int = status match
    case ReportStatus.Clean => 0
    case ReportStatus.Changed if !isBlocking => 0
    case ReportStatus.InvalidContract | ReportStatus.Conflict | ReportStatus.Changed => 2
    case ReportStatus.CompileError => 3
    case ReportStatus.ToolError => 4

  def renderHuman(subject: ReportSubject): String =
    // Surface non-blocking warnings in the report heading.
    val warnings = issues.count(_.severity == Severity.Warning)
    val alsoWarned =
      if warnings == 0 then ""
      else if warnings == 1 then " 1 warning."
      else s" $warnings warnings."
    val noun = subject.noun
    val head = status match
      case ReportStatus.InvalidContract => "The contract is invalid."
      case ReportStatus.CompileError => s"$noun: ${subject.compileErrorVerdict}."
      case ReportStatus.ToolError => s"$noun: tooling failed."
      case ReportStatus.Clean => s"$noun: ${subject.cleanVerdict}.$alsoWarned"
      case ReportStatus.Changed if isBlocking =>
        s"$noun: changed files with blocking findings.$alsoWarned"
      case ReportStatus.Changed => s"$noun: changed files.$alsoWarned"
      case ReportStatus.Conflict => s"$noun: ${subject.conflictVerdict}."
    val changeLines = changes.map(c => s"  ${c.kind.wireName}: ${c.path}")
    val issueLines = issues.flatMap(ContractReport.issueLines)
    val pendingLines = pending.map(p => s"  pending: $p")
    val compilerLines = compilerOutput.toList.flatMap(ContractReport.compilerOutputLines)
    (head :: (changeLines ++ issueLines ++ pendingLines ++ compilerLines ++ footerLines(subject)))
      .mkString("\n")

  private def footerLines(subject: ReportSubject): List[String] = status match
    case ReportStatus.Clean | ReportStatus.Changed => subject.footer.toList
    case ReportStatus.Conflict | ReportStatus.InvalidContract | ReportStatus.CompileError |
        ReportStatus.ToolError =>
      Nil

object ContractReport:
  private val ComparisonValueLimit = 300
  private val CompilerOutputTailLines = 60

  private[cli] def issueLines(issue: Diagnostic): List[String] =
    val where = if issue.path.isEmpty then "" else s" ${issue.path}:"
    val at = issue.source.map(s => s" (${s.file}:${s.line})").getOrElse("")
    val headline =
      s"  [${issue.severity.wireName}] ${issue.code.wireName}$where ${issue.message}$at"
    headline :: (comparisonLine(issue).toList ++ issue.hint.map(hint => s"      hint: $hint"))

  private def comparisonLine(diagnostic: Diagnostic): Option[String] =
    val comparisons =
      List("expected" -> diagnostic.expected, "actual" -> diagnostic.actual).collect {
        case (label, Some(value)) => s"$label: ${compactValue(value)}"
      }
    Option.when(comparisons.nonEmpty)(comparisons.mkString("      ", "  ", ""))

  private def compactValue(value: Json): String =
    val compact = value.noSpaces
    if compact.length <= ComparisonValueLimit then compact
    else s"${compact.take(ComparisonValueLimit)}…"

  private def compilerOutputLines(output: String): List[String] =
    val outputLines = output.linesIterator.filter(_.trim.nonEmpty).toList
    if outputLines.isEmpty then Nil
    else
      "  compiler output:" :: outputLines
        .takeRight(CompilerOutputTailLines)
        .map(line => s"    $line")

  /** The only derivation of a report's status from what a command found. */
  def from(
      contractHash: Option[ContractHash],
      issues: List[Diagnostic],
      changes: List[FileChange] = Nil,
      pending: List[String] = Nil
  ): ContractReport =
    val findings = ContractReport(
      status = ReportStatus.Clean,
      contractHash = contractHash,
      issues = issues,
      changes = changes,
      pending = pending
    )
    val status =
      if changes.nonEmpty then ReportStatus.Changed
      else if findings.isBlocking then ReportStatus.Conflict
      else ReportStatus.Clean
    findings.copy(status = status)

  /** An error in the contract stops a command before any app check. */
  def validated(contractHash: ContractHash, issues: List[Diagnostic]): ContractReport =
    ContractReport(
      status =
        if Diagnostic.hasError(issues) then ReportStatus.InvalidContract else ReportStatus.Clean,
      contractHash = Some(contractHash),
      issues = issues
    )

  def invalid(issues: List[Diagnostic]): ContractReport =
    ContractReport(status = ReportStatus.InvalidContract, issues = issues)

  def toolError(message: String): ContractReport =
    ContractReport(
      status = ReportStatus.ToolError,
      issues = List(Diagnostic(ToolCode.ContractToolError, "", message))
    )
