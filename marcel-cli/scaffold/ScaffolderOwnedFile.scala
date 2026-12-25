package marcel.cli.scaffold

import java.nio.file.Path
import marcel.cli.contract.model.*
import marcel.cli.report.*
import marcel.cli.workspace.*

/** Every file `app scaffold` rewrites whole and `app verify` compares. */
object ScaffolderOwnedFiles:
  private val files =
    List(ManagedContractPolicies.file, ManagedRuleErrors.file, ManagedContractAccess.file)

  def prepareForCompile(workspace: WorkspaceLayout, contract: Contract): List[FileChange] =
    files.flatMap(_.prepareForCompile(workspace, contract))

  def refreshAfterScaffold(workspace: WorkspaceLayout, contract: Contract): List[FileChange] =
    files.flatMap(_.refreshAfterScaffold(workspace, contract))

  def staleDiagnostics(workspace: WorkspaceLayout, contract: Contract): List[Diagnostic] =
    files.flatMap(_.staleDiagnostics(workspace, contract))

private[cli] enum RefreshTiming:
  case BeforeCompile

  /** Names AppScope cases the scaffold adds, so the app first compiles this. */
  case AfterScaffold(compilableBody: String)

/** Generated files are rewritten whole; `app verify` reports stale output. */
private[cli] final class ScaffolderOwnedFile(
    relativePath: String,
    kind: FileChangeKind,
    staleCode: DriftCode,
    staleMessage: String,
    renderBody: Contract => String,
    declarations: Contract => List[String],
    timing: RefreshTiming
):
  def refresh(workspace: WorkspaceLayout, contract: Contract): List[FileChange] =
    write(workspace, contract, renderBody(contract))

  def prepareForCompile(workspace: WorkspaceLayout, contract: Contract): List[FileChange] =
    timing match
      case RefreshTiming.BeforeCompile => refresh(workspace, contract)
      case RefreshTiming.AfterScaffold(compilableBody) =>
        val finalContent = ScaffolderOwnedFile.content(renderBody(contract))
        if workspace.read(relativePath).contains(finalContent) then Nil
        else write(workspace, contract, compilableBody)

  def refreshAfterScaffold(workspace: WorkspaceLayout, contract: Contract): List[FileChange] =
    timing match
      case RefreshTiming.BeforeCompile => Nil
      case RefreshTiming.AfterScaffold(_) => refresh(workspace, contract)

  private def write(
      workspace: WorkspaceLayout,
      contract: Contract,
      body: String
  ): List[FileChange] =
    val content = ScaffolderOwnedFile.content(body)
    if workspace.read(relativePath).contains(content) then Nil
    else
      workspace.write(relativePath, content)
      List(FileChange(relativePath, kind, declarations(contract)))

  def staleDiagnostics(workspace: WorkspaceLayout, contract: Contract): List[Diagnostic] =
    val body = renderBody(contract)
    val freshContents =
      ScaffolderOwnedFile.acceptedContents(body)
    if workspace.read(relativePath).exists(freshContents) then Nil
    else
      List(
        Diagnostic(
          staleCode,
          relativePath,
          staleMessage,
          hint = Some(s"Run marcel app scaffold to refresh ${Path.of(relativePath).getFileName}.")
        )
      )

private[cli] object ScaffolderOwnedFile:
  private val GeneratedHeader =
    s"// Generated from ${WorkspaceLayout.AppContractFile} by marcel app scaffold. Do not edit.\n"
  private val LegacyPathHeader =
    s"// Generated from ${WorkspaceLayout.LegacyAppContractFile} by marcel app scaffold. Do not edit.\n"

  // `format: off` stops scala-cli fmt rewriting the bytes verify compares.
  def content(body: String): String = s"$GeneratedHeader// format: off\n$body"

  // A file differing only by the older header, without `format: off`, is fresh.
  def legacyContent(body: String): String = s"$GeneratedHeader$body"

  /** Existing generated files keep verifying across the AppContract path rename. */
  def acceptedContents(body: String): Set[String] =
    Set(
      content(body),
      legacyContent(body),
      s"$LegacyPathHeader// format: off\n$body",
      s"$LegacyPathHeader$body"
    )
