package marcel.cli.contract.model

import marcel.cli.report.*

/** An id or ref the contract declares, at its document path. */
final case class DeclaredId(id: String, path: String)

object DeclaredId:
  /** One per repeat of an id already seen, at the repeat's path. */
  def duplicates(declaredIds: List[DeclaredId], code: DiagnosticCode): List[Diagnostic] =
    Repeats
      .of(declaredIds)(_.id)
      .map(declared => Diagnostic(code, declared.path, s"duplicate id/ref '${declared.id}'"))
