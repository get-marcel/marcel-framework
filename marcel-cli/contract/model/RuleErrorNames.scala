package marcel.cli.contract.model

/** The `RuleErrors` name each blocking rule's error code renders as. */
private[cli] object RuleErrorNames:

  def blockingCodes(contract: Contract): List[String] =
    contract.document.allRules
      .filter(_.severity == RuleSeverity.Blocking)
      .flatMap(_.enforcement.toList.flatMap(_.rejectionCode))
      .distinct
      .sorted

  /** A rule code and its source JSON path. */
  final case class CodeDeclaration(
      code: String,
      ruleId: String,
      path: String
  )

  /** Detect codes that collide after identifier rendering. */
  def nameCollisions(
      document: ContractDocument
  ): List[(String, List[CodeDeclaration])] =
    codeDeclarations(document)
      .groupBy(declaration => name(declaration.code))
      .toList
      .collect {
        case (renderedName, declarations) if declarations.map(_.code).distinct.sizeIs > 1 =>
          renderedName -> declarations.sortBy(declaration => (declaration.code, declaration.path))
      }
      .sortBy(_._1)

  private def codeDeclarations(document: ContractDocument): List[CodeDeclaration] =
    for
      (rule, rulePath) <- document.positionedRules
      if rule.severity == RuleSeverity.Blocking
      (enforcement, enforcementIndex) <- rule.enforcement.toList.zipWithIndex
      code <- enforcement.rejectionCode
    yield CodeDeclaration(
      code,
      rule.id,
      s"${ContractDocument.enforcementPath(rulePath, rule, enforcementIndex)}.code"
    )

  def name(code: String): String =
    code
      .split('_')
      .filter(_.nonEmpty)
      .map(segment => segment.take(1) + segment.drop(1).toLowerCase)
      .mkString
