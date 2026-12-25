package marcel.cli.workspace

final case class ObligationMarker private (kind: ObligationMarker.Kind, subject: String):
  require(subject.nonEmpty && subject == subject.trim, s"malformed marker subject '$subject'")

  def text: String = s"${kind.label}: $subject"

  def render: String = s"// $text"

object ObligationMarker:
  /** Each label is in marcel-cli/test/fixtures/obligation-markers.json. */
  enum Kind(val label: String):
    case Pending extends Kind("marcel-pending")
    case ContractTest extends Kind("marcel-contract-test")
    case Lifecycle extends Kind("marcel-contract-lifecycle")

    /** Scaffolder ownership of an obligation; outlives its pending line. */
    case OwnershipSentinel extends Kind("contract-ref")

  def pending(declaration: String): ObligationMarker = ObligationMarker(Kind.Pending, declaration)

  def contractTest(obligationId: String): ObligationMarker =
    ObligationMarker(Kind.ContractTest, obligationId)

  def lifecycle(entityRef: String): ObligationMarker = ObligationMarker(Kind.Lifecycle, entityRef)

  def ownership(obligationRef: String): ObligationMarker =
    ObligationMarker(Kind.OwnershipSentinel, obligationRef)

  def transitionObligationId(entityId: String, transitionId: String): String =
    s"$entityId.lifecycle.$transitionId"

  def pendingTestName(obligationId: String): String = s"PENDING $obligationId"

  def parse(line: String): Option[ObligationMarker] =
    val trimmed = line.trim
    for
      body <- Option.when(trimmed.startsWith("//"))(trimmed.drop(2).trim)
      kind <- Kind.values.find(kind => body.startsWith(s"${kind.label}:"))
      subject = body.drop(kind.label.length + 1).trim
      if subject.nonEmpty
    yield ObligationMarker(kind, subject)
