package marcel.sync

private[marcel] final case class InputRevision(reset: BigInt = 0, replacement: BigInt = 0):
  def next: InputRevision = copy(replacement = replacement + 1)

  override def toString: String = s"$reset:$replacement"

private[marcel] final case class InputRevisions(
    resetRevision: BigInt = 0,
    replacements: Map[String, BigInt] = Map.empty
):
  def current(field: String): InputRevision =
    InputRevision(resetRevision, replacements.getOrElse(field, BigInt(0)))

  def replace(field: String): InputRevisions =
    copy(replacements = replacements.updated(field, replacements.getOrElse(field, BigInt(0)) + 1))

  def reset: InputRevisions = InputRevisions(resetRevision + 1)
