package marcel.cli.cloud

/** A bearer secret; it prints as itself only through `value`. */
final case class CloudToken(value: String):
  override def toString: String = "CloudToken(hidden)"
