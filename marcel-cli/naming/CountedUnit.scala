package marcel.cli.naming

/** A unit enum whose case names are English plural nouns. */
trait CountedUnit extends KebabWireName:
  /** An amount for diagnostics and managed comments: `1 day`, `3 hours`. */
  def prose(amount: Long): String =
    val plural = wireName.replace('-', ' ')
    s"$amount ${if amount == 1L then plural.stripSuffix("s") else plural}"
