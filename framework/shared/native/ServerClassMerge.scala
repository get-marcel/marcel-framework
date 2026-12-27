package marcel.native

/** Prototype: merges Tailwind classes where no browser script can. The server installs it. */
private[marcel] object ServerClassMerge:
  @volatile var merge: Option[String => String] = None
