package marcel.test

import marcel.runtime.db.{BuildFingerprint, Digest}

object TestBuild:
  /** The fingerprint of a build named `name`, whose classes tell nothing. */
  def apply(name: String, libraries: String = "libraries"): BuildFingerprint =
    BuildFingerprint(Digest.of(name), Digest.of(libraries))
