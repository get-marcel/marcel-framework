package marcel.test

import marcel.core.EntityName
import marcel.runtime.db.{BuildFingerprint, Digest, FrameworkRows}

object TestBuild:
  /** The fingerprint of a build named `name`, whose classes tell nothing, with a framework that
    * stores its only sample as `rows`.
    */
  def apply(name: String, rows: String = "rows"): BuildFingerprint =
    BuildFingerprint(Digest.of(name), rowsOf(rows))

  def rowsOf(stored: String): FrameworkRows =
    FrameworkRows(25, Map(EntityName("sample") -> Digest.of(stored)))
