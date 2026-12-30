package marcel.test

import marcel.core.EntityName
import marcel.runtime.db.{BuildFingerprint, Digest, StoredSamples}

object TestBuild:
  /** The fingerprint of a build named `name`, whose classes tell nothing, with a framework that
    * stores its only sample as `stored`.
    */
  def apply(name: String, stored: String = "stored"): BuildFingerprint =
    BuildFingerprint(Digest.of(name), samplesStoredAs(stored))

  def samplesStoredAs(stored: String): StoredSamples =
    val digest = Digest.of[Digest.Rows](stored)
    StoredSamples(25, Map(EntityName("sample") -> StoredSamples.SampleDigests(digest, digest)))
