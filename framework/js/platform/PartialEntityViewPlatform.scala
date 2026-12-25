package marcel.platform

/** Scala.js half of `PartialEntityView`'s companion — deliberately empty. The JVM twin carries the
  * full-scan extensions (`all`, `where`, ...); their absence here is the compile-time narrowing
  * that keeps client code from scanning a collection it only partially holds.
  */
trait PartialEntityViewPlatform

/** `readHistory` is JVM-only. */
trait EntityViewPlatform
