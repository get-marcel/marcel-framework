package marcel.page

import scala.scalajs.js

/** CSPRNG generator for a presence secret. Produces a base64url `String` that passes
  * `marcel.effects.PresenceSecret.fromClient`. A page mints ONE value at join and uses it both as
  * the join command's secret arg AND in `PageEffect.SetPresence(Some(secret))`:
  *
  * ```scala
  * val secret = PresenceSecret.generate() // marcel.page.PresenceSecret (this object) -> String
  * // the join command's secret arg is typed marcel.effects.PresenceSecret via fromClient(secret)
  * PageEffect.SetPresence(Some(secret)) // bind this socket to that presence
  * ```
  *
  * (Distinct namespace from the shared opaque type `marcel.effects.PresenceSecret` — same simple
  * name, different package, so there is no compile collision; qualify if a page wildcard-imports
  * both.)
  */
object PresenceSecret:
  /** 128 bits of CSPRNG entropy, base64url-encoded (22 chars, unpadded) — meets `fromClient`'s
    * ≥128-bit floor and its length/charset rule.
    */
  def generate(): String =
    val n = 16
    val bytes = new js.typedarray.Uint8Array(n)
    // getRandomValues fills `bytes` in place; its return value is unused.
    val _ = js.Dynamic.global.crypto.getRandomValues(bytes)
    val sb = new StringBuilder(n)
    var i = 0
    while i < n do
      sb.append((bytes(i) & 0xff).toChar)
      i += 1
    val b64 = js.Dynamic.global.btoa(sb.toString()).asInstanceOf[String]
    b64.replace('+', '-').replace('/', '_').replaceAll("=", "")
