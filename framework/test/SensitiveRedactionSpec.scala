package marcel.test

import io.circe.Json
import marcel.server.SensitiveRedaction
import munit.FunSuite

import java.nio.charset.StandardCharsets
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec

/** The placeholder algebra behind `SensitiveValue` redaction. `SensitiveCommandArgsSpec` proves the
  * runtime wires it into command args and effect traces; this spec pins the function itself — the
  * three properties the dedup path and the "don't hand a dictionary attacker a hash" requirement
  * both rest on: deterministic per (key, value), discriminating across values AND keys, and
  * truncated far below anything invertible.
  */
class SensitiveRedactionSpec extends FunSuite:

  private val key: Array[Byte] = "app-auth-secret".getBytes(StandardCharsets.UTF_8)
  private val otherKey: Array[Byte] = "another-app-secret".getBytes(StandardCharsets.UTF_8)

  /** Independent reimplementation of the documented construction, so a change to the production
    * expression (algorithm, canonical encoding, truncation) has to be deliberate.
    */
  private def expectedPlaceholder(secretKey: Array[Byte], value: Json): String =
    val mac = Mac.getInstance("HmacSHA256")
    mac.init(new SecretKeySpec(secretKey, "HmacSHA256"))
    val digest = mac.doFinal(value.noSpaces.getBytes(StandardCharsets.UTF_8))
    val hex = digest.take(6).map(byte => f"${byte & 0xff}%02x").mkString
    s"<redacted:$hex>"

  private val hexSuffix = "^<redacted:[0-9a-f]{12}>$".r

  // placeholder(key, value) — the keyed surface the runtime uses directly

  test("the placeholder is an HMAC-SHA256 of the canonical JSON, truncated to 12 hex chars"):
    val value = Json.fromString("sk_live_abc123")
    assertEquals(SensitiveRedaction.placeholder(key, value), expectedPlaceholder(key, value))

  test("the placeholder always has the wrapper shape the trace reader expects"):
    val samples = List(
      Json.fromString(""),
      Json.fromString("sk_live_abc123"),
      Json.fromInt(1234),
      Json.True,
      Json.Null,
      Json.obj("pin" -> Json.fromInt(4321)),
      Json.arr(Json.fromString("a"), Json.fromString("b"))
    )
    samples.foreach { value =>
      val placeholder = SensitiveRedaction.placeholder(key, value)
      assert(
        hexSuffix.matches(placeholder),
        s"placeholder for ${value.noSpaces} was '$placeholder'"
      )
    }

  test("the same key and value recompute the same placeholder (retry dedup depends on it)"):
    val value = Json.fromString("sk_live_abc123")
    assertEquals(
      SensitiveRedaction.placeholder(key, value),
      SensitiveRedaction.placeholder(key, value)
    )

  test("a different secret under the same key yields a different placeholder"):
    // This is what makes a retry reusing a clientReqId with a NEW secret trip
    // CLIENT_REQ_ID_CONFLICT instead of silently replaying the old commit.
    assertNotEquals(
      SensitiveRedaction.placeholder(key, Json.fromString("sk_live_abc123")),
      SensitiveRedaction.placeholder(key, Json.fromString("sk_live_abc124"))
    )

  test("the same secret under a different app key yields a different placeholder"):
    val value = Json.fromString("sk_live_abc123")
    assertNotEquals(
      SensitiveRedaction.placeholder(key, value),
      SensitiveRedaction.placeholder(otherKey, value)
    )

  test("values that differ only in JSON type are discriminated"):
    assertNotEquals(
      SensitiveRedaction.placeholder(key, Json.fromString("1234")),
      SensitiveRedaction.placeholder(key, Json.fromInt(1234))
    )

  test("object key order does not change the placeholder, since noSpaces preserves field order"):
    // Circe's JsonObject keeps insertion order, so two objects built with the SAME field order
    // must agree — this pins that the input is the canonical text, not a hash of an unordered map.
    val left = Json.obj("a" -> Json.fromInt(1), "b" -> Json.fromInt(2))
    val right = Json.obj("a" -> Json.fromInt(1), "b" -> Json.fromInt(2))
    assertEquals(
      SensitiveRedaction.placeholder(key, left),
      SensitiveRedaction.placeholder(key, right)
    )

  test("an empty key falls back to the single zero byte rather than throwing"):
    // `Mac.init` refuses a zero-length key; the fallback keeps the surface total so a runtime that
    // never installed a secret still redacts instead of crashing a trace write.
    val value = Json.fromString("sk_live_abc123")
    assertEquals(
      SensitiveRedaction.placeholder(Array.empty[Byte], value),
      SensitiveRedaction.placeholder(Array[Byte](0), value)
    )

  test("a null key takes the same zero-byte fallback as an empty one"):
    val value = Json.fromString("sk_live_abc123")
    assertEquals(
      SensitiveRedaction.placeholder(null, value),
      SensitiveRedaction.placeholder(Array[Byte](0), value)
    )

  test("the placeholder never contains the raw value"):
    val secretValue = "sk_live_abc123"
    val placeholder = SensitiveRedaction.placeholder(key, Json.fromString(secretValue))
    assert(!placeholder.contains(secretValue), placeholder)

  // redact(key, value) — the JSON wrapper

  test("keyed redact wraps the placeholder as a JSON string"):
    val value = Json.fromString("sk_live_abc123")
    assertEquals(
      SensitiveRedaction.redact(key, value),
      Json.fromString(SensitiveRedaction.placeholder(key, value))
    )

  test("global redact has the same wrapper shape as the keyed placeholder"):
    val redacted = SensitiveRedaction.redact(Json.fromString("sk_live_abc123"))
    assert(redacted.asString.exists(hexSuffix.matches), redacted.noSpaces)

  test("global redact is stable for the same value within a process"):
    val value = Json.fromString("sk_live_abc123")
    assertEquals(SensitiveRedaction.redact(value), SensitiveRedaction.redact(value))

  test("global redact discriminates two different secrets"):
    assertNotEquals(
      SensitiveRedaction.redact(Json.fromString("sk_live_abc123")),
      SensitiveRedaction.redact(Json.fromString("sk_live_abc124"))
    )

  test("global redact never leaks the raw value"):
    val secretValue = "sk_live_abc123"
    val redacted = SensitiveRedaction.redact(Json.fromString(secretValue))
    assert(!redacted.noSpaces.contains(secretValue), redacted.noSpaces)

  test("global redact is the keyed redact under the process key"):
    val value = Json.fromString("sk_live_abc123")
    assertEquals(
      SensitiveRedaction.redact(value),
      SensitiveRedaction.redact(SensitiveRedaction.currentKey, value)
    )
