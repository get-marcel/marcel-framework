package marcel.test

import io.circe.Json
import io.circe.syntax.*
import marcel.auth.{
  EmailProof,
  EmailProofKey,
  EmailProofMarker,
  EmailProofPurpose,
  EmailProofToken,
  InvitationProofKey,
  PasswordResetProofKey
}
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.time.Instant
import java.util.Base64
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec

class EmailProofSpec extends FunSuite:

  private val authSecret = Array.tabulate[Byte](64)(index => (index * 7 + 1).toByte)
  private val otherSecret = Array.tabulate[Byte](64)(index => (index * 3 + 5).toByte)

  private val invitationKey = InvitationProofKey.derive(authSecret).getOrElse(fail("key"))
  private val resetKey = PasswordResetProofKey.derive(authSecret).getOrElse(fail("key"))
  private val subject = "0198f3a4-7b2c-7d11-9a55-3c1f0e2b8d44"
  private val marker = EmailProofMarker.of("marker-a")
  private val otherMarker = EmailProofMarker.of("marker-b")
  private val expiresAt = Instant.parse("2026-10-12T11:00:00Z")

  private val HeaderBytes = 8 + 32
  private def base64Url = Base64.getUrlEncoder.withoutPadding

  private def signed(key: EmailProofKey = resetKey, at: Instant = expiresAt): EmailProofToken =
    EmailProof.sign(key, subject, marker, at)

  private def split(token: EmailProofToken): (Array[Byte], Array[Byte]) =
    val Array(payload, mac) = token.value.split('.')
    (Base64.getUrlDecoder.decode(payload), Base64.getUrlDecoder.decode(mac))

  private def join(payload: Array[Byte], mac: Array[Byte]): EmailProofToken =
    EmailProofToken(s"${base64Url.encodeToString(payload)}.${base64Url.encodeToString(mac)}")

  private def flipped(bytes: Array[Byte], index: Int): Array[Byte] =
    bytes.updated(index, (bytes(index) ^ 1).toByte)

  private def hmac(keyBytes: Array[Byte], message: Array[Byte]): Array[Byte] =
    val mac = Mac.getInstance("HmacSHA256")
    mac.init(new SecretKeySpec(keyBytes, "HmacSHA256"))
    mac.doFinal(message)

  private def signedByDerivedKey(purpose: EmailProofPurpose, payload: Array[Byte]) =
    val label = purpose.keyLabel.getBytes(StandardCharsets.UTF_8)
    val derived = hmac(authSecret, label)
    join(payload, hmac(derived, label ++ Array(0.toByte) ++ payload))

  test("a signed token authenticates to its subject, expiry and marker"):
    val claim = EmailProof.authenticate(signed(), resetKey).getOrElse(fail("claim"))
    assertEquals(claim.subject, subject)
    assertEquals(claim.expiresAt, expiresAt)
    assert(claim.wasIssuedFor(marker))
    assert(!claim.wasIssuedFor(otherMarker))

  test("signing is deterministic, so a retried delivery sends the same token"):
    assertEquals(signed(), signed())
    assertNotEquals(signed(), EmailProof.sign(resetKey, subject, otherMarker, expiresAt))

  test("a token minted for one purpose is rejected under the other purpose"):
    assertEquals(EmailProof.authenticate(signed(resetKey), invitationKey).isEmpty, true)
    assertEquals(EmailProof.authenticate(signed(invitationKey), resetKey).isEmpty, true)
    assertEquals(EmailProof.authenticate(signed(invitationKey), invitationKey).isDefined, true)

  test("a payload signed for one purpose does not verify under the other label"):
    val payload = split(signed()).head
    val reset = signedByDerivedKey(EmailProofPurpose.PasswordReset, payload)
    assert(EmailProof.authenticate(reset, resetKey).isDefined)
    assert(EmailProof.authenticate(reset, invitationKey).isEmpty)

  test("a token signed by a key from another secret is rejected"):
    val foreign = signed(PasswordResetProofKey.derive(otherSecret).getOrElse(fail("key")))
    assert(EmailProof.authenticate(foreign, resetKey).isEmpty)

  test("a token signed with the raw auth secret instead of the derived key is rejected"):
    val (payload, _) = split(signed())
    assert(EmailProof.authenticate(join(payload, hmac(authSecret, payload)), resetKey).isEmpty)

  test("tampering with the expiry, marker, subject or mac makes it unauthentic"):
    val (payload, mac) = split(signed())
    List(
      "expiry" -> join(flipped(payload, 7), mac),
      "marker" -> join(flipped(payload, 20), mac),
      "subject" -> join(flipped(payload, payload.length - 1), mac),
      "mac" -> join(payload, flipped(mac, 0))
    ).foreach((part, tampered) => assert(EmailProof.authenticate(tampered, resetKey).isEmpty, part))

  test("a non-canonical encoding of a valid token is rejected"):
    assert(EmailProof.authenticate(EmailProofToken(signed().value + "="), resetKey).isEmpty)

  test("malformed tokens are rejected"):
    val valid = signed().value
    List(
      "",
      ".",
      "..",
      "abc",
      "abc.",
      ".abc",
      s"$valid.",
      s"$valid.extra",
      "not base64!.also not!",
      valid.reverse,
      valid.take(valid.length / 2)
    ).foreach(raw => assert(EmailProof.authenticate(EmailProofToken(raw), resetKey).isEmpty, raw))

  test("an authentic payload too short to hold a header is rejected"):
    val short = signedByDerivedKey(EmailProofPurpose.PasswordReset, Array.fill(HeaderBytes - 1)(1))
    assert(EmailProof.authenticate(short, resetKey).isEmpty)

  test("an authentic payload with an invalid UTF-8 subject is rejected"):
    val payload = Array.fill[Byte](HeaderBytes)(0) ++ Array(0xff.toByte)
    val token = signedByDerivedKey(EmailProofPurpose.PasswordReset, payload)
    assert(EmailProof.authenticate(token, resetKey).isEmpty)

  test("an authentic payload with an out-of-range expiry is rejected"):
    val payload =
      Array.fill[Byte](8)(1) ++ Array.fill[Byte](HeaderBytes - 8)(0) ++ Array(0x41.toByte)
    assert(
      EmailProof
        .authenticate(signedByDerivedKey(EmailProofPurpose.PasswordReset, payload), resetKey)
        .isEmpty
    )

  test("subjects with any characters, including none, round trip"):
    List("user.with|odd chars/é", "").foreach { odd =>
      val token = EmailProof.sign(resetKey, odd, marker, expiresAt)
      assertEquals(EmailProof.authenticate(token, resetKey).map(_.subject), Some(odd))
    }

  test("a token uses only URL-safe characters"):
    val value = signed().value
    assert(value.forall(char => char.isLetterOrDigit || char == '-' || char == '_' || char == '.'))

  test("expiry has whole-second precision: fractions are dropped when signing"):
    val fractional = Instant.parse("2026-10-12T11:00:00.999999999Z")
    val claim = EmailProof.authenticate(signed(at = fractional), resetKey).getOrElse(fail("claim"))
    assertEquals(claim.expiresAt, expiresAt)

  test("a claim is live just before its expiry and expired at and after it"):
    val claim = EmailProof.authenticate(signed(), resetKey).getOrElse(fail("claim"))
    assert(!claim.isExpiredAt(expiresAt.minusSeconds(1)))
    assert(!claim.isExpiredAt(expiresAt.minusNanos(1)))
    assert(claim.isExpiredAt(expiresAt))
    assert(claim.isExpiredAt(expiresAt.plusSeconds(1)))

  test("the token codec is a plain string and round trips"):
    val token = signed()
    val encoded = token.asJson
    assertEquals(encoded, Json.fromString(token.value))
    assertEquals(encoded.as[EmailProofToken], Right(token))
    val fractional = EmailProof.sign(resetKey, subject, marker, expiresAt.plusNanos(123456789))
    val roundTripped = fractional.asJson.as[EmailProofToken].getOrElse(fail("decode"))
    assertEquals(EmailProof.authenticate(roundTripped, resetKey).map(_.expiresAt), Some(expiresAt))

  test("a token never prints its value"):
    assertEquals(signed().toString, "EmailProofToken(<redacted>)")

  test("an empty secret derives no key and each purpose derives a distinct key"):
    assertEquals(InvitationProofKey.derive(Array.emptyByteArray), None)
    assertEquals(PasswordResetProofKey.derive(Array.emptyByteArray), None)
    assertEquals(invitationKey.purpose, EmailProofPurpose.Invitation)
    assertEquals(resetKey.purpose, EmailProofPurpose.PasswordReset)
    assertNotEquals(
      EmailProofPurpose.Invitation.keyLabel,
      EmailProofPurpose.PasswordReset.keyLabel
    )

  test("a marker matches only the value it was made from"):
    val claim = EmailProof.authenticate(signed(), resetKey).getOrElse(fail("claim"))
    assert(claim.wasIssuedFor(EmailProofMarker.of("marker-a")))
    assert(!claim.wasIssuedFor(EmailProofMarker.of("marker-a ")))
