package marcel.auth

import io.circe.{Decoder, Encoder}
import marcel.server.HmacSha256
import marcel.values.SensitiveValue

import java.nio.ByteBuffer
import java.nio.charset.{CodingErrorAction, StandardCharsets}
import java.security.MessageDigest
import java.time.Instant
import java.time.temporal.ChronoUnit
import java.util.Base64
import scala.util.Try

enum EmailProofPurpose(val keyLabel: String):
  case Invitation extends EmailProofPurpose("marcel.email-proof.invitation.v1")
  case PasswordReset extends EmailProofPurpose("marcel.email-proof.password-reset.v1")

sealed abstract class EmailProofKey(
    val purpose: EmailProofPurpose,
    private[auth] val bytes: Array[Byte]
)

object EmailProofKey:
  private[auth] def deriveBytes(authSecret: Array[Byte], purpose: EmailProofPurpose) =
    Option.when(authSecret.nonEmpty)(
      HmacSha256.digest(authSecret, purpose.keyLabel.getBytes(StandardCharsets.UTF_8))
    )

final class InvitationProofKey private (keyBytes: Array[Byte])
    extends EmailProofKey(EmailProofPurpose.Invitation, keyBytes)

object InvitationProofKey:
  def derive(authSecret: Array[Byte]): Option[InvitationProofKey] =
    EmailProofKey
      .deriveBytes(authSecret, EmailProofPurpose.Invitation)
      .map(new InvitationProofKey(_))

final class PasswordResetProofKey private (keyBytes: Array[Byte])
    extends EmailProofKey(EmailProofPurpose.PasswordReset, keyBytes)

object PasswordResetProofKey:
  def derive(authSecret: Array[Byte]): Option[PasswordResetProofKey] =
    EmailProofKey
      .deriveBytes(authSecret, EmailProofPurpose.PasswordReset)
      .map(new PasswordResetProofKey(_))

final class EmailProofMarker private (private[auth] val digest: Array[Byte])

object EmailProofMarker:
  def of(value: String): EmailProofMarker =
    new EmailProofMarker(
      MessageDigest.getInstance("SHA-256").digest(value.getBytes(StandardCharsets.UTF_8))
    )

final case class EmailProofToken(value: String):
  override def toString: String = "EmailProofToken(<redacted>)"

object EmailProofToken:
  given Encoder[EmailProofToken] = Encoder.encodeString.contramap(_.value)
  given Decoder[EmailProofToken] = Decoder.decodeString.map(EmailProofToken.apply)
  given SensitiveValue[EmailProofToken] with {}

final class EmailProofClaim private[auth] (
    val subject: String,
    val expiresAt: Instant,
    private val markerDigest: Array[Byte]
):
  def isExpiredAt(now: Instant): Boolean = !now.isBefore(expiresAt)

  def wasIssuedFor(marker: EmailProofMarker): Boolean =
    MessageDigest.isEqual(marker.digest, markerDigest)

// Signed, not encrypted: the link holder can read the subject.
object EmailProof:
  private val Separator = '.'
  private val ExpiryBytes = 8
  private val HeaderBytes = ExpiryBytes + 32
  private val base64UrlEncoder = Base64.getUrlEncoder.withoutPadding
  private val base64UrlDecoder = Base64.getUrlDecoder

  def sign(
      key: EmailProofKey,
      subject: String,
      marker: EmailProofMarker,
      expiresAt: Instant
  ): EmailProofToken =
    val subjectBytes = subject.getBytes(StandardCharsets.UTF_8)
    val payload = ByteBuffer
      .allocate(HeaderBytes + subjectBytes.length)
      .putLong(expiresAt.truncatedTo(ChronoUnit.SECONDS).getEpochSecond)
      .put(marker.digest)
      .put(subjectBytes)
      .array()
    EmailProofToken(
      s"${base64UrlEncoder.encodeToString(payload)}$Separator" +
        base64UrlEncoder.encodeToString(macOf(key, payload))
    )

  def authenticate(token: EmailProofToken, key: EmailProofKey): Option[EmailProofClaim] =
    val raw = token.value
    val separatorIndex = raw.indexOf(Separator)
    Option
      .when(separatorIndex >= 0 && separatorIndex == raw.lastIndexOf(Separator))(
        raw.splitAt(separatorIndex)
      )
      .flatMap { (encodedPayload, separatorAndMac) =>
        val encodedMac = separatorAndMac.drop(1)
        for
          payload <- Try(base64UrlDecoder.decode(encodedPayload)).toOption
          mac <- Try(base64UrlDecoder.decode(encodedMac)).toOption
          isCanonical = base64UrlEncoder.encodeToString(payload) == encodedPayload &&
            base64UrlEncoder.encodeToString(mac) == encodedMac
          if isCanonical && MessageDigest.isEqual(mac, macOf(key, payload))
          claim <- parseClaim(payload)
        yield claim
      }

  private def macOf(key: EmailProofKey, payload: Array[Byte]): Array[Byte] =
    val purposeBytes = key.purpose.keyLabel.getBytes(StandardCharsets.UTF_8)
    HmacSha256.digest(key.bytes, purposeBytes ++ Array(0.toByte) ++ payload)

  private def parseClaim(payload: Array[Byte]): Option[EmailProofClaim] =
    Option.when(payload.length >= HeaderBytes)(ByteBuffer.wrap(payload)).flatMap { buffer =>
      Try {
        val expiresAt = Instant.ofEpochSecond(buffer.getLong)
        val markerDigest = new Array[Byte](HeaderBytes - ExpiryBytes)
        buffer.get(markerDigest)
        val subject = StandardCharsets.UTF_8
          .newDecoder()
          .onMalformedInput(CodingErrorAction.REPORT)
          .onUnmappableCharacter(CodingErrorAction.REPORT)
          .decode(buffer.slice())
          .toString
        EmailProofClaim(subject, expiresAt, markerDigest)
      }.toOption
    }
