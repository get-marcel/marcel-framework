package marcel.test

import com.auth0.jwt.JWT
import com.auth0.jwt.algorithms.Algorithm
import marcel.auth.{BrokerAssertion, BrokerConfig, BrokerKeys}
import munit.FunSuite

import java.security.KeyPairGenerator
import java.security.interfaces.{RSAPrivateKey, RSAPublicKey}
import java.util.Date

/** Covers the framework half of the OAuth broker contract: verifying a broker-minted RS256 identity
  * assertion. The broker (studio) holds the private key and signs; the app holds the public half
  * and verifies. The security-critical checks are signature, issuer, and audience — the audience
  * binding is what stops app A's assertion being replayed into app B.
  */
class BrokerAssertionSpec extends FunSuite:

  private val keyPair =
    val gen = KeyPairGenerator.getInstance("RSA")
    gen.initialize(2048)
    gen.generateKeyPair()

  private val publicKey = keyPair.getPublic.asInstanceOf[RSAPublicKey]
  private val privateKey = keyPair.getPrivate.asInstanceOf[RSAPrivateKey]

  private val Issuer = "https://auth.marcel.app"
  private val AppId = "app-uuid-123"

  private def cfg(
      pub: RSAPublicKey = publicKey,
      issuer: String = Issuer,
      aud: String = AppId
  ): BrokerConfig =
    BrokerConfig(
      startUrl = "https://auth.marcel.app/oauth",
      issuer = issuer,
      publicKey = pub,
      expectedAudience = aud
    )

  /** Mint an assertion the way the broker would. `expSecondsFromNow` lets a test forge an expired
    * one; `key` lets a test sign with the wrong key to forge a bad signature.
    */
  private def mint(
      issuer: String = Issuer,
      aud: String = AppId,
      provider: String = "google",
      subject: String = "google-sub-1",
      email: String = "alice@x.com",
      expSecondsFromNow: Long = 60,
      key: RSAPrivateKey = privateKey,
      omitProvider: Boolean = false
  ): String =
    val now = System.currentTimeMillis()
    val builder = JWT
      .create()
      .withIssuer(issuer)
      .withAudience(aud)
      .withSubject(s"$provider:$subject")
      .withClaim("subject", subject)
      .withClaim("email", email)
      .withIssuedAt(new Date(now))
      .withExpiresAt(new Date(now + expSecondsFromNow * 1000))
    val withProvider = if omitProvider then builder else builder.withClaim("provider", provider)
    withProvider.sign(Algorithm.RSA256(null, key))

  test("a well-formed assertion verifies and yields the identity"):
    BrokerAssertion.verify(cfg(), mint()) match
      case Right(id) =>
        assertEquals(id.provider, "google")
        assertEquals(id.subjectId, "google-sub-1")
        assertEquals(id.email, "alice@x.com")
      case Left(err) => fail(s"expected Right, got Left($err)")

  test("an assertion for a DIFFERENT app (aud mismatch) is rejected — confused-deputy guard"):
    val token = mint(aud = "some-other-app")
    assertEquals(BrokerAssertion.verify(cfg(), token), Left(BrokerAssertion.Error.WrongAudience))

  test("an assertion from a different issuer is rejected"):
    val token = mint(issuer = "https://evil.example")
    assertEquals(BrokerAssertion.verify(cfg(), token), Left(BrokerAssertion.Error.WrongIssuer))

  test("an expired assertion is rejected"):
    val token = mint(expSecondsFromNow = -10)
    assertEquals(BrokerAssertion.verify(cfg(), token), Left(BrokerAssertion.Error.Expired))

  test("an assertion signed by the wrong key (bad signature) is rejected"):
    val otherGen = KeyPairGenerator.getInstance("RSA")
    otherGen.initialize(2048)
    val otherKey = otherGen.generateKeyPair().getPrivate.asInstanceOf[RSAPrivateKey]
    val token = mint(key = otherKey)
    assertEquals(BrokerAssertion.verify(cfg(), token), Left(BrokerAssertion.Error.BadSignature))

  test("an assertion missing the provider claim is rejected"):
    val token = mint(omitProvider = true)
    assertEquals(BrokerAssertion.verify(cfg(), token), Left(BrokerAssertion.Error.MissingClaim))

  test("an assertion naming an unknown provider is rejected (fail closed)"):
    val token = mint(provider = "evilcorp")
    assertEquals(BrokerAssertion.verify(cfg(), token), Left(BrokerAssertion.Error.MissingClaim))

  test("a github assertion verifies (the other known provider)"):
    BrokerAssertion.verify(cfg(), mint(provider = "github", subject = "42")) match
      case Right(id) => assertEquals(id.provider, "github")
      case Left(err) => fail(s"expected Right, got Left($err)")

  test("BrokerKeys.parsePublicKey round-trips a PEM-wrapped X.509 public key"):
    val der = java.util.Base64.getEncoder.encodeToString(publicKey.getEncoded)
    val pem = s"-----BEGIN PUBLIC KEY-----\n$der\n-----END PUBLIC KEY-----"
    val parsed = BrokerKeys.parsePublicKey(pem)
    assertEquals(parsed.getEncoded.toSeq, publicKey.getEncoded.toSeq)
    // And a bare base64 (no PEM header) parses identically.
    assertEquals(BrokerKeys.parsePublicKey(der).getEncoded.toSeq, publicKey.getEncoded.toSeq)
