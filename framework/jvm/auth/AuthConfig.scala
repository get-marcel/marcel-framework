package marcel.auth

import cats.Order
import cats.data.{NonEmptyList, NonEmptySet}
import cats.syntax.all.*
import io.circe.{Codec, Decoder, Encoder}
import scala.collection.immutable.SortedSet
import scala.concurrent.duration.*

/** A login method an app offers on its sign-in page. Email/password is the framework default;
  * Google/GitHub appear only when the Marcel-Cloud OAuth broker is configured AND the method is
  * enabled for the app. The set is the single source of truth the default `login.html` reads (via
  * `GET /__marcel/auth/config`) to decide which buttons to render.
  */
enum LoginMethod:
  case EmailPassword, Google, GitHub

  /** Stable wire token used in `GET /__marcel/auth/config` and the broker `/oauth/<provider>/start`
    * path.
    */
  def wire: String = this match
    case EmailPassword => "email"
    case Google => "google"
    case GitHub => "github"

object LoginMethod:
  given Order[LoginMethod] = Order.by(_.ordinal)

  given Codec[LoginMethod] = Codec.from(
    Decoder.decodeString.emap { raw =>
      fromWire(raw).toRight(s"unknown login method: $raw")
    },
    Encoder.encodeString.contramap(_.wire)
  )

  val Default: NonEmptySet[LoginMethod] = NonEmptySet.one(LoginMethod.EmailPassword)

  def fromWire(raw: String): Option[LoginMethod] =
    raw.trim.toLowerCase match
      case "email" | "email_password" | "password" => Some(EmailPassword)
      case "google" => Some(Google)
      case "github" => Some(GitHub)
      case _ => None

  def fromWireCsv(raw: String): Either[String, NonEmptySet[LoginMethod]] =
    NonEmptyList
      .fromList(raw.split(",").toList.map(_.trim).filter(_.nonEmpty))
      .toRight("at least one login method is required")
      .flatMap(_.traverse(token => fromWire(token).toRight(s"unknown login method: $token")))
      .map(methods => NonEmptySet.of(methods.head, methods.tail*))

  extension (methods: NonEmptySet[LoginMethod])
    def toWireCsv: String = methods.toNonEmptyList.toList.map(_.wire).mkString(",")

/** Configuration for the Marcel-Cloud OAuth broker, when wired (the Studio hosts the broker).
  * All-or-nothing: present only when the deployment runs a broker and the app is allowed to use it.
  *
  *   - `startUrl`: the broker's per-provider start endpoint base (e.g.
  *     `https://auth.marcel.app/oauth`). The login page links to `<startUrl>/<provider>/start`.
  *   - `issuer`: the `iss` the broker stamps into its identity assertions; the app rejects an
  *     assertion whose `iss` differs.
  *   - `publicKey`: the broker's RSA public key. The app verifies the RS256 assertion signature
  *     against it — the broker holds the private half, the app only the public half, so there is no
  *     shared secret to leak.
  *   - `expectedAudience`: the app's own id (`MARCEL_APP_ID`). The app rejects an assertion whose
  *     `aud` isn't itself, which prevents replaying app A's assertion into app B.
  */
final case class BrokerConfig(
    startUrl: String,
    issuer: String,
    publicKey: java.security.interfaces.RSAPublicKey,
    expectedAudience: String
)

/** Per-app auth configuration assembled by `AppRunner` at boot.
  *
  *   - `secret`: HMAC-SHA256 signing key (64 random bytes). Persisted per-app by App Supervision
  *     (`~/.marcel/marcel-apps/<uuid>/data/auth-secret`) and injected via env. App authors NEVER
  *     touch this.
  *   - `tokenTtl`: how long an issued JWT stays valid. Default 7 days. No refresh tokens — clients
  *     re-login when expired.
  *   - `allowPublicRegistration`: if `false`, `POST /__marcel/auth/register` returns 403.
  *     `MarcelApp` opens it only for an open sign-up entry policy.
  *   - `bootstrapToken`: one-time-ish secret guarding `POST /__marcel/auth/bootstrap` (first-admin
  *     creation). Persisted per-app by App Supervision (`<appDir>/data/bootstrap-token`) and
  *     injected via env, exactly like `secret`. `None` in tests / single-app dev mode — the
  *     bootstrap endpoint then refuses every call (no token configured). The token only ever lives
  *     server-side (App Supervision reads it to mediate the call); it never reaches the browser.
  *   - `enabledLoginMethods`: which sign-in methods the app offers — an OPERATOR decision, chosen
  *     in the Studio and persisted per-app by App Supervision (`apps.login_methods`), which injects
  *     it via `MARCEL_ENABLED_LOGIN_METHODS` (per-app value shadows the deployment default).
  *     `EmailPassword` is NOT implied: a social-only app omits it and the password routes refuse
  *     with `METHOD_NOT_ENABLED`. Social methods count only when [[broker]] is set.
  *   - `broker`: the OAuth broker wiring, present only when a broker is deployed. `None` ⇒ social
  *     buttons never render and `POST /__marcel/auth/oauth/complete` refuses.
  */
final case class AuthConfig(
    secret: Array[Byte],
    tokenTtl: FiniteDuration = 7.days,
    allowPublicRegistration: Boolean = false,
    bootstrapToken: Option[String] = None,
    enabledLoginMethods: Set[LoginMethod] = Set(LoginMethod.EmailPassword),
    broker: Option[BrokerConfig] = None
):
  /** The methods actually offered: exactly what's enabled, except that a social method counts only
    * when the broker is wired (no broker ⇒ no social button could possibly work). Guard rail: if
    * that filtering empties the set (e.g. a google-only app on a deployment whose broker
    * disappeared), fall back to email/password — a password form nobody can use still beats an app
    * with no login surface at all, and it keeps `/auth/login` answering something meaningful.
    * SECURITY NOTE: this fallback can silently reopen email/password (and, with
    * `allowPublicRegistration`, self-signup) on an app the operator meant to be social-only —
    * `AppRunner.resolveEnabledLoginMethods` warns loudly at boot when it engages so the change of
    * access model is never fully silent.
    */
  def resolvedLoginMethods: Set[LoginMethod] =
    AuthConfig
      .resolveEnabledLoginMethods(
        configuredLoginMethods = NonEmptySet
          .fromSet(SortedSet.from(enabledLoginMethods)(using Ordering.by(_.ordinal)))
          .getOrElse(LoginMethod.Default),
        isBrokerConfigured = broker.isDefined
      )
      .toSortedSet

object AuthConfig:
  def resolveEnabledLoginMethods(
      configuredLoginMethods: NonEmptySet[LoginMethod],
      isBrokerConfigured: Boolean
  ): NonEmptySet[LoginMethod] =
    NonEmptySet
      .fromSet(
        configuredLoginMethods
          .filter(method => method == LoginMethod.EmailPassword || isBrokerConfigured)
      )
      .getOrElse(LoginMethod.Default)

  /** Convenience for tests / single-app dev mode (no App Supervision): random ephemeral secret,
    * defaults elsewhere. JWTs signed in this run will not validate after restart. Uses the
    * non-blocking `SecureRandom()` so tests constructing many `RuntimeOptions` aren't slow.
    */
  def randomEphemeral(): AuthConfig =
    val bytes = new Array[Byte](64)
    new java.security.SecureRandom().nextBytes(bytes)
    AuthConfig(secret = bytes)
