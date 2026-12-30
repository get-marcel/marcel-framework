package marcel.server

import cats.data.NonEmptySet
import cats.effect.IO
import cats.syntax.all.*
import com.comcast.ip4s.{Host, Ipv4Address, Ipv6Address, Port, host, ipv6}
import io.circe.Json
import io.circe.parser.decode
import marcel.auth.{BrokerConfig, BrokerKeys, LoginMethod}
import marcel.effects.{
  LocalFileStorage,
  Mailbox,
  PlatformEmailSettings,
  ResendApiKey,
  S3FileStorage,
  S3FileStorageConfig
}
import marcel.i18n.Locale
import marcel.runtime.Promotion
import marcel.runtime.publication.IndexRequirement
import marcel.runtime.store.{FlyMachineId, MachineAddress, S3EventLogConfig}

import java.net.URI
import java.nio.file.{Path, Paths}
import java.security.interfaces.RSAPublicKey
import java.time.Instant
import scala.util.Try
import scala.util.control.NonFatal

/** Whether the app's machines hand it over among themselves. */
enum HandoffSetup:
  case On(address: MachineAddress)

  /** Not on Fly, without a log in S3, or with a supervisor. */
  case Off

  /** `MARCEL_HOST` is `host`, which the other machines cannot reach. */
  case Unreachable(host: Host)

  def machine: Option[MachineAddress] = this match
    case On(address) => Some(address)
    case Off | Unreachable(_) => None

  /** Where the app listens if `MARCEL_HOST` does not say. */
  def defaultHost: Host = this match
    // Fly's private network needs the IPv6 of "::".
    case On(_) => ipv6"::"
    case Off | Unreachable(_) => host"0.0.0.0"

object HandoffSetup:
  val EnvFlyMachineId = "FLY_MACHINE_ID"
  val EnvFlyPrivateIp = "FLY_PRIVATE_IP"

  /** For an app with an S3 log that no supervisor promotes. */
  def parse(
      env: Map[String, String],
      port: Port,
      host: Option[Host]
  ): Either[String, HandoffSetup] =
    (EnvParsing.trimmed(env, EnvFlyMachineId), EnvParsing.trimmed(env, EnvFlyPrivateIp)) match
      case (None, None) => Right(Off)
      case (Some(id), Some(rawIp)) =>
        Ipv6Address
          .fromString(rawIp)
          .toRight(s"$EnvFlyPrivateIp is not an IPv6 address: '$rawIp'")
          .map(ip =>
            host.filterNot(isReachableOverIpv6) match
              case Some(unreachable) => Unreachable(unreachable)
              case None => On(MachineAddress(FlyMachineId(id), s"http://[$ip]:$port"))
          )
      case _ => Left(s"$EnvFlyMachineId and $EnvFlyPrivateIp must be set together, as Fly does")

  private def isReachableOverIpv6(host: Host): Boolean = host match
    case ip: Ipv6Address => !ip.isLoopback
    case _: Ipv4Address => false
    case name => name.toString != "localhost"

/** The app runtime env boundary: variables are parsed here, once, at boot. */
final case class AppEnv(
    host: Host,
    port: Port,
    handoff: HandoffSetup,
    dbPath: Path,
    appName: String,
    webDir: fs2.io.file.Path,
    viewsJar: Option[Path],
    publicUrl: AppPublicUrl,
    indexRequirement: IndexRequirement,
    promotion: Promotion,
    appId: Option[String],
    secrets: Map[String, String],
    fileStorage: FileStorageEnv,
    s3EventLog: Option[S3EventLogEnv],
    httpSecurity: HttpSecurityEnv,
    localeOverride: Option[Locale],
    platformEmail: Option[PlatformEmailSettings],
    auth: AuthEnv
)

// The CLI loads this object without ip4s on its class path.
object AppEnv:
  val EnvHost = "MARCEL_HOST"
  val EnvPort = "MARCEL_PORT"
  val EnvDbPath = "MARCEL_DB_PATH"
  val EnvAppName = "MARCEL_APP_NAME"
  val EnvWebDir = "MARCEL_WEB_DIR"
  // Set by `marcel dev`; a published build carries its views in its jar.
  val EnvViewsJar = "MARCEL_VIEWS_JAR"
  // Set by every spawn of a published build; dev runs leave it unset.
  val EnvRequirePublishedIndex = "MARCEL_REQUIRE_PUBLISHED_INDEX"
  val EnvPromotion = "MARCEL_PROMOTION"
  val EnvAppId = "MARCEL_APP_ID"

  val EnvLocale = "MARCEL_LOCALE"

  // lazy val: sys.env copies the environment on every access.
  lazy val processEnv: Map[String, String] = sys.env

  def parse(env: Map[String, String]): Either[String, AppEnv] =
    for
      port <- parsePort(env)
      dbPath <- EnvParsing.required(env, EnvDbPath).map(Paths.get(_))
      appName <- EnvParsing.required(env, EnvAppName)
      webDir <- EnvParsing.required(env, EnvWebDir)
      publicUrl <- AppPublicUrlEnv.parse(env)
      indexRequirement <- parseIndexRequirement(env)
      localeOverride <- parseLocaleOverride(env)
      platformEmail <- PlatformEmailEnv.parse(env)
      secrets <- SecretsEnv
        .parse(env)
        .left
        .map(message => s"failed to parse ${SecretsEnv.EnvSecrets}: $message")
      auth <- AuthEnv.parse(env)
      promotion <- parsePromotion(env, auth.secretSource)
      s3EventLog = S3EventLogEnv.parse(env)
      configuredHost <- parseHost(env)
      handoff <-
        if s3EventLog.isEmpty || promotion != Promotion.AtBoot then Right(HandoffSetup.Off)
        else HandoffSetup.parse(env, port, configuredHost)
      host = configuredHost.getOrElse(handoff.defaultHost)
    yield AppEnv(
      host = host,
      port = port,
      handoff = handoff,
      dbPath = dbPath,
      appName = appName,
      webDir = fs2.io.file.Path(webDir),
      viewsJar = EnvParsing.trimmed(env, EnvViewsJar).map(Paths.get(_)),
      publicUrl = publicUrl,
      indexRequirement = indexRequirement,
      promotion = promotion,
      appId = EnvParsing.trimmed(env, EnvAppId),
      secrets = secrets,
      fileStorage = FileStorageEnv.parse(env),
      s3EventLog = s3EventLog,
      httpSecurity = HttpSecurityEnv.parse(env),
      localeOverride = localeOverride,
      platformEmail = platformEmail,
      auth = auth
    )

  private def parseHost(env: Map[String, String]): Either[String, Option[Host]] =
    EnvParsing
      .trimmed(env, EnvHost)
      .traverse(raw =>
        Host.fromString(raw).toRight(s"$EnvHost is not a host or IP address: '$raw'")
      )

  private def parsePort(env: Map[String, String]): Either[String, Port] =
    EnvParsing
      .required(env, EnvPort)
      .flatMap(raw =>
        raw.toIntOption
          .toRight(s"$EnvPort is not an integer")
          .flatMap(number => Port.fromInt(number).toRight(s"invalid $EnvPort: $raw"))
      )

  private def parseIndexRequirement(env: Map[String, String]): Either[String, IndexRequirement] =
    EnvParsing.trimmed(env, EnvRequirePublishedIndex) match
      case Some("1" | "true") => Right(IndexRequirement.Published)
      case None | Some("0" | "false") => Right(IndexRequirement.PublishedOrSource)
      case Some(other) =>
        Left(s"$EnvRequirePublishedIndex must be 1, true, 0 or false, not '$other'")

  private def parsePromotion(
      env: Map[String, String],
      authSecret: AuthSecretSource
  ): Either[String, Promotion] =
    EnvParsing.trimmed(env, EnvPromotion) match
      case None | Some("by-supervisor") => Right(Promotion.BySupervisor)
      case Some("at-boot") =>
        Either.cond(
          authSecret != AuthSecretSource.Ephemeral,
          Promotion.AtBoot,
          s"$EnvPromotion=at-boot needs ${AuthSecretSource.EnvSecret} or " +
            s"${AuthSecretSource.EnvSecretPath}: a random secret signs everyone out on restart"
        )
      case Some(other) =>
        Left(s"$EnvPromotion must be at-boot or by-supervisor, not '$other'")

  private def parseLocaleOverride(
      env: Map[String, String]
  ): Either[String, Option[Locale]] =
    EnvParsing.trimmed(env, EnvLocale) match
      case None => Right(None)
      case Some(tag) =>
        Locale
          .fromTag(tag)
          .map(Some(_))
          .toRight(
            s"$EnvLocale is not a known locale tag: '$tag' " +
              s"(expected ${Locale.values.map(_.tag).mkString("|")})"
          )

object PlatformEmailEnv:
  val EnvApiKey = "MARCEL_PLATFORM_RESEND_API_KEY"
  val EnvSender = "MARCEL_PLATFORM_EMAIL_FROM"

  def parse(env: Map[String, String]): Either[String, Option[PlatformEmailSettings]] =
    (
      EnvParsing.trimmed(env, EnvApiKey).flatMap(ResendApiKey.parse),
      EnvParsing.trimmed(env, EnvSender)
    ) match
      case (None, None) => Right(None)
      case (Some(_), None) => Left(s"$EnvSender is required when $EnvApiKey is set")
      case (None, Some(_)) => Left(s"$EnvApiKey is required when $EnvSender is set")
      case (Some(apiKey), Some(rawSender)) =>
        Mailbox
          .parse(rawSender)
          .map(sender => Some(PlatformEmailSettings(apiKey, sender.address)))
          .left
          .map(_ => s"$EnvSender is not a valid sender: '$rawSender'")

final case class AppPublicUrl private (root: URI):
  def resolve(path: String): URI = root.resolve(path.stripPrefix("/"))

  /** The path the app is served under, ending in `/`: `/`, or `/apps/<slug>/` behind a proxy. */
  def basePath: String = root.getRawPath

object AppPublicUrl:

  private[marcel] val forScenarios: AppPublicUrl =
    new AppPublicUrl(URI.create("https://scenario.marcel.test/"))

  /** Stands in for the URL that only a running server knows. */
  private[marcel] val whileBuilding: AppPublicUrl =
    new AppPublicUrl(URI.create("https://build.marcel.test/"))

  def parse(raw: String): Option[AppPublicUrl] =
    Try(new URI(if raw.endsWith("/") then raw else raw + "/")).toOption
      .filter(uri =>
        Option(uri.getScheme).exists(scheme => scheme == "http" || scheme == "https") &&
          Option(uri.getHost).isDefined && uri.getRawQuery == null && uri.getRawFragment == null
      )
      .map(AppPublicUrl(_))

object AppPublicUrlEnv:
  val EnvAppPublicUrl = "MARCEL_APP_PUBLIC_URL"

  def parse(env: Map[String, String]): Either[String, AppPublicUrl] =
    EnvParsing
      .required(env, EnvAppPublicUrl)
      .flatMap(raw =>
        AppPublicUrl
          .parse(raw.trim)
          .toRight(s"$EnvAppPublicUrl is not an absolute http(s) URL with a host: '$raw'")
      )

/** `MARCEL_SECRETS` — the app's secret map, as one JSON object. */
object SecretsEnv:
  val EnvSecrets = "MARCEL_SECRETS"

  /** `Left` carries the raw decode message; each composition root prefixes its own context. */
  def parse(env: Map[String, String]): Either[String, Map[String, String]] =
    env.get(EnvSecrets) match
      case None => Right(Map.empty)
      case Some(json) => decode[Map[String, String]](json).left.map(_.getMessage)

  def render(secrets: Map[String, String]): String =
    Json
      .fromFields(secrets.toList.sortBy(_._1).map((key, value) => key -> Json.fromString(value)))
      .noSpaces

/** The file-storage backend the environment selects: `MARCEL_S3_FILE_STORAGE_BUCKET`, then
  * `MARCEL_FILE_STORAGE_ROOT`, then a temp-dir fallback. Selecting performs no I/O and always
  * yields a backend.
  */
enum FileStorageEnv:
  case S3(config: S3FileStorageConfig, region: String)
  case LocalDisk(root: Path, publicPrefix: String)

  /** Neither var set: files land in an ephemeral tmpdir. Total by design, but config DRIFT at the
    * prod boundary — [[AppRunner]] warns loudly when it sees this branch.
    */
  case TempDirFallback(root: Path, publicPrefix: String)

object FileStorageEnv:
  val DefaultRegion = "us-east-1"

  /** Total by construction: the S3 branch is entered only with an already-trimmed, non-blank
    * bucket, so there is no failure to swallow (and no way to silently downgrade a configured
    * bucket to the ephemeral tmpdir, which would make `AppRunner`'s warning lie about the config).
    */
  def parse(env: Map[String, String]): FileStorageEnv =
    val publicPrefix = publicPrefixOf(env)
    EnvParsing.trimmed(env, S3FileStorage.EnvBucket) match
      case Some(bucket) => s3Of(env, bucket, publicPrefix)
      case None =>
        EnvParsing.trimmed(env, LocalFileStorage.EnvRoot) match
          case Some(root) => LocalDisk(Path.of(root), publicPrefix)
          case None => tempDirFallback(publicPrefix)

  /** S3-only parse for `S3FileStorage.fromEnv()`, which must fail loudly rather than build a client
    * against a missing or blank bucket.
    */
  def parseS3(env: Map[String, String]): Either[String, FileStorageEnv.S3] =
    EnvParsing
      .trimmed(env, S3FileStorage.EnvBucket)
      .toRight(s"missing env var ${S3FileStorage.EnvBucket}")
      .map(bucket => s3Of(env, bucket, publicPrefixOf(env)))

  private def s3Of(
      env: Map[String, String],
      bucket: String,
      publicPrefix: String
  ): FileStorageEnv.S3 =
    S3(
      config = S3FileStorageConfig(
        bucket = bucket,
        keyPrefix = env.getOrElse(S3FileStorage.EnvKeyPrefix, ""),
        // Trimmed like every other value here: a padded base URL would produce invalid links.
        publicBaseUrl = EnvParsing.trimmed(env, S3FileStorage.EnvPublicBaseUrl),
        publicPrefix = publicPrefix
      ),
      // Falls back to the shared region vars, so the bucket alone is enough.
      region = EnvParsing.firstNonEmpty(
        env,
        List(S3FileStorage.EnvRegion, AwsRegionEnv.EnvMarcelRegion, AwsRegionEnv.EnvAwsRegion)
      )(DefaultRegion)
    )

  def fromProcessEnv(): FileStorageEnv = parse(AppEnv.processEnv)

  /** The app's public serve-route prefix. Boundary exception: it is the DEFAULT param value of
    * `LocalFileStorage`'s constructor, which app code calls directly (`LocalFileStorage(root)`), so
    * it cannot be threaded from the composition root.
    */
  def publicPrefixFromProcessEnv: String = publicPrefixOf(AppEnv.processEnv)

  private def publicPrefixOf(env: Map[String, String]): String =
    env.getOrElse(LocalFileStorage.EnvPublicPrefix, LocalFileStorage.DefaultPublicPrefix)

  private def tempDirFallback(publicPrefix: String): FileStorageEnv =
    TempDirFallback(
      Path.of(System.getProperty("java.io.tmpdir")).resolve("marcel-files"),
      publicPrefix
    )

/** Shared AWS region vars — both S3 clients fall back to these before their own default. */
object AwsRegionEnv:
  val EnvMarcelRegion = "MARCEL_AWS_REGION"
  val EnvAwsRegion = "AWS_REGION"

/** Static credentials for a dev/MinIO endpoint override. Only meaningful alongside an endpoint:
  * against real S3 the SDK's default credential chain (instance role) applies.
  */
final case class S3StaticCredentials(accessKey: String, secretKey: String)

/** An `endpointOverride` + path-style wiring (MinIO / dev), optionally with static credentials. */
final case class S3EndpointOverride(uri: String, credentials: Option[S3StaticCredentials])

/** Client wiring for the canonical S3 event log. Present only when `MARCEL_S3_EVENT_LOG_BUCKET` is
  * set — without it the durability flip stays OFF (local SQLite is the log, `Shipper.noop`).
  */
final case class S3EventLogEnv(
    bucket: String,
    region: String,
    endpoint: Option[S3EndpointOverride],
    segmentReadConcurrency: Int,
    lease: S3EventLogConfig
)

object S3EventLogEnv:
  val EnvBucket = "MARCEL_S3_EVENT_LOG_BUCKET"
  val EnvEndpoint = "MARCEL_S3_EVENT_LOG_ENDPOINT"
  val EnvAccessKey = "MARCEL_S3_EVENT_LOG_ACCESS_KEY"
  val EnvSecretKey = "MARCEL_S3_EVENT_LOG_SECRET_KEY"
  val EnvReadConcurrency = "MARCEL_S3_EVENT_LOG_READ_CONCURRENCY"
  val EnvLeaseTtlMs = "MARCEL_S3_EVENT_LOG_TTL_MS"
  val EnvLeaseRenewMs = "MARCEL_S3_EVENT_LOG_RENEW_MS"

  /** Concurrency cap for the boot-time segment GETs and for compaction's repack reads. This is NOT
    * an S3 throttle (S3 sustains 5,500 GET/s per prefix); it bounds THIS process — the number of
    * segment bodies held in flight (heap) and the SDK's HTTP connection pool.
    */
  val DefaultSegmentReadConcurrency = 48

  val DefaultRegion = "us-east-1"

  def parse(env: Map[String, String]): Option[S3EventLogEnv] =
    EnvParsing
      .trimmed(env, EnvBucket)
      .map(bucket =>
        S3EventLogEnv(
          bucket = bucket,
          // A blank MARCEL_AWS_REGION must not hide AWS_REGION.
          region = EnvParsing.firstNonEmpty(
            env,
            List(AwsRegionEnv.EnvMarcelRegion, AwsRegionEnv.EnvAwsRegion)
          )(DefaultRegion),
          endpoint = EnvParsing
            .trimmed(env, EnvEndpoint)
            .map(uri =>
              S3EndpointOverride(
                uri = uri,
                credentials = EnvParsing
                  .trimmed(env, EnvAccessKey)
                  .zip(EnvParsing.trimmed(env, EnvSecretKey))
                  .map { case (accessKey, secretKey) =>
                    S3StaticCredentials(accessKey, secretKey)
                  }
              )
            ),
          segmentReadConcurrency = env
            .get(EnvReadConcurrency)
            .flatMap(_.toIntOption)
            .filter(_ > 0)
            .getOrElse(DefaultSegmentReadConcurrency),
          lease = leaseOf(env)
        )
      )

  /** The lease settings alone, which apply even when no bucket is set. */
  def leaseOf(env: Map[String, String]): S3EventLogConfig =
    S3EventLogConfig(
      ttlMs =
        env.get(EnvLeaseTtlMs).flatMap(_.toLongOption).getOrElse(S3EventLogConfig.DefaultTtlMs),
      renewMs =
        env.get(EnvLeaseRenewMs).flatMap(_.toLongOption).getOrElse(S3EventLogConfig.DefaultRenewMs)
    )

  def fromProcessEnv(): Option[S3EventLogEnv] = parse(AppEnv.processEnv)

/** Where the JWT signing secret comes from. The env layer resolves the LOCATION (including the
  * indirection where `MARCEL_AUTH_SECRET_PATH` names a file whose bytes are the secret); reading it
  * is `SecretLoader`'s IO.
  */
enum AuthSecretSource:
  /** `MARCEL_AUTH_SECRET` — base64-encoded raw bytes (dev / CI override). */
  case Inline(base64: String)

  /** `MARCEL_AUTH_SECRET_PATH` — a file of raw bytes, what a supervisor points at per app. */
  case File(path: Path)

  /** Neither set: a random ephemeral secret + WARN. Tests / single-app dev mode. */
  case Ephemeral

object AuthSecretSource:
  val EnvSecret = "MARCEL_AUTH_SECRET"
  val EnvSecretPath = "MARCEL_AUTH_SECRET_PATH"

  def parse(env: Map[String, String]): AuthSecretSource =
    // Blank means unset: an empty signing key fails only at the first login.
    EnvParsing.trimmed(env, EnvSecret) match
      case Some(base64) => Inline(base64)
      case None =>
        env.get(EnvSecretPath) match
          case Some(path) => File(Path.of(path))
          case None => Ephemeral

/** Where the first-admin bootstrap token comes from — same location/read split as
  * [[AuthSecretSource]].
  */
enum BootstrapTokenSource:
  /** `MARCEL_BOOTSTRAP_TOKEN` — the token string directly. */
  case Inline(token: String)

  /** `MARCEL_BOOTSTRAP_TOKEN_PATH` — a file whose contents are the token. */
  case File(path: Path)

  /** Neither set: the bootstrap endpoint refuses every call rather than becoming an open faucet. */
  case Absent

object BootstrapTokenSource:
  val EnvBootstrapToken = "MARCEL_BOOTSTRAP_TOKEN"
  val EnvBootstrapTokenPath = "MARCEL_BOOTSTRAP_TOKEN_PATH"

  def parse(env: Map[String, String]): BootstrapTokenSource =
    // Blank means unset, so the token path still applies.
    EnvParsing.trimmed(env, EnvBootstrapToken) match
      case Some(token) => Inline(token)
      case None =>
        env.get(EnvBootstrapTokenPath) match
          case Some(path) => File(Path.of(path))
          case None => Absent

final case class AuthEnv(
    secretSource: AuthSecretSource,
    bootstrapTokenSource: BootstrapTokenSource,
    broker: Option[BrokerConfig],
    configuredLoginMethods: NonEmptySet[LoginMethod]
)

object AuthEnv:
  def parse(env: Map[String, String]): Either[String, AuthEnv] =
    for
      broker <- BrokerEnv.parse(env)
      loginMethods <- EnabledLoginMethodsEnv.parse(env)
    yield AuthEnv(
      secretSource = AuthSecretSource.parse(env),
      bootstrapTokenSource = BootstrapTokenSource.parse(env),
      broker = broker,
      configuredLoginMethods = loginMethods
    )

/** The OAuth broker wiring. `None` when the broker isn't deployed for this app. */
object BrokerEnv:
  val EnvStartUrl = "MARCEL_BROKER_START_URL"
  val EnvIssuer = "MARCEL_BROKER_ISSUER"
  val EnvPublicKey = "MARCEL_BROKER_PUBLIC_KEY"

  /** Needs all of: start URL, issuer, public key, and the app's own id (the assertion audience).
    *
    * "Is the broker meant for THIS app?" is signaled by the app-EXCLUSIVE vars (`START_URL` /
    * `PUBLIC_KEY`) — the broker's own process sets `ISSUER` (and the PRIVATE key), so in a shared
    * env deployment a stray `MARCEL_BROKER_ISSUER` can leak to the app without the app-facing vars.
    * Treat issuer-alone as "broker off" (don't crash the app); fail only once an app-facing var is
    * present but the rest of the set (incl. `MARCEL_APP_ID`) is missing. A malformed public key
    * also fails — a misconfigured broker should fail boot loudly, not silently disable social
    * login.
    */
  def parse(env: Map[String, String]): Either[String, Option[BrokerConfig]] =
    val startUrl = EnvParsing.trimmed(env, EnvStartUrl)
    val issuer = EnvParsing.trimmed(env, EnvIssuer)
    val publicKey = EnvParsing.trimmed(env, EnvPublicKey)
    val appId = EnvParsing.trimmed(env, AppEnv.EnvAppId)
    if startUrl.isEmpty && publicKey.isEmpty then Right(None)
    else
      val missing = List(
        EnvStartUrl -> startUrl,
        EnvIssuer -> issuer,
        EnvPublicKey -> publicKey,
        AppEnv.EnvAppId -> appId
      ).collect { case (name, None) => name }
      if missing.nonEmpty then
        Left(s"incomplete OAuth broker configuration; missing: ${missing.sorted.mkString(", ")}")
      else
        parseRsaPublicKey(publicKey.get).map(key =>
          Some(
            BrokerConfig(
              startUrl = startUrl.get,
              issuer = issuer.get,
              publicKey = key,
              expectedAudience = appId.get
            )
          )
        )

  private def parseRsaPublicKey(rawPublicKey: String): Either[String, RSAPublicKey] =
    try Right(BrokerKeys.parsePublicKey(rawPublicKey))
    catch case NonFatal(error) => Left(s"invalid $EnvPublicKey: ${error.getMessage}")

/** `MARCEL_ENABLED_LOGIN_METHODS` — comma-separated wire tokens (e.g. `email,google,github`). The
  * value is taken VERBATIM: email/password is offered only when listed, so a google-only app really
  * has no password surface. Absent ⇒ email/password only (never zero methods). Whether a SOCIAL
  * method survives depends on the broker — `AuthConfig.resolveEnabledLoginMethods` decides that.
  */
object EnabledLoginMethodsEnv:
  val EnvEnabledLoginMethods = "MARCEL_ENABLED_LOGIN_METHODS"

  def parse(env: Map[String, String]): Either[String, NonEmptySet[LoginMethod]] =
    EnvParsing.trimmed(env, EnvEnabledLoginMethods) match
      case None => Right(LoginMethod.Default)
      case Some(raw) =>
        LoginMethod.fromWireCsv(raw).left.map(error => s"$EnvEnabledLoginMethods: $error")

/** The outermost HTTP layers' configuration (see `MarcelServer.secureApp`).
  *
  * CORS is OFF by default. The app's page and its fetch/WS calls share one origin, embedded in a
  * platform's preview iframe or not, so no cross-origin request exists in the sanctioned
  * architecture. `MARCEL_CORS_ALLOW_ALL=true` allows every origin, for local experiments that hit
  * an app port directly.
  *
  * The default CSP assumes the framework's app shape: same-origin scripts only (no inline —
  * index.html and the auth pages load external .js files), Tyrian's inline style attributes, Google
  * Fonts, same-origin fetch/WS, and framing by a platform UI on localhost:8081. Override granularly
  * with `MARCEL_CSP_FRAME_ANCESTORS` (e.g. when that UI runs on another host) or wholesale with
  * `MARCEL_CSP`.
  *
  * `allowedOrigins` extends the CSRF origin check (see `OriginPolicy`) beyond the app's OWN origin.
  * Empty by default, and normally stays empty: in the sanctioned architecture the app's page and
  * its fetch/WS calls share one origin, whether it is reached as `<slug>.<domain>`, as
  * `<domain>/apps/<slug>/...` in a preview iframe, or as `localhost:<port>` in dev — the app
  * reconstructs that origin per request from `X-Forwarded-Host`/`-Proto`. The var exists for
  * deployments that legitimately serve one app under a second hostname.
  *
  * `rejectedAllowedOriginEntries` carries the entries of that var that did not parse. Parsing stays
  * total (a typo must not stop an app from booting, and must not widen the policy either), but the
  * entries are kept so `MarcelServer.run` can warn at boot — otherwise a misspelled origin shows up
  * only as unexplained 403s.
  */
final case class HttpSecurityEnv(
    contentSecurityPolicy: String,
    corsAllowAll: Boolean,
    allowedOrigins: Set[WebOrigin],
    rejectedAllowedOriginEntries: List[String],
    trustedProxyHops: Int
)

object HttpSecurityEnv:
  val EnvCsp = "MARCEL_CSP"
  val EnvCspFrameAncestors = "MARCEL_CSP_FRAME_ANCESTORS"
  val EnvCorsAllowAll = "MARCEL_CORS_ALLOW_ALL"
  val EnvAllowedOrigins = "MARCEL_ALLOWED_ORIGINS"
  val EnvTrustedProxyHops = "MARCEL_TRUSTED_PROXY_HOPS"
  val DefaultFrameAncestors = "'self' http://localhost:8081"

  /** How many proxies between the browser and this process append to `X-Forwarded-For`. A TLS proxy
    * in front of a router is 2; one proxy alone is 1, which is also the default — the safe one,
    * since UNDER-counting hops lands on an entry a nearer proxy wrote (unspoofable) while
    * over-counting would land on client-controlled text. Set by whoever deploys the app and knows
    * the topology; never read by app code. See [[ClientAddress]].
    */
  val DefaultTrustedProxyHops: Int = 1

  /** Both overrides are trimmed-and-non-blank, never bare `getOrElse`: a blank `MARCEL_CSP` would
    * REPLACE the restrictive default with an empty policy (dropping every browser protection the
    * app ships with), and a blank `MARCEL_CSP_FRAME_ANCESTORS` would emit an invalid
    * `frame-ancestors` directive. An unset var and a var set to whitespace mean the same thing
    * here: use the default.
    */
  def parse(env: Map[String, String]): HttpSecurityEnv =
    val frameAncestors =
      EnvParsing.trimmed(env, EnvCspFrameAncestors).getOrElse(DefaultFrameAncestors)
    val allowedOrigins = EnvParsing
      .trimmed(env, EnvAllowedOrigins)
      .fold(AllowedOriginList(Set.empty, Nil))(WebOrigin.parseList)
    HttpSecurityEnv(
      contentSecurityPolicy =
        EnvParsing.trimmed(env, EnvCsp).getOrElse(defaultPolicy(frameAncestors)),
      corsAllowAll = EnvParsing.isEnabled(env, EnvCorsAllowAll),
      allowedOrigins = allowedOrigins.accepted,
      rejectedAllowedOriginEntries = allowedOrigins.rejected,
      trustedProxyHops = trustedProxyHops(env)
    )

  /** A non-numeric or non-positive value falls back to the default rather than crashing the app:
    * the var is topology configuration, and a typo must degrade the limiter's weakest layer, not
    * take the app down.
    */
  private def trustedProxyHops(env: Map[String, String]): Int =
    EnvParsing
      .trimmed(env, EnvTrustedProxyHops)
      .flatMap(_.toIntOption)
      .filter(_ >= 1)
      .getOrElse(DefaultTrustedProxyHops)

  /** Cached: this is `MarcelServer.run`'s default argument, re-evaluated on every call, and the
    * process environment never changes.
    */
  lazy val fromProcessEnv: HttpSecurityEnv = parse(AppEnv.processEnv)

  private def defaultPolicy(frameAncestors: String): String =
    List(
      "default-src 'self'",
      "script-src 'self'",
      "style-src 'self' 'unsafe-inline' https://fonts.googleapis.com",
      "font-src 'self' https://fonts.gstatic.com",
      "img-src 'self' data: blob: https:",
      // 'self' covers same-origin ws:/wss: upgrades in CSP3-conformant browsers; listing bare
      // ws:/wss: schemes here would re-open egress to arbitrary hosts.
      "connect-src 'self'",
      s"frame-ancestors $frameAncestors",
      "base-uri 'self'",
      "form-action 'self'",
      "object-src 'none'"
    ).mkString("; ")

/** Env of the build-gate `MigrationVerifier` child — its own process, its own composition root. */
final case class MigrationVerifierEnv(verifyInstant: Instant, secrets: Map[String, String])

object MigrationVerifierEnv:
  val EnvVerifyInstant = "MARCEL_MIGRATION_VERIFY_INSTANT"

  def parse(env: Map[String, String]): Either[String, MigrationVerifierEnv] =
    for
      rawInstant <- env.get(EnvVerifyInstant).toRight(s"$EnvVerifyInstant is required")
      instant <- parseInstant(rawInstant)
      secrets <- SecretsEnv
        .parse(env)
        .left
        .map(message =>
          s"failed to parse ${SecretsEnv.EnvSecrets} for migration verification: $message"
        )
    yield MigrationVerifierEnv(instant, secrets)

  def load(): IO[MigrationVerifierEnv] =
    EnvParsing.loadOrCrash(parse(AppEnv.processEnv))

  private def parseInstant(rawInstant: String): Either[String, Instant] =
    try Right(Instant.parse(rawInstant))
    catch case NonFatal(error) => Left(s"invalid verification instant '$rawInstant': $error")

/** Small shared parsing helpers. Kept private to the env boundary — downstream code gets typed
  * values, never a `Map[String, String]`.
  */
private object EnvParsing:
  def trimmed(env: Map[String, String], key: String): Option[String] =
    env.get(key).map(_.trim).filter(_.nonEmpty)

  /** The ONE boolean spelling of this boundary: `1` or `true`, trimmed. Anything else — including
    * absent — is off.
    */
  def isEnabled(env: Map[String, String], key: String): Boolean =
    trimmed(env, key).exists(value => value == "1" || value == "true")

  /** Turn a parse result into boot: the first problem crashes the process with its message. */
  def loadOrCrash[A](parsed: Either[String, A]): IO[A] =
    IO.fromEither(parsed.left.map(message => new IllegalArgumentException(message)))

  /** Verbatim (NOT trimmed), or the same "missing env var" failure the runtime always used. */
  def required(env: Map[String, String], key: String): Either[String, String] =
    env.get(key).toRight(s"missing env var $key")

  /** First key with a non-blank value, trimmed; `fallback` when none has one. */
  def firstNonEmpty(env: Map[String, String], keys: List[String])(fallback: String): String =
    keys.iterator.flatMap(key => trimmed(env, key)).nextOption().getOrElse(fallback)
