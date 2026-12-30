package marcel.test

import marcel.runtime.Promotion
import marcel.runtime.publication.IndexRequirement
import marcel.runtime.store.{FlyMachineId, MachineAddress, S3EventLogConfig}
import marcel.server.{
  AppEnv,
  AppPublicUrl,
  AuthEnv,
  AuthSecretSource,
  BootstrapTokenSource,
  BrokerEnv,
  EnabledLoginMethodsEnv,
  FileStorageEnv,
  HandoffSetup,
  HttpSecurityEnv,
  MigrationVerifierEnv,
  AppPublicUrlEnv,
  PlatformEmailEnv,
  S3EndpointOverride,
  S3EventLogEnv,
  S3StaticCredentials,
  SecretsEnv
}
import marcel.values.Email
import marcel.auth.LoginMethod
import marcel.effects.{PlatformEmailSettings, ResendApiKey}
import marcel.i18n.{Locale, Locales}
import munit.FunSuite

import java.nio.file.Path
import java.security.KeyPairGenerator
import java.security.interfaces.RSAPublicKey
import java.util.Base64

// AppEnv parses an explicit map, since a test cannot set the process env.
class AppEnvSpec extends FunSuite:

  private val serveEnv = Map(
    "MARCEL_PORT" -> "9001",
    "MARCEL_DB_PATH" -> "/apps/a/data/app.db",
    "MARCEL_APP_NAME" -> "my-app",
    "MARCEL_WEB_DIR" -> "/apps/a/web",
    "MARCEL_APP_PUBLIC_URL" -> "https://my-app.getmarcel.app/"
  )

  test("the app env carries port, db path, name, web dir and public URL"):
    val appEnv = AppEnv.parse(serveEnv).fold(error => fail(error), identity)
    assertEquals(appEnv.port.value, 9001)
    assertEquals(appEnv.dbPath.toString, "/apps/a/data/app.db")
    assertEquals(appEnv.appName, "my-app")
    assertEquals(appEnv.webDir.toString, "/apps/a/web")
    assertEquals(appEnv.publicUrl.root.toString, "https://my-app.getmarcel.app/")
    assertEquals(appEnv.indexRequirement, IndexRequirement.PublishedOrSource)

  private val onFly = List("FLY_MACHINE_ID" -> "148e21f", "FLY_PRIVATE_IP" -> "fdaa:0:1::3")

  private val withS3 = "MARCEL_S3_EVENT_LOG_BUCKET" -> "log"
  private val atBoot = List("MARCEL_PROMOTION" -> "at-boot", "MARCEL_AUTH_SECRET" -> "c2VjcmV0")

  test("an app on Fly knows its machine only where the machines hand the app over"):
    def handoff(env: (String, String)*): Either[String, HandoffSetup] =
      AppEnv.parse(serveEnv ++ env).map(_.handoff)
    assertEquals(handoff(withS3 :: atBoot*), Right(HandoffSetup.Off))
    assertEquals(handoff(atBoot ++ onFly*), Right(HandoffSetup.Off))
    assertEquals(handoff(withS3 :: onFly*), Right(HandoffSetup.Off))
    assertEquals(
      handoff(withS3 :: atBoot ++ onFly*),
      Right(
        HandoffSetup.On(MachineAddress(FlyMachineId("148e21f"), "http://[fdaa:0:1::3]:9001"))
      )
    )
    assertEquals(
      handoff(withS3 :: onFly.head :: atBoot*),
      Left("FLY_MACHINE_ID and FLY_PRIVATE_IP must be set together, as Fly does")
    )
    assertEquals(
      handoff(withS3 :: onFly.head :: ("FLY_PRIVATE_IP" -> "10.0.0.1") :: atBoot*),
      Left("FLY_PRIVATE_IP is not an IPv6 address: '10.0.0.1'")
    )

  test("a machine that others cannot reach over IPv6 boots without the handoff"):
    def isOnWith(host: String): Boolean =
      AppEnv
        .parse(serveEnv ++ (("MARCEL_HOST" -> host) :: withS3 :: atBoot ++ onFly))
        .fold(fail(_), _.handoff.machine.isDefined)
    val hosts = List("::", "fdaa:0:1::3", "fly-local-6pn", "0.0.0.0", "::1", "localhost")
    assertEquals(hosts.filter(isOnWith), List("::", "fdaa:0:1::3", "fly-local-6pn"))

  test("the server listens everywhere unless MARCEL_HOST narrows it"):
    def host(env: (String, String)*): Either[String, String] =
      AppEnv.parse(serveEnv ++ env).map(_.host.toString)
    assertEquals(host(), Right("0.0.0.0"))
    assertEquals(host("MARCEL_HOST" -> " "), Right("0.0.0.0"))
    assertEquals(host("MARCEL_HOST" -> "127.0.0.1"), Right("127.0.0.1"))
    assertEquals(host(onFly*), Right("0.0.0.0"))
    assertEquals(host(withS3 :: atBoot ++ onFly*), Right("::"))
    assertEquals(
      host(("MARCEL_HOST" -> "0.0.0.0") :: withS3 :: atBoot ++ onFly*),
      Right("0.0.0.0")
    )
    assertEquals(
      host("MARCEL_HOST" -> "not a host"),
      Left("MARCEL_HOST is not a host or IP address: 'not a host'")
    )

  test("a spawned publication requires its prepared index; an explicit off is a dev run"):
    def requirement(value: String): Either[String, IndexRequirement] =
      AppEnv.parse(serveEnv + ("MARCEL_REQUIRE_PUBLISHED_INDEX" -> value)).map(_.indexRequirement)
    assertEquals(requirement("1"), Right(IndexRequirement.Published))
    assertEquals(requirement(" true "), Right(IndexRequirement.Published))
    assertEquals(requirement("0"), Right(IndexRequirement.PublishedOrSource))
    assertEquals(requirement("false"), Right(IndexRequirement.PublishedOrSource))
    assertEquals(
      requirement("yes"),
      Left("MARCEL_REQUIRE_PUBLISHED_INDEX must be 1, true, 0 or false, not 'yes'")
    )

  test("the supervisor promotes unless the env asks for promotion at boot"):
    def promotion(value: String): Either[String, Promotion] =
      AppEnv
        .parse(serveEnv ++ Map("MARCEL_PROMOTION" -> value, "MARCEL_AUTH_SECRET" -> "c2VjcmV0"))
        .map(_.promotion)
    assertEquals(AppEnv.parse(serveEnv).map(_.promotion), Right(Promotion.BySupervisor))
    assertEquals(promotion("by-supervisor"), Right(Promotion.BySupervisor))
    assertEquals(promotion(" at-boot "), Right(Promotion.AtBoot))
    assertEquals(
      promotion("yes"),
      Left("MARCEL_PROMOTION must be at-boot or by-supervisor, not 'yes'")
    )

  test("promotion at boot refuses a random auth secret"):
    assertEquals(
      AppEnv.parse(serveEnv + ("MARCEL_PROMOTION" -> "at-boot")).map(_.promotion),
      Left(
        "MARCEL_PROMOTION=at-boot needs MARCEL_AUTH_SECRET or MARCEL_AUTH_SECRET_PATH: " +
          "a random secret signs everyone out on restart"
      )
    )

  test("the app env requires every serve var, naming the missing one"):
    List(
      "MARCEL_PORT",
      "MARCEL_DB_PATH",
      "MARCEL_APP_NAME",
      "MARCEL_WEB_DIR",
      "MARCEL_APP_PUBLIC_URL"
    ).foreach { key =>
      assertEquals(AppEnv.parse(serveEnv - key).map(_ => ()), Left(s"missing env var $key"))
    }

  test("the app env refuses a public URL that is blank or not an http(s) URL"):
    List("", " ", "my-app.getmarcel.app", "ftp://my-app.getmarcel.app/").foreach(raw =>
      assert(
        AppEnv
          .parse(serveEnv + ("MARCEL_APP_PUBLIC_URL" -> raw))
          .left
          .exists(_.startsWith("MARCEL_APP_PUBLIC_URL is not an absolute http(s) URL")),
        raw
      )
    )

  test("a non-numeric or out-of-range MARCEL_PORT fails boot"):
    assertEquals(
      AppEnv.parse(serveEnv + ("MARCEL_PORT" -> "nope")).map(_ => ()),
      Left("MARCEL_PORT is not an integer")
    )
    assertEquals(
      AppEnv.parse(serveEnv + ("MARCEL_PORT" -> "70000")).map(_ => ()),
      Left("invalid MARCEL_PORT: 70000")
    )

  test("app id is trimmed"):
    val parsed = AppEnv
      .parse(serveEnv + ("MARCEL_APP_ID" -> "  app-1  "))
      .getOrElse(fail("expected a parsed AppEnv"))
    assertEquals(parsed.appId, Some("app-1"))

  test("rendered secrets are key-sorted JSON that parses back to the same map"):
    val secrets = Map("ZETA" -> "z\"1", "ALPHA" -> "a", "MIDDLE" -> "m")
    val rendered = SecretsEnv.render(secrets)
    assertEquals(rendered, """{"ALPHA":"a","MIDDLE":"m","ZETA":"z\"1"}""")
    assertEquals(SecretsEnv.parse(Map(SecretsEnv.EnvSecrets -> rendered)), Right(secrets))
    assertEquals(SecretsEnv.render(Map.empty), "{}")

  test("MARCEL_SECRETS decodes to the secret map; absent is empty; malformed fails boot"):
    assertEquals(
      AppEnv.parse(serveEnv + ("MARCEL_SECRETS" -> """{"K":"v"}""")).map(_.secrets),
      Right(Map("K" -> "v"))
    )
    assertEquals(AppEnv.parse(serveEnv).map(_.secrets), Right(Map.empty))
    assert(
      AppEnv
        .parse(serveEnv + ("MARCEL_SECRETS" -> "not-json"))
        .left
        .exists(_.startsWith("failed to parse MARCEL_SECRETS: ")),
      AppEnv.parse(serveEnv + ("MARCEL_SECRETS" -> "not-json")).toString
    )

  test("file storage: bucket wins over root, root wins over the tmpdir fallback"):
    assert(
      FileStorageEnv
        .parse(
          Map(
            "MARCEL_S3_FILE_STORAGE_BUCKET" -> "fleet",
            "MARCEL_FILE_STORAGE_ROOT" -> "/ignored"
          )
        )
        .isInstanceOf[FileStorageEnv.S3]
    )
    assertEquals(
      FileStorageEnv.parse(Map("MARCEL_FILE_STORAGE_ROOT" -> "/srv/files")),
      FileStorageEnv.LocalDisk(Path.of("/srv/files"), "/__marcel/files")
    )
    assert(FileStorageEnv.parse(Map.empty).isInstanceOf[FileStorageEnv.TempDirFallback])

  test("file storage S3 branch: key prefix, public base url and the region fallback chain"):
    FileStorageEnv.parse(
      Map(
        "MARCEL_S3_FILE_STORAGE_BUCKET" -> "fleet",
        "MARCEL_S3_FILE_STORAGE_KEY_PREFIX" -> "app-1",
        "MARCEL_S3_FILE_STORAGE_PUBLIC_BASE_URL" -> "https://cdn.example",
        "AWS_REGION" -> "sa-east-1"
      )
    ) match
      case FileStorageEnv.S3(config, region) =>
        assertEquals(config.bucket, "fleet")
        assertEquals(config.keyPrefix, "app-1")
        assertEquals(config.publicBaseUrl, Some("https://cdn.example"))
        assertEquals(region, "sa-east-1")
      case other => fail(s"expected the S3 branch, got $other")

  test("file storage S3 parse fails loudly on an unset OR blank bucket"):
    // A blank bucket must never build a client against "" — it fails like an absent one, and the
    // total selector treats it as "no bucket configured" rather than silently downgrading a
    // configured S3 backend to the ephemeral tmpdir.
    assertEquals(
      FileStorageEnv.parseS3(Map.empty),
      Left("missing env var MARCEL_S3_FILE_STORAGE_BUCKET")
    )
    assertEquals(
      FileStorageEnv.parseS3(Map("MARCEL_S3_FILE_STORAGE_BUCKET" -> "  ")),
      Left("missing env var MARCEL_S3_FILE_STORAGE_BUCKET")
    )
    assertEquals(
      FileStorageEnv.parse(
        Map("MARCEL_S3_FILE_STORAGE_BUCKET" -> "  ", "MARCEL_FILE_STORAGE_ROOT" -> "/srv/files")
      ),
      FileStorageEnv.LocalDisk(Path.of("/srv/files"), "/__marcel/files")
    )

  test("the bucket is trimmed before it reaches the client"):
    FileStorageEnv.parse(Map("MARCEL_S3_FILE_STORAGE_BUCKET" -> " fleet ")) match
      case FileStorageEnv.S3(config, _) => assertEquals(config.bucket, "fleet")
      case other => fail(s"expected the S3 branch, got $other")

  test("a blank MARCEL_CSP never replaces the policy with an empty one"):
    // A whitespace-only override used to win over the default, stripping every browser protection
    // the app ships with. Blank == unset.
    val blankCsp = HttpSecurityEnv.parse(Map("MARCEL_CSP" -> "   ")).contentSecurityPolicy
    assertEquals(blankCsp, HttpSecurityEnv.parse(Map.empty).contentSecurityPolicy)
    assert(blankCsp.contains("default-src 'self'"), blankCsp)
    assert(blankCsp.contains("frame-ancestors 'self' http://localhost:8081"), blankCsp)

  test("a blank MARCEL_CSP_FRAME_ANCESTORS never emits an invalid directive"):
    val csp =
      HttpSecurityEnv.parse(Map("MARCEL_CSP_FRAME_ANCESTORS" -> "  ")).contentSecurityPolicy
    assert(csp.contains("frame-ancestors 'self' http://localhost:8081"), csp)
    assert(!csp.contains("frame-ancestors;"), csp)

  test("boolean env vars share one spelling: 1 or true, trimmed"):
    assert(HttpSecurityEnv.parse(Map("MARCEL_CORS_ALLOW_ALL" -> " true ")).corsAllowAll)
    assert(HttpSecurityEnv.parse(Map("MARCEL_CORS_ALLOW_ALL" -> "1")).corsAllowAll)
    assert(!HttpSecurityEnv.parse(Map("MARCEL_CORS_ALLOW_ALL" -> "yes")).corsAllowAll)
    assert(!HttpSecurityEnv.parse(Map.empty).corsAllowAll)

  test("the S3 event log stays OFF without the fleet bucket"):
    assertEquals(S3EventLogEnv.parse(Map.empty), None)
    assertEquals(S3EventLogEnv.parse(Map("MARCEL_S3_EVENT_LOG_BUCKET" -> "   ")), None)

  test("S3 event log region: MARCEL_AWS_REGION, else AWS_REGION, else us-east-1"):
    def regionOf(env: Map[String, String]): String =
      S3EventLogEnv.parse(env + ("MARCEL_S3_EVENT_LOG_BUCKET" -> "logs")).get.region
    assertEquals(regionOf(Map.empty), "us-east-1")
    assertEquals(regionOf(Map("AWS_REGION" -> "sa-east-1")), "sa-east-1")
    // A blank MARCEL_AWS_REGION must NOT shadow the SDK-standard var.
    assertEquals(
      regionOf(Map("MARCEL_AWS_REGION" -> " ", "AWS_REGION" -> "sa-east-1")),
      "sa-east-1"
    )
    assertEquals(
      regionOf(Map("MARCEL_AWS_REGION" -> "eu-west-1", "AWS_REGION" -> "sa-east-1")),
      "eu-west-1"
    )

  test("static credentials only ride along with an endpoint override, and need BOTH keys"):
    def endpointOf(env: Map[String, String]): Option[S3EndpointOverride] =
      S3EventLogEnv.parse(env + ("MARCEL_S3_EVENT_LOG_BUCKET" -> "logs")).get.endpoint
    assertEquals(
      endpointOf(
        Map("MARCEL_S3_EVENT_LOG_ACCESS_KEY" -> "ak", "MARCEL_S3_EVENT_LOG_SECRET_KEY" -> "sk")
      ),
      None
    )
    assertEquals(
      endpointOf(
        Map(
          "MARCEL_S3_EVENT_LOG_ENDPOINT" -> "http://localhost:9000",
          "MARCEL_S3_EVENT_LOG_ACCESS_KEY" -> "ak"
        )
      ),
      Some(S3EndpointOverride("http://localhost:9000", None))
    )
    assertEquals(
      endpointOf(
        Map(
          "MARCEL_S3_EVENT_LOG_ENDPOINT" -> "http://localhost:9000",
          "MARCEL_S3_EVENT_LOG_ACCESS_KEY" -> "ak",
          "MARCEL_S3_EVENT_LOG_SECRET_KEY" -> "sk"
        )
      ),
      Some(S3EndpointOverride("http://localhost:9000", Some(S3StaticCredentials("ak", "sk"))))
    )

  test("segment read concurrency defaults to 48 and ignores a non-positive override"):
    def concurrencyOf(raw: Option[String]): Int =
      S3EventLogEnv
        .parse(
          Map("MARCEL_S3_EVENT_LOG_BUCKET" -> "logs") ++
            raw.map("MARCEL_S3_EVENT_LOG_READ_CONCURRENCY" -> _)
        )
        .get
        .segmentReadConcurrency
    assertEquals(concurrencyOf(None), 48)
    assertEquals(concurrencyOf(Some("8")), 8)
    assertEquals(concurrencyOf(Some("0")), 48)
    assertEquals(concurrencyOf(Some("many")), 48)

  test("lease TTL/renew default to 30s/10s and the fence drill can shorten them"):
    // The lease knobs ride along with the rest of the log config, so the app process parses them
    // at boot instead of `Runtime.create` reaching for env at lease-acquire time.
    assertEquals(S3EventLogEnv.leaseOf(Map.empty), S3EventLogConfig(30_000L, 10_000L))
    val shortLease = Map(
      "MARCEL_S3_EVENT_LOG_BUCKET" -> "logs",
      "MARCEL_S3_EVENT_LOG_TTL_MS" -> "2000",
      "MARCEL_S3_EVENT_LOG_RENEW_MS" -> "500"
    )
    assertEquals(S3EventLogEnv.parse(shortLease).get.lease, S3EventLogConfig(2000L, 500L))

  test("a renew cadence at or past the TTL crashes boot instead of self-fencing every tick"):
    intercept[IllegalArgumentException](
      S3EventLogEnv.leaseOf(
        Map("MARCEL_S3_EVENT_LOG_TTL_MS" -> "1000", "MARCEL_S3_EVENT_LOG_RENEW_MS" -> "1000")
      )
    )

  test("the auth secret prefers the inline value, then the file, then an ephemeral one"):
    assertEquals(
      AuthSecretSource.parse(
        Map("MARCEL_AUTH_SECRET" -> "YWJj", "MARCEL_AUTH_SECRET_PATH" -> "/s")
      ),
      AuthSecretSource.Inline("YWJj")
    )
    assertEquals(
      AuthSecretSource.parse(Map("MARCEL_AUTH_SECRET_PATH" -> "/apps/a/data/auth-secret")),
      AuthSecretSource.File(Path.of("/apps/a/data/auth-secret"))
    )
    assertEquals(AuthSecretSource.parse(Map.empty), AuthSecretSource.Ephemeral)

  test("a blank MARCEL_AUTH_SECRET never becomes a zero-length signing key"):
    assertEquals(
      AuthSecretSource.parse(Map("MARCEL_AUTH_SECRET" -> "  ", "MARCEL_AUTH_SECRET_PATH" -> "/s")),
      AuthSecretSource.File(Path.of("/s"))
    )
    assertEquals(
      AuthSecretSource.parse(Map("MARCEL_AUTH_SECRET" -> "")),
      AuthSecretSource.Ephemeral
    )

  test("a blank bootstrap token falls through to the file a supervisor points at"):
    assertEquals(
      BootstrapTokenSource.parse(
        Map("MARCEL_BOOTSTRAP_TOKEN" -> "   ", "MARCEL_BOOTSTRAP_TOKEN_PATH" -> "/t")
      ),
      BootstrapTokenSource.File(Path.of("/t"))
    )
    assertEquals(
      BootstrapTokenSource.parse(Map("MARCEL_BOOTSTRAP_TOKEN" -> " tok ")),
      BootstrapTokenSource.Inline("tok")
    )
    assertEquals(BootstrapTokenSource.parse(Map.empty), BootstrapTokenSource.Absent)

  private val brokerPublicKey: RSAPublicKey =
    val generator = KeyPairGenerator.getInstance("RSA")
    generator.initialize(2048)
    generator.generateKeyPair().getPublic.asInstanceOf[RSAPublicKey]

  private val brokerPublicKeyBase64 =
    Base64.getEncoder.encodeToString(brokerPublicKey.getEncoded)

  test("a stray broker issuer alone never turns the broker on"):
    assertEquals(BrokerEnv.parse(Map("MARCEL_BROKER_ISSUER" -> "https://auth")), Right(None))
    assertEquals(BrokerEnv.parse(Map.empty), Right(None))

  test("an app-facing broker var with an incomplete set fails boot, listing what's missing"):
    assertEquals(
      BrokerEnv.parse(Map("MARCEL_BROKER_START_URL" -> "https://auth/oauth")),
      Left(
        "incomplete OAuth broker configuration; missing: " +
          "MARCEL_APP_ID, MARCEL_BROKER_ISSUER, MARCEL_BROKER_PUBLIC_KEY"
      )
    )

  test("a complete broker set becomes a BrokerConfig audience-bound to this app"):
    val parsed = BrokerEnv
      .parse(
        Map(
          "MARCEL_BROKER_START_URL" -> "https://auth/oauth",
          "MARCEL_BROKER_ISSUER" -> "https://auth",
          "MARCEL_BROKER_PUBLIC_KEY" -> brokerPublicKeyBase64,
          "MARCEL_APP_ID" -> "app-1"
        )
      )
      .getOrElse(fail("expected a broker config"))
      .getOrElse(fail("expected the broker to be ON"))
    assertEquals(parsed.startUrl, "https://auth/oauth")
    assertEquals(parsed.issuer, "https://auth")
    assertEquals(parsed.expectedAudience, "app-1")
    assertEquals(parsed.publicKey.getModulus, brokerPublicKey.getModulus)

  test("a malformed broker public key fails boot instead of silently disabling social login"):
    assert(
      BrokerEnv
        .parse(
          Map(
            "MARCEL_BROKER_START_URL" -> "https://auth/oauth",
            "MARCEL_BROKER_ISSUER" -> "https://auth",
            "MARCEL_BROKER_PUBLIC_KEY" -> "not-a-key",
            "MARCEL_APP_ID" -> "app-1"
          )
        )
        .left
        .exists(_.startsWith("invalid MARCEL_BROKER_PUBLIC_KEY: "))
    )

  test("login methods are taken verbatim; absent means email/password; garbage fails boot"):
    assertEquals(EnabledLoginMethodsEnv.parse(Map.empty), Right(LoginMethod.Default))
    assertEquals(
      EnabledLoginMethodsEnv
        .parse(Map("MARCEL_ENABLED_LOGIN_METHODS" -> "google"))
        .map(_.toSortedSet.toSet),
      Right(Set(LoginMethod.Google)): Either[String, Set[LoginMethod]]
    )
    assert(
      EnabledLoginMethodsEnv
        .parse(Map("MARCEL_ENABLED_LOGIN_METHODS" -> "gooogle"))
        .left
        .exists(_.startsWith("MARCEL_ENABLED_LOGIN_METHODS: "))
    )

  test("the migration verifier requires a parseable verification instant"):
    assertEquals(
      MigrationVerifierEnv.parse(Map.empty),
      Left("MARCEL_MIGRATION_VERIFY_INSTANT is required")
    )
    assert(
      MigrationVerifierEnv
        .parse(Map("MARCEL_MIGRATION_VERIFY_INSTANT" -> "yesterday"))
        .left
        .exists(_.startsWith("invalid verification instant 'yesterday': "))
    )
    assertEquals(
      MigrationVerifierEnv
        .parse(
          Map(
            "MARCEL_MIGRATION_VERIFY_INSTANT" -> "2026-01-01T00:00:00Z",
            "MARCEL_SECRETS" -> """{"K":"v"}"""
          )
        )
        .map(env => (env.verifyInstant.toString, env.secrets)),
      Right(("2026-01-01T00:00:00Z", Map("K" -> "v")))
    )

  // Three documented escape hatches read `AppEnv.processEnv` instead of receiving a parsed value.
  // The process environment is not settable in-test, so what these pin is the property that makes
  // the rest of this file meaningful: each adapter is EXACTLY its pure parser applied to the one
  // shared snapshot, so every branch above really is the branch production takes.

  test("the process-env snapshot is the JVM environment, read once"):
    assertEquals(AppEnv.processEnv, sys.env)
    assert(AppEnv.processEnv eq AppEnv.processEnv, "processEnv must be a cached snapshot")

  test("FileStorageEnv.fromProcessEnv is parse applied to the process-env snapshot"):
    assertEquals(FileStorageEnv.fromProcessEnv(), FileStorageEnv.parse(AppEnv.processEnv))

  test("publicPrefixFromProcessEnv agrees with the prefix the parsed selection carries"):
    val expected = FileStorageEnv.parse(AppEnv.processEnv) match
      case FileStorageEnv.S3(config, _) => config.publicPrefix
      case FileStorageEnv.LocalDisk(_, publicPrefix) => publicPrefix
      case FileStorageEnv.TempDirFallback(_, publicPrefix) => publicPrefix
    assertEquals(FileStorageEnv.publicPrefixFromProcessEnv, expected)

  test("S3EventLogEnv.fromProcessEnv is parse applied to the process-env snapshot"):
    assertEquals(S3EventLogEnv.fromProcessEnv(), S3EventLogEnv.parse(AppEnv.processEnv))

  test("HttpSecurityEnv.fromProcessEnv is a cached parse of the process-env snapshot"):
    assertEquals(HttpSecurityEnv.fromProcessEnv, HttpSecurityEnv.parse(AppEnv.processEnv))
    assert(
      HttpSecurityEnv.fromProcessEnv eq HttpSecurityEnv.fromProcessEnv,
      "fromProcessEnv is MarcelServer.run's default argument and must not re-parse per call"
    )

  test("AppEnv.parse over the process-env snapshot agrees with each sub-parser"):
    // The whole-env parse must not re-derive anything the sub-parsers already own.
    val env = Map(
      AppEnv.EnvPort -> "9001",
      AppEnv.EnvDbPath -> "/tmp/app.db",
      AppEnv.EnvAppName -> "demo",
      AppEnv.EnvWebDir -> "./web",
      AppEnv.EnvViewsJar -> "/tmp/views.jar",
      AppPublicUrlEnv.EnvAppPublicUrl -> "https://demo.getmarcel.app/",
      AppEnv.EnvAppId -> "  app-1  "
    )
    AppEnv.parse(env) match
      case Left(message) => fail(s"expected a parsed env, got: $message")
      case Right(parsed) =>
        assertEquals(parsed.appId, Some("app-1"))
        assertEquals(parsed.viewsJar.map(_.toString), Some("/tmp/views.jar"))
        assertEquals(parsed.secrets, Map.empty[String, String])
        assertEquals(parsed.fileStorage, FileStorageEnv.parse(env))
        assertEquals(parsed.s3EventLog, S3EventLogEnv.parse(env))
        assertEquals(parsed.httpSecurity, HttpSecurityEnv.parse(env))
        assertEquals(parsed.auth, AuthEnv.parse(env).toOption.get)
        assertEquals(parsed.localeOverride, None)

  test(s"${AppEnv.EnvLocale} parses a known tag and is absent when unset or blank"):
    def localeOf(value: Option[String]): Either[String, Option[Locale]] =
      AppEnv.parse(serveEnv ++ value.map(AppEnv.EnvLocale -> _)).map(_.localeOverride)
    assertEquals(localeOf(Some("en")), Right(Some(Locale.En)))
    assertEquals(localeOf(Some("  pt-BR  ")), Right(Some(Locale.PtBr)))
    assertEquals(localeOf(None), Right(None))
    // A blank var (an env file with `MARCEL_LOCALE=`) is "unset", not "the empty locale".
    assertEquals(localeOf(Some("   ")), Right(None))

  test(s"${AppEnv.EnvLocale} with an unknown tag fails the boot instead of falling back"):
    AppEnv.parse(serveEnv + (AppEnv.EnvLocale -> "fr-CA")) match
      case Right(parsed) => fail(s"expected a failure, got locale ${parsed.localeOverride}")
      case Left(message) =>
        assert(message.contains(AppEnv.EnvLocale), message)
        assert(message.contains("fr-CA"), message)

  test("Locales.shownIn overrides the default only for a renderable locale"):
    val ptBrOnly = Locales.frameworkDefault
    assertEquals(ptBrOnly.shownIn(Locale.En).default, Locale.En)
    // The source language joins the supported set, so its (empty) catalog is loaded and served.
    assertEquals(ptBrOnly.shownIn(Locale.En).supported.toList.toSet, Set(Locale.En, Locale.PtBr))
    assertEquals(ptBrOnly.shownIn(Locale.PtBr), ptBrOnly)
    assertEquals(Locales.only(Locale.En).shownIn(Locale.PtBr), Locales.only(Locale.En))

  private def platformEnv(extra: (String, String)*): Map[String, String] =
    Map(
      PlatformEmailEnv.EnvApiKey -> " re_platform ",
      PlatformEmailEnv.EnvSender -> "Marcel <noreply@getmarcel.app>"
    ) ++ extra

  test("platform email is the trimmed key plus the sender's bare address"):
    assertEquals(
      PlatformEmailEnv.parse(platformEnv()),
      Right(
        Some(
          PlatformEmailSettings(
            ResendApiKey.parse("re_platform").getOrElse(fail("no key")),
            Email.unsafe("noreply@getmarcel.app")
          )
        )
      )
    )

  test("platform email is absent when neither variable is set"):
    assertEquals(PlatformEmailEnv.parse(Map.empty[String, String]), Right(None))
    assertEquals(
      PlatformEmailEnv.parse(
        platformEnv(PlatformEmailEnv.EnvApiKey -> " ", PlatformEmailEnv.EnvSender -> "")
      ),
      Right(None)
    )

  test("platform email with one variable missing fails boot and names the missing one"):
    assertEquals(
      PlatformEmailEnv.parse(platformEnv(PlatformEmailEnv.EnvApiKey -> "  ")),
      Left(s"${PlatformEmailEnv.EnvApiKey} is required when ${PlatformEmailEnv.EnvSender} is set")
    )
    assertEquals(
      PlatformEmailEnv.parse(platformEnv(PlatformEmailEnv.EnvSender -> "")),
      Left(s"${PlatformEmailEnv.EnvSender} is required when ${PlatformEmailEnv.EnvApiKey} is set")
    )

  test("platform email with an unusable sender fails boot and names the variable"):
    List("Marcel <not-an-email>", "a@b.co\r\nBcc: x@y.co").foreach(sender =>
      assert(
        PlatformEmailEnv
          .parse(platformEnv(PlatformEmailEnv.EnvSender -> sender))
          .left
          .exists(_.startsWith(s"${PlatformEmailEnv.EnvSender} is not a valid sender")),
        sender
      )
    )

  test("the platform key never prints"):
    val rendered = PlatformEmailEnv.parse(platformEnv()).toString
    assert(!rendered.contains("re_platform"), rendered)

  test("the public URL is kept when rooted and gets a trailing slash when it has none"):
    def rootOf(raw: String): Option[String] =
      AppPublicUrlEnv
        .parse(Map(AppPublicUrlEnv.EnvAppPublicUrl -> raw))
        .toOption
        .map(_.root.toString)
    assertEquals(rootOf("https://ana.getmarcel.app/"), Some("https://ana.getmarcel.app/"))
    assertEquals(rootOf(" http://localhost:8080 "), Some("http://localhost:8080/"))

  test("a missing public URL fails boot naming the variable"):
    assertEquals(
      AppPublicUrlEnv.parse(Map.empty[String, String]),
      Left("missing env var MARCEL_APP_PUBLIC_URL")
    )

  test("an unusable public URL fails boot instead of being ignored"):
    List(
      " ",
      "ana.getmarcel.app",
      "ftp://ana.getmarcel.app/",
      "https://ana.getmarcel.app/?x=1",
      "https://ana.getmarcel.app/#frag"
    ).foreach(raw =>
      assertEquals(
        AppPublicUrlEnv.parse(Map(AppPublicUrlEnv.EnvAppPublicUrl -> raw)),
        Left(s"MARCEL_APP_PUBLIC_URL is not an absolute http(s) URL with a host: '$raw'"),
        raw
      )
    )

  test("AppPublicUrl.parse keeps an absolute http or https URL and adds a trailing slash"):
    List(
      "https://ana.getmarcel.app" -> "https://ana.getmarcel.app/",
      "https://ana.getmarcel.app/" -> "https://ana.getmarcel.app/",
      "http://localhost:8080" -> "http://localhost:8080/",
      "https://ana.getmarcel.app/sub" -> "https://ana.getmarcel.app/sub/"
    ).foreach((raw, expected) =>
      assertEquals(AppPublicUrl.parse(raw).map(_.root.toString), Some(expected), raw)
    )

  test("AppPublicUrl.parse refuses a scheme other than http or https"):
    List("ftp://ana.getmarcel.app/", "file:///tmp/app/", "ws://ana.getmarcel.app/")
      .foreach(raw => assertEquals(AppPublicUrl.parse(raw), None, raw))

  test("AppPublicUrl.parse refuses a URL without a host"):
    List("ana.getmarcel.app", "https://", "https:///path/", "mailto:ana@getmarcel.app")
      .foreach(raw => assertEquals(AppPublicUrl.parse(raw), None, raw))

  test("AppPublicUrl.parse refuses a query or a fragment"):
    List("https://ana.getmarcel.app/?x=1", "https://ana.getmarcel.app/#frag")
      .foreach(raw => assertEquals(AppPublicUrl.parse(raw), None, raw))

  test("AppPublicUrl.parse refuses text that is not a URI"):
    List("", "not a url", "https://ana getmarcel.app/", "https://ana.getmarcel.app/%zz")
      .foreach(raw => assertEquals(AppPublicUrl.parse(raw), None, raw))

  test("AppPublicUrl.resolve joins a path under the root without doubling the slash"):
    val root = AppPublicUrl.parse("https://ana.getmarcel.app/sub").getOrElse(fail("no url"))
    assertEquals(
      root.resolve("auth/reset-password").toString,
      "https://ana.getmarcel.app/sub/auth/reset-password"
    )
    assertEquals(root.resolve("/auth/reset-password"), root.resolve("auth/reset-password"))

  test("AppPublicUrl.basePath is the raw path the app is served under"):
    List(
      "https://ana.getmarcel.app" -> "/",
      "http://marcel.localhost:8081/apps/shop" -> "/apps/shop/",
      "http://marcel.localhost:8081/apps/my%20shop/" -> "/apps/my%20shop/"
    ).foreach((raw, expected) =>
      assertEquals(AppPublicUrl.parse(raw).map(_.basePath), Some(expected), raw)
    )

  test("AppPublicUrl.resolve keeps a query on the joined path"):
    val root = AppPublicUrl.parse("https://ana.getmarcel.app/").getOrElse(fail("no url"))
    assertEquals(
      root.resolve("reset-password?token=abc").toString,
      "https://ana.getmarcel.app/reset-password?token=abc"
    )

  test("AppEnv.parse carries the platform email parsed from the environment"):
    val parsed =
      AppEnv.parse(serveEnv ++ platformEnv()).getOrElse(fail("expected a parsed AppEnv"))
    assertEquals(Right(parsed.platformEmail), PlatformEmailEnv.parse(platformEnv()))

  test("AppEnv.parse fails boot on a half-configured platform email"):
    assert(
      AppEnv.parse(serveEnv + (PlatformEmailEnv.EnvApiKey -> "re_platform")).isLeft
    )
