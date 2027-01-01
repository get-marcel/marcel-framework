package marcel.server

import marcel.boot.*

import cats.data.NonEmptySet
import cats.effect.{Deferred, ExitCode, IO, IOApp}
import cats.effect.unsafe.IORuntime
import marcel.auth.{AuthConfig, InvitationLinks, LoginMethod, SecretLoader}
import marcel.auth.LoginMethod.*
import marcel.effects.{
  FileStorageBackend,
  FrameworkEffectPorts,
  FrameworkEffects,
  LocalFileStorage,
  PlatformEmailSender,
  ResendApiClient,
  S3FileStorage
}
import marcel.runtime.MarcelLog
import marcel.runtime.files.StoredFileSweep
import marcel.runtime.store.S3EventLog

import scala.concurrent.duration.DurationInt

object AppRunner extends IOApp:

  override protected def runtime: IORuntime = MarcelRuntime.global

  def run(args: List[String]): IO[ExitCode] =
    for
      runT0 <- IO.monotonic
      _ <- MarcelLog.untagged(
        s"[app-runner] boot-phase phase=run-entered epoch_ms=${System.currentTimeMillis()}"
      )
      environment <- IO.delay(AppEnv.processEnv)
      appEnv <- EnvParsing.loadOrCrash(AppEnv.parse(environment))
      parsedT1 <- IO.monotonic
      _ <- MarcelLog.untagged(
        s"[app-runner] boot-phase phase=environment-parsed " +
          s"duration_ms=${(parsedT1 - runT0).toMillis}"
      )
      _ <- serve(appEnv)
    yield ExitCode.Success

  // $COVERAGE-OFF$
  // Production entrypoint requires a generated app and serve environment.
  private[server] def serve(
      appEnv: AppEnv,
      loadOptions: IO[RuntimeOptions[?, ?, ?]] = GeneratedApp.load.map(_.opts)
  ): IO[Unit] =
    for
      serveT0 <- IO.monotonic
      _ <- MarcelLog.untagged(
        s"[app-runner] boot-phase phase=serve-entered epoch_ms=${System.currentTimeMillis()}"
      )
      fileStorage = FileStorageBackend.from(appEnv.fileStorage)
      _ <- warnOnEphemeralFileStorage(appEnv.fileStorage)
      _ <- warnOnNoHandoff(appEnv.handoff)
      // AppMain reads AppSecrets during initialization.
      _ <- IO.delay(Secrets.init(appEnv.secrets))
      reflectT0 <- IO.monotonic
      _ <- MarcelLog.untagged(
        s"[app-runner] boot-phase phase=serve-configuration " +
          s"duration_ms=${(reflectT0 - serveT0).toMillis}"
      )
      appOptions <- loadOptions
      reflectT1 <- IO.monotonic
      _ <- MarcelLog.untagged(
        s"[app-runner] boot-phase phase=reflect-app " +
          s"duration_ms=${(reflectT1 - reflectT0).toMillis}"
      )
      authT0 <- IO.monotonic
      authSecret <- SecretLoader.load(Some(appEnv.appName), appEnv.auth.secretSource)
      bootstrapToken <- SecretLoader.loadBootstrapToken(
        appEnv.auth.bootstrapTokenSource,
        Some(appEnv.appName)
      )
      authT1 <- IO.monotonic
      _ <- MarcelLog.untagged(
        s"[app-runner] boot-phase phase=load-auth-config " +
          s"duration_ms=${(authT1 - authT0).toMillis}"
      )
      enabledMethods = resolveEnabledLoginMethods(
        appEnv.auth.configuredLoginMethods,
        appEnv.auth.broker.isDefined
      )
      invitationLinks <- IO.fromOption(InvitationLinks.derive(authSecret, appEnv.publicUrl))(
        IllegalStateException("the auth secret is empty, so invitation links cannot be signed")
      )
      fatalWrite <- Deferred[IO, Throwable]
      effectiveOpts = appOptions.copy(
        dbPath = appEnv.dbPath,
        name = Some(appEnv.appName),
        secrets = appEnv.secrets,
        locales = appEnv.localeOverride.fold(appOptions.locales)(appOptions.locales.shownIn),
        authConfig = appOptions.authConfig.copy(
          secret = authSecret,
          bootstrapToken = bootstrapToken,
          enabledLoginMethods = enabledMethods,
          broker = appEnv.auth.broker
        ),
        fileStorage = Some(fileStorage),
        storedFileSweep = StoredFileSweep.scheduleFor(appEnv.fileStorage),
        appId = appEnv.appId,
        s3EventLog = appEnv.s3EventLog.map(S3EventLog.from(_)),
        s3LeaseConfig = appEnv.s3EventLog.map(_.lease),
        machine = appEnv.handoff.machine,
        frameworkEffects = FrameworkEffects.production(
          FrameworkEffectPorts(
            PlatformEmailSender.of(
              appEnv.platformEmail,
              appEnv.appName,
              ResendApiClient.default()
            )
          ),
          invitationLinks
        ),
        appPublicUrl = appEnv.publicUrl,
        fatalWriteSignal = Some(fatalWrite)
      )
      serverT0 <- IO.monotonic
      _ <- MarcelLog.untagged(
        s"[app-runner] boot-phase phase=server-acquire-start " +
          s"elapsed_ms=${(serverT0 - serveT0).toMillis} port=${appEnv.port}"
      )
      _ <- useUntilFatal(
        MarcelServer
          .run(
            effectiveOpts,
            appEnv.webDir,
            appEnv.host,
            appEnv.port,
            appEnv.httpSecurity,
            appEnv.indexRequirement,
            appEnv.promotion,
            appEnv.viewsJar,
            haltProcess =
              // A full queue holds this line back, and must not keep the process alive.
              (MarcelLog.untagged("[app-runner] the process did not end in time; halting it") *>
                MarcelLog.flush).timeoutAndForget(5.seconds).attempt *>
                IO(Runtime.getRuntime.halt(1))
          )
          .evalTap(_ =>
            IO.monotonic.flatMap(serverReady =>
              MarcelLog.untagged(
                s"[app-runner] boot-phase phase=server-listening " +
                  s"duration_ms=${(serverReady - serverT0).toMillis} " +
                  s"total_ms=${(serverReady - serveT0).toMillis} port=${appEnv.port}"
              )
            )
          ),
        fatalWrite
      )
    yield ()
  // $COVERAGE-ON$

  private def warnOnEphemeralFileStorage(selected: FileStorageEnv): IO[Unit] =
    selected match
      case FileStorageEnv.TempDirFallback(_, _) =>
        IO.delay(
          System.err.println(
            s"[app-runner] WARNING: neither ${S3FileStorage.EnvBucket} nor " +
              s"${LocalFileStorage.EnvRoot} is set — file storage is using the " +
              "ephemeral tmpdir fallback; uploaded files will NOT survive a restart"
          )
        )
      case _ => IO.unit

  private def warnOnNoHandoff(handoff: HandoffSetup): IO[Unit] =
    handoff match
      case HandoffSetup.Unreachable(host) =>
        MarcelLog.untagged(
          s"[app-runner] WARNING: ${AppEnv.EnvHost}=$host cannot be reached over IPv6, so this " +
            "machine and the next one cannot hand the app over"
        )
      case _: HandoffSetup.On | HandoffSetup.Off => IO.unit

  // Background fiber failure does not fail Resource.useForever.
  private[marcel] def useUntilFatal[A](
      server: cats.effect.Resource[IO, A],
      fatal: Deferred[IO, Throwable]
  ): IO[Unit] =
    // On SIGTERM the process ends right after this, and the server's release logs.
    server.use(_ => fatal.get.flatMap(IO.raiseError)).guarantee(MarcelLog.flush)

  private def resolveEnabledLoginMethods(
      configuredLoginMethods: NonEmptySet[LoginMethod],
      isBrokerConfigured: Boolean
  ): Set[LoginMethod] =
    val resolvedLoginMethods = AuthConfig.resolveEnabledLoginMethods(
      configuredLoginMethods,
      isBrokerConfigured
    )
    if resolvedLoginMethods != configuredLoginMethods then
      // This fallback can reopen email/password registration.
      System.err.println(
        "[app-runner] WARNING: MARCEL_ENABLED_LOGIN_METHODS configured " +
          s"(${configuredLoginMethods.toWireCsv}) but the OAuth broker is not wired — " +
          "falling back to email/password. If this app was meant to be social-only, its login " +
          "surface has CHANGED until the broker is restored"
      )
    resolvedLoginMethods.toSortedSet

private[marcel] object GeneratedApp:
  val load: IO[MarcelApp[?, ?, ?, ?, ?]] =
    IO.blocking {
      val cls = Class.forName("app.AppMain$")
      cls.getField("MODULE$").get(null).asInstanceOf[MarcelApp[?, ?, ?, ?, ?]]
    }
