package marcel.boot

import marcel.core.*
import marcel.evolution.*
import marcel.handlers.*
import marcel.policy.*
import marcel.routes.PublicPages
import marcel.rules.*
import marcel.runtime.RecentCommands
import marcel.runtime.db.BuildFingerprint
import marcel.runtime.files.StoredFileSweep
import marcel.runtime.store.{
  EventStore,
  MachineAddress,
  S3EventLog,
  S3EventLogConfig,
  ShipQueue,
  Shipper
}
import marcel.server.*
import marcel.webhooks.*

import io.circe.Encoder
import marcel.appaccess.{AppAccessSettings, DeclaredAccess}
import marcel.auth.{AuthConfig, InvitationProofKey, PasswordResetSettings}
import marcel.effects.{
  CommandPortRegistry,
  EffectHandler,
  EffectHandlerRegistry,
  EffectOperationGuard,
  FileStorageBackend,
  FrameworkEffects
}

import java.nio.file.Path
import scala.concurrent.duration.*

final case class RuntimeOptions[AuthContext, CPorts, EPorts](
    dbPath: Path,
    entities: List[EntityDef[?]],
    /** Sync command ports; async-only ports stay in `ports`. */
    commandPorts: CommandPortRegistry[CPorts],
    /** Full registry, including async-only ports for effect handlers. */
    ports: EPorts,
    handlers: List[CommandHandler[?, AuthContext, CPorts, ?, ?]] = Nil,

    /** Queries remain read-only and never take the writer lock. */
    queries: List[ServerQueryHandler[?, AuthContext, CPorts, ?, ?, ?]] = Nil,

    /** Boot refuses a name registered twice or shared with `queries`. */
    liveQueries: List[LiveQueryHandler[?, AuthContext, ?, ?, ?]] = Nil,
    effectHandlers: List[EffectHandler[?, EPorts, ?, ?]] = Nil,
    frameworkEffects: FrameworkEffects = FrameworkEffects.none,
    appPublicUrl: AppPublicUrl,
    eventHandlers: List[marcel.events.EventHandler[?, EPorts, ?]] = Nil,
    jobHandlers: List[marcel.jobs.JobHandler[?, EPorts, ?]] = Nil,
    /** Live job leases renew every third of the duration before expiry. */
    jobLeaseDuration: FiniteDuration = 30.seconds,
    /** Parallelism is across group keys; each exact key remains serialized. */
    jobWorkerParallelism: Int = marcel.jobs.JobWorker.DefaultParallelism,
    crons: List[marcel.jobs.AppCron] = Nil,
    temporalRules: TemporalRuleSet[?] = TemporalRules.empty[Any],
    webhooks: List[WebhookHandler[?, CPorts]] = Nil,
    readPolicy: ReadPolicy.Aux[?, AuthContext],
    authContextEncoder: Encoder[AuthContext],
    writePolicy: WriteRules[?, AuthContext] = WriteRules.unguarded[Any, AuthContext],
    invariants: InvariantSet = InvariantSet.empty,
    /** Write constraints apply to new appends, not historical replay. */
    writeConstraints: WriteConstraintSet = WriteConstraintSet.empty,
    scopeRegistry: ScopeRegistry[Any] = ScopeRegistry.empty,
    access: DeclaredAccess = DeclaredAccess.inviteOnly,
    /** Each request needs MarcelAdmin; job payloads may contain app data. */
    adminJobsEnabled: Boolean = false,
    name: Option[String] = None,
    secrets: Map[String, String] = Map.empty,

    /** Migrations run by name, not declaration order. */
    migrations: List[Migration[?]] = Nil,
    declaredSecrets: List[Secret] = Nil,

    /** AppRunner replaces this default with the persisted app secret. */
    authConfig: AuthConfig = AuthConfig.randomEphemeral(),

    /** Boot validates scoped bootstrap against the registry. */
    firstAdminScopes: Option[PermissionScopes] = None,
    private[marcel] fileStorage: Option[FileStorageBackend] = None,
    private[marcel] storedFileSweep: Either[StoredFileSweep.Disabled, StoredFileSweep.Schedule] =
      Left(StoredFileSweep.Disabled.Unscheduled),
    effectOperationGuard: EffectOperationGuard[EPorts] = EffectOperationGuard.noop[EPorts],

    /** Required when `s3EventLog` is set. */
    appId: Option[String] = None,
    s3EventLog: Option[S3EventLog] = None,
    s3LeaseConfig: Option[S3EventLogConfig] = None,
    /** This machine, where the app's machines hand it over among themselves. It needs `s3EventLog`
      * and [[marcel.runtime.Promotion.AtBoot]].
      */
    machine: Option[MachineAddress] = None,
    private[marcel] shipperOverride: Option[Shipper] = None,
    private[marcel] eventStoreOverride: Option[EventStore] = None,
    /** Decides whether boot trusts the entity tables that an earlier process left. It takes the
      * classes whose code computes them.
      */
    private[marcel] buildFingerprint: Set[Class[?]] => cats.effect.IO[
      Either[BuildFingerprint.Unavailable, BuildFingerprint]
    ] = BuildFingerprint.ofRunningApp,
    private[marcel] beforeShipQueueHandoff: cats.effect.IO[Unit] = cats.effect.IO.unit,

    /** AppRunner fails its server scope when runtime writes are poisoned. */
    private[marcel] fatalWriteSignal: Option[
      cats.effect.Deferred[cats.effect.IO, Throwable]
    ] = None,
    private[marcel] shipQueueMaxInflight: Int = ShipQueue.DefaultMaxInflight,
    /** Settled commands held in memory; the log answers resends of older ones. */
    private[marcel] recentCommandCapacity: Int = RecentCommands.DefaultCapacity,
    private[marcel] beforeShipQueueAdmission: cats.effect.IO[Unit] = cats.effect.IO.unit,
    private[marcel] afterRawShipQueueAdmission: cats.effect.IO[Unit] = cats.effect.IO.unit,
    private[marcel] afterShipQueueAdmission: cats.effect.IO[Unit] = cats.effect.IO.unit,
    private[marcel] afterCommitAttempt: cats.effect.IO[Unit] = cats.effect.IO.unit,

    /** Disconnect announced clients when Pongs miss this timeout. */
    presenceTimeout: FiniteDuration = 30.seconds,

    /** False skips the boot scan too; durable jobs remain queued. */
    startJobWorker: Boolean = true,
    locales: marcel.i18n.Locales = marcel.i18n.Locales.frameworkDefault,
    sourceCopy: marcel.i18n.CopyCatalog = marcel.i18n.CopyCatalog.empty,
    publicPages: PublicPages = PublicPages.none,
    i18n: marcel.i18n.I18nCatalogs = marcel.i18n.I18nCatalogs.sourceOnly(
      marcel.i18n.Locales.frameworkDefault
    )
):
  private[marcel] def detachedFromDurableStores(
      throwawayDbPath: Path
  ): RuntimeOptions[AuthContext, CPorts, EPorts] =
    copy(
      dbPath = throwawayDbPath,
      s3EventLog = None,
      s3LeaseConfig = None,
      machine = None,
      appId = None,
      shipperOverride = None,
      eventStoreOverride = None,
      fileStorage = None,
      storedFileSweep = Left(StoredFileSweep.Disabled.Unscheduled),
      // Clear process-global secrets before initializing a throwaway runtime.
      secrets = Map.empty,
      fatalWriteSignal = None,
      startJobWorker = false,
      beforeShipQueueHandoff = cats.effect.IO.unit,
      beforeShipQueueAdmission = cats.effect.IO.unit,
      afterRawShipQueueAdmission = cats.effect.IO.unit,
      afterShipQueueAdmission = cats.effect.IO.unit,
      afterCommitAttempt = cats.effect.IO.unit
    )

  def hasAuthenticatedCommands: Boolean = handlers.exists(_.requiresAuth)

  private[marcel] lazy val passwordResetSettings: PasswordResetSettings =
    PasswordResetSettings.of(this)

  private[marcel] lazy val appAccessSettings: AppAccessSettings =
    AppAccessSettings(
      access.policy,
      scopeRegistry,
      InvitationProofKey.derive(authConfig.secret)
    )

  private[marcel] lazy val effectHandlerRegistry: EffectHandlerRegistry[EPorts] =
    EffectHandlerRegistry(
      effectHandlers,
      frameworkEffects.withPasswordResetSettings(passwordResetSettings)
    )
