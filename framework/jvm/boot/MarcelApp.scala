package marcel.boot

import marcel.core.AppCodeFailure
import marcel.effects.*
import marcel.entity.SchemaEntities
import marcel.evolution.*
import marcel.handlers.*
import marcel.policy.*
import marcel.routes.PublicPages
import marcel.rules.*
import marcel.server.*
import marcel.webhooks.*

import io.circe.Encoder
import marcel.appaccess.DeclaredAccess
import marcel.effects.{CommandPortRegistry, EffectOperationGuard}

import java.nio.file.Path
import scala.concurrent.duration.*

/** Single interface each app exposes to the framework.
  *
  * Parameterized by:
  *   - `S` — the app's `Schema` type. Drives `entities` via `Schema.entitiesOf[S]` (resolved
  *     through the `SchemaEntities[S]` summon at subclass site) — apps no longer write `entities =
  *     Schema.entitiesOf[Schema]` by hand.
  *   - `CPorts` — the app's `CommandPorts` registry type (the "command view"). The runtime threads
  *     `commandPorts` into every `CommandHandler.handle` call. Excludes async-only ports (notably
  *     `EmailSender`), so a command handler cannot accidentally call them sync. Apps without
  *     external effects use `Unit`.
  *   - `EPorts` — the app's full `Ports` registry, threaded into every `EffectHandler.handle`
  *     (async worker). Superset of `CPorts`. Apps without async effects can also use `Unit`.
  *   - `H <: Tuple` — the static type of the `handlers` tuple. Enables `HandlersConvention[S,
  *     CPorts, H]` to lint the suffix convention (`<X>Command` / `<X>Handler`) at compile time. The
  *     naming rule alone enforces handler uniqueness — two distinct handlers for the same spec
  *     would have the same conventional name, which Scala disallows.
  *
  * Each app runs as its own JVM process via `AppRunner`, which loads the app's `AppMain` singleton
  * via reflection (typed as `MarcelApp[?, ?, ?, ?]`) and overrides db path / secrets / port via
  * `opts.copy(...)`.
  */
trait MarcelApp[S, AuthContext, CPorts, EPorts, H <: Tuple](using
    schemaEntities: SchemaEntities[S],
    handlersConvention: HandlersConvention[S, CPorts, H],
    authContextEncoder: Encoder[AuthContext],
    // Summoned where CPorts is concrete: the derivation is inline.
    commandPortDerivation: CommandPortRegistry.Derivation[CPorts],
    // Derived over the full registry. The worker uses it to intercept registered public unsafe
    // `_!` calls and enforce one registered provider operation per tracked-effect attempt.
    effectOperationGuard: EffectOperationGuard[EPorts],
    access: DeclaredAccess
)(using
    // Structural port validation, same zero-ceremony mechanism: `EffectRegistry.derived` walks
    // each registry case class at this declaration site and runs the port rules against every
    // field's trait — a sloppy port (missing `_!` suffix, async return, no capability) fails the
    // app compile here even if its author skipped `derives Effect`. Evidence-only, hence
    // anonymous.
    EffectRegistry[CPorts],
    EffectRegistry[EPorts]
):
  def name: String

  def dbPath: Path

  /** Optional local file-storage root for standalone app runs. `AppRunner` overrides this from the
    * environment.
    */
  def fileStorageRoot: Option[Path] = None

  /** The command-safe view of the app's ports. Threaded into every `CommandHandler.handle` as its
    * registry parameter. Should be a subset of [[ports]] that excludes async-only ports like
    * `EmailSender`. Apps with no ports use `Unit` / `()`.
    */
  def commandPorts: CPorts

  /** Full ports registry. Threaded into every `EffectHandler.handle` as its registry parameter.
    * Includes async-only ports (`EmailSender`, etc.) that command handlers cannot see. For apps
    * without async effects, this is typically the same value as [[commandPorts]] (or `Unit`). The
    * derived worker wrapper uses this registry boundary to enforce at most one registered unsafe
    * provider call per tracked-effect attempt while leaving other calls unrestricted. Handlers must
    * use this supplied value; global/captured raw ports are outside the boundary and unsupported.
    */
  def ports: EPorts

  /** Command handlers registered for this app, as a (statically-typed) tuple. Each element must be
    * a `CommandHandler[X, Y, ?]` for some `X >: S` and `Y >: CPorts` (both contravariant). The
    * framework unwraps the tuple to a runtime `List[CommandHandler[S, CPorts, ?]]` for the runtime
    * — apps see tuple ergonomics + compile-time linting (`HandlersConvention`).
    */
  def handlers: H

  /** Read-only server queries (`POST /__marcel/queries/<name>`). Each `ServerQuery[A, P, R]` reads
    * server state and/or external effects and returns a typed result `R` without appending events.
    * See the `server-query` skill.
    */
  def queries: List[ServerQueryHandler[?, AuthContext, CPorts, ?, ?, ?]] = Nil

  /** Live queries: reads the server computes from the full state and keeps current on every
    * connection that watches them.
    */
  def liveQueries: List[LiveQueryHandler[?, AuthContext, ?, ?, ?]] = Nil

  def declaredSecrets: List[Secret] = Nil

  /** One handler per `EffectRequested` subclass the app emits; see the `tracked-effect` skill. */
  def effectHandlers: List[marcel.effects.EffectHandler[?, EPorts, ?, ?]] = Nil

  /** App-defined domain event handlers. These consume `AppEvent` values produced by commands,
    * crons, delayed emissions, or other event handlers. Dispatch is async and durable through the
    * framework job worker.
    */
  def eventHandlers: List[marcel.events.EventHandler[?, EPorts, ?]] = Nil

  /** App-defined durable job handlers. Most apps should prefer producing `AppEvent`s and handling
    * them with `eventHandlers`; register explicit jobs only for framework-level/background work
    * that needs a job lifecycle without being a domain event.
    */
  def jobHandlers: List[marcel.jobs.JobHandler[?, EPorts, ?]] = Nil

  /** Maximum number of durable background handlers that may run concurrently. Jobs sharing the
    * exact same `groupKey` remain serialized; distinct keys may use separate lanes. Override only
    * when an app's external destinations and host capacity justify a different positive bound.
    */
  def jobWorkerParallelism: Int = marcel.jobs.JobWorker.DefaultParallelism

  /** Declarative app-level crons. A cron schedules durable emission of event drafts; the framework
    * runs each cron trigger as an internal job and appends the configured draft(s) exactly once
    * when the trigger succeeds. `DailyAt`/`WeeklyOn` times are interpreted in `AppTime.zone` (São
    * Paulo, -03:00), so "daily at 9" fires at 09:00 local, not UTC.
    */
  def crons: List[marcel.jobs.AppCron] = Nil

  /** Declarative per-row temporal rules — deadlines, reminders, SLA escalation chains. A rule is a
    * pure function of a row: WHILE its `onlyWhile` condition holds, a timer is desired at the row's
    * time field ± offset, producing drafts from the FRESH row when it fires. The framework keeps
    * the timer set reconciled with the rows after every commit and at boot, so moving a deadline
    * reschedules, deleting a row cancels, and closing a workflow disarms the rest of its chain —
    * all without any imperative scheduling in handlers. See the `temporal-rules` skill.
    */
  def temporalRules: TemporalRuleSet[S] = TemporalRules.empty[S]

  /** Inbound webhooks (`POST /webhooks/<name>`) — provider callbacks (Stripe, GitHub, ...) that
    * land external facts in the event log. Each `WebhookHandler` declares its signature
    * verification, optional redelivery dedupe key, and a body that turns the payload into event
    * drafts. See the `inbound-webhook` skill.
    */
  def webhooks: List[WebhookHandler[?, CPorts]] = Nil

  /** Exhaustive app read policy. Every app entity must be named explicitly, including public
    * entities (`ReadRule.public`) and internal entities that should never reach the browser
    * (`ReadRule.hidden`). System entities remain hidden from `/__marcel/db` regardless of this
    * policy.
    */
  def readPolicy: ReadPolicy.Aux[S, AuthContext]

  /** Exhaustive app write policy (`WriteRules.exhaustive[Schema, AuthContext](...)`) — the read
    * policy's mirror: every entity must declare who may create/update/delete its rows
    * (`WriteRule.ownedBy[Task]`, `WriteRule.authenticated[Comment]`, `WriteRule.public[...]`,
    * `WriteRule.frameworkOnly[...]`, or a custom `WriteRule.of(...)`). Enforced by the writer on
    * every COMMAND-driven entity event — the command's events, cascade-expanded children, and
    * scheduled (delayed/cron) drafts authorized at enqueue time — below all handler code, after
    * cascade expansion, inside the lock — so a command handler that forgets its ownership check no
    * longer ships an IDOR. Actor-originated async handlers rehydrate the current actor and reuse
    * these rules; system-originated async handlers are restricted to their intersected
    * `AsyncWriteScope`. Scope grants remain rejected on async paths. Apps that grant permission
    * scopes also declare `.userScopesGrantedBy(...)` here.
    */
  def writePolicy: WriteRules[S, AuthContext]

  /** Exhaustive cross-entity invariants (`Invariants.exhaustive[Schema](...)` in
    * `shared/Invariants.scala`). Every app entity must decide — `Invariant.none[E]` is the explicit
    * opt-out. The writer enforces these on every write path inside the lock; the optimistic layer
    * evaluates the same declarations before dispatch.
    */
  def invariants: InvariantSet

  /** Authoritative mutation-time domain policies. Keep declarations under `jvm/`; the runtime
    * evaluates them for every new append after building the candidate post-state. Shared
    * `CommandSpec.validate` may intentionally repeat a rule for client fail-fast UX, but this set
    * is the non-bypassable enforcement floor. Constraints never run during historical replay.
    */
  def writeConstraints: WriteConstraintSet = WriteConstraintSet.empty

  /** Unified migrations: each `Migration` may carry schema reshapes (`schemaEvolutions`, applied
    * lazily during projection) and/or boot-time data emission (`run`, materialized as one atomic
    * batch). Run order across the app is derived from `name` (lex sort over the derived `date + "_"
    * + slug` convention) — declaration order in this list is irrelevant. See the `data-migration`
    * skill in the skeleton for usage and hard rules.
    */
  def migrations: List[Migration[S]] = Nil

  /** Override when the app declares scopes ([[marcel.policy.MarcelScope]]) with the app's sealed
    * scope catalog:
    *
    * {{{
    * override def scopeRegistry = summon[ScopeRegistry[AppAccess.AppScope]]
    * }}}
    *
    * The writer rejects grants of scopes outside the registry; boot validates case names against
    * framework-reserved scopes. Default empty: apps that declare no scopes have nothing app-defined
    * to grant — the framework-reserved set (marcel:admin) remains grantable through an explicit
    * ScopeGrantingHandler budget or a seed migration.
    */
  def scopeRegistry: ScopeRegistry[?] = ScopeRegistry.empty

  /** Enables the debug/admin job-inspection endpoints (`GET /__marcel/admin/jobs`, `POST
    * /__marcel/admin/jobs/<id>/{retry,cancel}`) that back a platform's job views. The endpoints
    * stay protected regardless: each request must present either an app `User` holding the
    * framework-reserved `marcel:admin` scope, or a supervisor-minted internal-admin token
    * (`AuthMiddleware.InternalAdminSubject`, signed with the per-app auth secret). Override to
    * `false` to remove the surface entirely.
    */
  def adminJobsEnabled: Boolean = true

  /** Presence liveness timeout — how fast an ABRUPT client disconnect (crash / network drop /
    * device sleep) is detected. The framework marks a client's announced commits WS lost after this
    * long with no Pong, dropping it from the native `connections` set (which the app reads via
    * `connections.isOnline`). A graceful tab close is detected instantly regardless of this value.
    * Clamped to [15s, 5min]; the 30s default suits live apps (e.g. a quiz). Only matters for apps
    * that use the presence primitive — the framework derives the per-connection Ping interval as
    * `presenceTimeout / 3`. NOTE: behind a proxy that bridges WebSockets the effective abrupt-death
    * latency is that proxy's own watchdog threshold, so a value shorter than that only takes full
    * effect on direct connections.
    */
  def presenceTimeout: FiniteDuration = 30.seconds

  /** The language(s) the app is shown in. The default — shown in pt-BR, shipping only the pt-BR
    * catalog — is what every generated app wants today, so the skeleton declares nothing. The app's
    * own translations live in `web/i18n/<tag>.json` and are merged over the framework's catalog at
    * boot.
    */
  def locales: marcel.i18n.Locales = marcel.i18n.Locales.frameworkDefault

  /** The app's copy manifest — `app.Copy.definitions`. Every English sentence the app shows is
    * declared there; the skeleton wires it, and `marcel i18n` reads the very same value out of the
    * packaged artifact through `marcel.i18n.CopyCatalogPrinter`.
    */
  def copy: marcel.i18n.CopyCatalog = marcel.i18n.CopyCatalog.empty

  /** The pages search engines and link previews may show, from `shared/AppPublicPages.scala`. The
    * server puts each page's title, description and image in its HTML and serves `robots.txt` and
    * `sitemap.xml`. With none declared, it does none of that.
    */
  def publicPages: PublicPages = PublicPages.none

  /** Runtime options assembled from the fields above plus the entity list summoned from the schema
    * type. `lazy val` so it's a stable concrete value — callers holding a `MarcelApp[?, ?, ?, ?]`
    * can read it without re-running the entities macro at an erased type.
    *
    * The handlers tuple is flattened to a `List[CommandHandler[?, CPorts, ?]]` here. Cast is safe
    * because `HandlersConvention` proves at compile time that every tuple element is a
    * CommandHandler bound to a supertype of `S` and `CPorts`.
    *
    * `authConfig.secret` here is an ephemeral random; `AppRunner` overrides it with the persisted
    * secret from the environment.
    */
  final lazy val opts: RuntimeOptions[AuthContext, CPorts, EPorts] =
    val ephemeralAuth = marcel.auth.AuthConfig
      .randomEphemeral()
      .copy(allowPublicRegistration = access.opensRegistration)
    val scenarioLinks = marcel.auth.InvitationLinks
      .derive(ephemeralAuth.secret, AppPublicUrl.forScenarios)
      .getOrElse(throw IllegalStateException("an ephemeral auth secret is never empty"))
    RuntimeOptions[AuthContext, CPorts, EPorts](
      dbPath = dbPath,
      entities = schemaEntities.list,
      commandPorts = CommandPortRegistry(commandPorts),
      ports = ports,
      handlers = handlers.toList.asInstanceOf[List[CommandHandler[?, AuthContext, CPorts, ?, ?]]],
      queries = queries,
      liveQueries = liveQueries,
      effectHandlers = effectHandlers,
      eventHandlers = eventHandlers,
      jobHandlers = jobHandlers,
      jobWorkerParallelism = jobWorkerParallelism,
      crons = crons,
      temporalRules = temporalRules,
      webhooks = webhooks,
      readPolicy = readPolicy,
      authContextEncoder =
        Encoder.instance(context => AppCodeFailure.contained(authContextEncoder(context))),
      writePolicy = writePolicy,
      invariants = invariants,
      writeConstraints = writeConstraints,
      scopeRegistry = scopeRegistry.erased,
      declaredSecrets = declaredSecrets,
      migrations = migrations,
      effectOperationGuard = effectOperationGuard,
      appPublicUrl = AppPublicUrl.forScenarios,
      access = access,
      // Approval entry stays closed: register would admit without approval.
      authConfig = ephemeralAuth,
      frameworkEffects = marcel.effects.FrameworkEffects.production(
        marcel.effects.FrameworkEffectPorts.unconfigured,
        scenarioLinks
      ),
      firstAdminScopes = Some(PermissionScopes(access.firstAdminScopes)),
      adminJobsEnabled = adminJobsEnabled,
      // Clamp to the documented bounds: below ~15s ordinary jitter/GC/radio-sleep false-reaps; a
      // longer ceiling only lengthens this app's own ghost window.
      presenceTimeout = presenceTimeout.max(15.seconds).min(5.minutes),
      locales = locales,
      sourceCopy = copy,
      publicPages = publicPages,
      // For direct runs only: `AppRunner` replaces it with the env's backend.
      fileStorage = fileStorageRoot.map(root => marcel.effects.LocalFileStorage(root))
    )
