package marcel.handlers

import marcel.async.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*

import io.circe.{Json, JsonObject}
import marcel.appaccess.FrameworkAsyncWork
import marcel.effects.Clock

/** Marks a framework-built-in handler as a SYSTEM handler: writes to `@systemEntity` entities are
  * allowed and row-level write rules are off (`WriteRowGate.system`). `CommandHandler.system` is a
  * `final` def keyed on this marker — there is no overridable flag. `private[marcel]` so app code
  * cannot reference the trait; boot additionally rejects any `system = true` handler arriving
  * through `RuntimeOptions.handlers` (provenance gate — catches `package marcel` spoofing too).
  */
private[marcel] trait SystemHandlerMarker

/** `SignedInUser` lets lifecycle commands run for a person who cannot act yet. */
private[marcel] enum ActorRequirement:
  case AdmittedMember, SignedInUser

/** A command handler is a `CommandSpec[S, AuthContext, A, P]` plus the side-effecting logic that
  * turns args into `EventDraft`s. Parametrized by:
  *   - `S` (contravariant) — the app's schema, so `handle` receives a `TypedDb[S]` as a contextual
  *     parameter (`using db: TypedDb[S]`).
  *   - `AuthContext` (contravariant) — the app's auth-context shape consumed by the spec's `access`
  *     rule; the runtime passes the concrete value into `handleOn`, which runs `prove` before
  *     `validate`/`handle`.
  *   - `Ports` (contravariant) — the app's `AppEffects` registry, passed as the explicit `effects`
  *     parameter. Handlers that don't touch external effects (for example via `pureHandler`) bind
  *     `Ports = Any` and ignore the argument; by contravariance they slot into any
  *     `RuntimeOptions[AppEffects]` without an upcast.
  *   - `P` — the authorization proof type produced by `access`. `authenticated` yields `User`;
  *     `public` yields `Unit`; `deny` yields `Nothing`. The proof is passed directly to `handle`,
  *     so a public command's body has `Unit` in the proof slot — stamping `ownerId = proof.id` is a
  *     compile error, not a runtime surprise.
  *
  * Schema info flows through `S`; `TypedDb[S].selectDynamic` is a `transparent inline` macro that
  * consults `S`'s named-tuple mirror at every label access. Ports info flows through `Ports`; the
  * runtime wires the concrete value from `RuntimeOptions.effects` at invocation time.
  *
  * Apps go through per-app aliases (split: `Db`/aliases live in `shared/Entities.scala`; `Handler`
  * in `jvm/Handlers.scala`):
  * {{{
  * type Authed[A] = CommandSpec[Schema, AuthContext, A, User]
  * type Public[A] = CommandSpec[Schema, AuthContext, A, Unit]
  * type Db = TypedDb[Schema]
  * abstract class Handler[A, P](spec: CommandSpec[Schema, AuthContext, A, P])(using MarcelValidator[A])
  *     extends CommandHandler[Schema, AuthContext, CommandPorts, A, P](spec)
  * }}}
  *
  * Convention: name the using parameter (`(using db: Db)`) so the body sees `db` both as a
  * contextual instance (for `.resolve` / back-ref accessors) AND as a regular val (for direct label
  * access like `db.users`). The `effects` parameter is conventionally named `ports` to keep
  * `ports.chatLlm.complete_!(...)` readable at the call site.
  *
  * The `argsValidator` using parameter falls back to the global `MarcelValidator.default` (no-op)
  * given, so commands without custom validation need zero ceremony. IMPORTANT for abstract
  * intermediaries (like the per-app `Handler[A, P]` alias): declare and forward the using parameter
  * (`(using argsValidator: MarcelValidator[A])`). Without forwarding, the implicit is resolved at
  * the alias definition where `A` is still abstract — the no-op default is captured there and every
  * leaf handler's custom `given MarcelValidator[Args]` is silently ignored.
  */
abstract class CommandHandler[-S, -AuthContext, -Ports, A, P](
    val spec: CommandSpec[S, AuthContext, A, P]
)(using
    argsValidator: MarcelValidator[A]
) extends CommandSpec[S, AuthContext, A, P](using spec.argsEncoder, spec.argsDecoder)(using
      spec.sensitiveArgFields
    ):

  override def name: CommandName = spec.name
  def validate(args: A, db: TypedDb[S], clock: Clock): List[OperationError] =
    spec.validate(args, db, clock)
  def optimisticHint(args: A, db: TypedDb[S]): List[EventDraft] = spec.optimisticHint(args, db)
  def access: AccessRule[S, AuthContext, A, P] = spec.access
  override def overridesWritePolicy: Boolean = spec.overridesWritePolicy
  override def whenDataChangedSinceSeen(conflict: Conflict[A]): ConflictDecision =
    spec.whenDataChangedSinceSeen(conflict)
  override def whenRejectedShows(args: A, rejection: Rejection[A]): Rejection[A] =
    spec.whenRejectedShows(args, rejection)
  override def serializationKey(args: A): Option[String] = spec.serializationKey(args)

  /** Framework-internal: the by-name invocation path (`invokeByName`) holds JSON args and needs the
    * key BEFORE dispatching. Undecodable args yield `None` — the invocation will be rejected with
    * INVALID_ARGS anyway, so it needs no serialization.
    */
  final def serializationKeyFromJson(argsJson: Json): Option[String] =
    AppCodeFailure.contained(
      argsDecoder.decodeJson(argsJson).toOption.flatMap(serializationKey)
    )

  /** Framework-internal: when `true`, the runtime passes `allowSystemEntities = true` to
    * `Writer.validateBatch` (letting this handler emit events that touch `@systemEntity` entities
    * such as `User` and `MigrationRecord`) AND binds `WriteRowGate.system` (row-level write rules
    * off). Framework-built-in handlers (the auth handlers in `marcel.auth.*`) mix in
    * [[SystemHandlerMarker]] to manage system state on behalf of the app. The boot-time
    * `runPendingMigrations` path bypasses this flag — it calls the writer directly with
    * `allowSystemEntities = true`.
    *
    * Sealed on purpose, in three layers:
    *   - `final`: "flip `system = true` to make the rejection go away" is not an override anyone
    *     can write — a qualified-private `def` alone would still be overridable from outside the
    *     qualifier (verified in SystemFlagSealSpec's history).
    *   - the [[SystemHandlerMarker]] mixin it keys on is `private[marcel]`: app code (package
    *     `app`) cannot reference it.
    *   - boot rejects any handler arriving through `RuntimeOptions.handlers` that reports `true` —
    *     list provenance, not package, so declaring `package marcel` in an app source file doesn't
    *     reopen the hatch.
    */
  private[marcel] final def system: Boolean = this.isInstanceOf[SystemHandlerMarker]

  private[marcel] def actorRequirement: ActorRequirement = ActorRequirement.AdmittedMember

  /** App-author entry point. Synchronous — call blocking SDKs/HTTP libs inline through the
    * `effects` registry; the runtime invokes it on a thread that may block. If the body throws, the
    * runtime turns it into a `HANDLER_THREW` rejection.
    *
    * `proof` is the value produced by the access rule: `User` for authenticated/requireScope rules,
    * `Unit` for public rules, or a custom domain type from `AccessRule.proving`. It is pre-verified
    * before `handle` is called — stamping `owner = proof.id` is safe under an authenticated rule
    * and a type error under a public rule.
    *
    * `db` arrives as a contextual parameter so the body has `Db` in scope implicitly. Naming the
    * parameter (`(using db: Db)`) also exposes it as a regular val. `effects` is positional so the
    * call site reads `ports.chatLlm.complete_!(...)` cleanly.
    */
  def handle(args: A, proof: P, ports: Ports)(using
      db: TypedDb[S]
  ): Either[OperationError, List[EventDraft]]

  /** The principal that owns the async work this command queues. */
  private[marcel] final def asyncPrincipal(actor: Option[RefTo[User]]): JobPrincipal =
    FrameworkAsyncWork.principalOf(name, system, actor)

  /** Handlers that need the command's frozen clock override this. */
  private[marcel] def handleAt(
      args: A,
      proof: P,
      ports: Ports,
      @annotation.unused clock: Clock
  )(using
      db: TypedDb[S]
  ): Either[OperationError, List[EventDraft]] = handle(args, proof, ports)

  /** Runs the command over `db` read through schema `S`. */
  private[marcel] final def handleOn(
      db: TypedDb[Any],
      args: A,
      actor: Option[User],
      ports: Ports,
      clock: Clock,
      authContext: AuthContext,
      reader: RowReader
  ): Either[List[OperationError], List[EventDraft]] =
    given schemaDb: TypedDb[S] = db.as[S]
    argsValidator.validate(args) match
      case err :: rest => Left((err :: rest).map(_.toOperationError))
      case Nil =>
        prove(args, actor, schemaDb, authContext).flatMap { proof =>
          // A conflict must not reveal a row the actor may not read.
          val patches = PatchConflicts.in(args, db, reader)
          ConflictRefusal.ofPatches(spec, patches, db.basis.cursorOrStart) match
            case Nil => validated(args, proof, ports, clock)
            case refusal => Left(refusal)
        }

  // May re-run on a read-set conflict; keep it pure and repeatable.
  private def validated(args: A, proof: P, ports: Ports, clock: Clock)(using
      db: TypedDb[S]
  ): Either[List[OperationError], List[EventDraft]] =
    validate(args, db, clock) match
      case err :: rest => Left(err :: rest)
      case Nil => handleAt(args, proof, ports, clock).left.map(List(_))

  private[marcel] final def handleFromJson(
      db: TypedDb[Any],
      argsJson: Json,
      actor: Option[User],
      ports: Ports,
      clock: Clock,
      authContext: AuthContext,
      reader: RowReader,
      sender: ArgsSender = ArgsSender.Program
  ): Either[List[OperationError], List[EventDraft]] =
    sender
      .read(argsJson, spec)
      .left
      .map(List(_))
      .flatMap(handleOn(db, _, actor, ports, clock, authContext, reader))

  /** Runs a command that a form sent, and asks it once about every conflict of the run. `Left` says
    * how to run it again, and nothing of this run counts.
    */
  private[marcel] final def handleCompared(
      db: TypedDb[Any],
      argsJson: Json,
      actor: Option[User],
      ports: Ports,
      clock: Clock,
      authContext: AuthContext,
      reader: RowReader,
      sender: ArgsSender,
      comparison: ArgumentComparison,
      mode: CommandRunMode
  ): Either[CommandRunMode, CommandRun] =
    given schemaDb: TypedDb[S] = db.as[S]
    val sent = argsJson.mapObject(args => JsonObject.fromMap(args.toMap ++ mode.newerValues))
    val admitted = for
      args <- sender.read(sent, spec).left.map(List(_))
      invalid = argsValidator.validate(args).map(_.toOperationError)
      proof <- prove(args, actor, schemaDb, authContext).left
        .map(errors => if invalid.isEmpty then errors else invalid)
      patches = PatchConflicts.in(args, db, reader)
      // A conflict must not reveal a row the actor may not read.
      _ <- ConflictRefusal.ofHiddenRow(spec, patches).map(List(_)).toLeft(())
    yield
      val outcome = if invalid.isEmpty then validated(args, proof, ports, clock) else Left(invalid)
      // The hint alone tells which rows a refused run would write.
      val drafts =
        outcome.getOrElse(AppCodeFailure.caught(optimisticHint(args, schemaDb)).getOrElse(Nil))
      val met =
        comparison.conflictsIn(argsEncoder(args), drafts, db, actor, reader, sensitiveArgNames)
      def settled =
        val facts = met.askingAboutOutdated
          .factsWith(patches.changes, mode.newerValues, db.basis.cursorOrStart)
        ConflictRefusal.of(spec, patches, facts) match
          case Nil =>
            val kept = Option.when(mode.newerValues.nonEmpty)(facts.compared)
            CommandRun(outcome, kept, mode.ifRefused)
          case refusal => CommandRun(Left(refusal))
      mode match
        case CommandRunMode.AsSent if met.outdated.nonEmpty =>
          Left(CommandRunMode.WithNewer(met.newerValues))
        case CommandRunMode.WithNewer(values)
            if outcome.isLeft || values.keySet.exists(met.stored) =>
          Left(CommandRunMode.AskingAboutNewer)
        case _ => Right(settled)
    admitted.fold(errors => mode.ifRefused.toLeft(CommandRun(Left(errors))), identity)

  private[marcel] final def proveFromJson(
      argsJson: Json,
      actor: Option[User],
      db: TypedDb[Any],
      authContext: AuthContext,
      sender: ArgsSender
  ): Either[List[OperationError], P] =
    sender
      .readSaved(argsJson, spec)
      .left
      .map(List(_))
      .flatMap(prove(_, actor, db.as[S], authContext))

/** Lift a `CommandSpec[S, A, Any]` into a schema-bound handler whose `handle` just replays
  * `optimisticHint` server-side. Used for commands where the optimistic events ARE the canonical
  * ones. Bound to `Ports = Any` because the handler ignores effects; by contravariance the result
  * fits any `RuntimeOptions[AppEffects]`. Binds `P = Any` — the proof is ignored.
  */
def pureHandler[S, AuthContext, A](
    s: CommandSpec[S, AuthContext, A, Any]
): CommandHandler[S, AuthContext, Any, A, Any] =
  new CommandHandler[S, AuthContext, Any, A, Any](s):
    def handle(args: A, proof: Any, ports: Any)(using db: TypedDb[S]) =
      Right(optimisticHint(args, db))

/** Zero-body handler form for commands whose canonical events are exactly the spec's
  * `optimisticHint` — i.e. CRUD-style commands that don't read external state and don't call effect
  * ports.
  *
  * {{{
  * object CreateItemHandler extends PureHandler(CreateItemCommand)
  * }}}
  *
  * `handle` is `final`. A handler that needs to call HTTP/secrets/SDKs cannot smuggle that into
  * `PureHandler` — switch the parent to `Handler` (the per-app alias for `CommandHandler`) and
  * override `handle` there. The compile error ("method handle cannot be overridden") is the
  * intentional guard-rail.
  *
  * Bound to `Ports = Any` and `P = Any` like `pureHandler`, so subclasses slot into any
  * `RuntimeOptions[AppEffects]` via contravariance, and the proof is ignored.
  */
abstract class PureHandler[S, AuthContext, A](commandSpec: CommandSpec[S, AuthContext, A, Any])(
    using argsValidator: MarcelValidator[A]
) extends CommandHandler[S, AuthContext, Any, A, Any](commandSpec):
  final def handle(args: A, proof: Any, ports: Any)(using
      db: TypedDb[S]
  ): Either[OperationError, List[EventDraft]] =
    Right(optimisticHint(args, db))
