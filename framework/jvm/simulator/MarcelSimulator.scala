package marcel.simulator

import cats.data.NonEmptyList
import cats.effect.std.Semaphore
import cats.effect.{IO, Resource, SyncIO}
import cats.syntax.traverse.*
import io.circe.Json
import io.circe.syntax.EncoderOps
import marcel.auth.{AuthConfig, AuthMiddleware, Password, RegisterUserCommand}
import marcel.effects.{
  Clock,
  EmailSender,
  FakeEmailSender,
  FileStorage,
  FileStorageBackend,
  InMemoryFileStorage,
  MovableClock,
  PortFakes,
  PortSubstitution,
  Random,
  ReconciliationFinding,
  SeededRandom
}
import marcel.jobs.JobWorker
import org.http4s.server.websocket.WebSocketBuilder2
import org.http4s.implicits.*
import marcel.boot.{RuntimeOptions, Secrets}
import marcel.core.{
  BuiltInJobTypes,
  ClientReqId,
  CommandName,
  CommandRejectedError,
  Commit,
  EntityName,
  Event,
  OperationError,
  QueryName,
  Ref,
  RefTo,
  UnknownCommandError
}
import marcel.entity.{MarcelEntity, User}
import marcel.read.{LiveQueryFailure, LiveQueryKey, LiveQueryOutcome}
import marcel.runtime.publication.ServedIndex
import marcel.runtime.Runtime
import marcel.server.{AppPublicUrl, MarcelServer, SensitiveRedaction}
import marcel.values.Email

import java.nio.file.{Files, Path}
import java.time.Instant
import java.util.Comparator

/** Only `ExactlyOne` can fail: `asAllOf` accepts any number, including none. */
final case class UnsatisfiedCreation(binding: CreatedBinding, createdRefs: List[Ref])

object ScenarioBindings:

  /** The one entity whose rows are actors. Compared HERE, when a binding becomes a value, so that
    * every later reader — `resolveActor` on the write side, `viewersOf` on the read side — asks the
    * [[ScenarioValue]] case instead of carrying an entity name around to re-compare.
    */
  val userEntityName: EntityName = MarcelEntity.of[User].name

  def createdRefsByEntityName(events: List[Event]): Map[EntityName, List[Ref]] =
    events
      .collect { case created: Event.EntityCreated => created.entity -> created.ref }
      .groupMap(_._1)(_._2)

  /** The one place a declared cardinality becomes a bound value. Order-preserving, and the FIRST
    * unsatisfied binding is the one reported (`traverse` over `Either` short-circuits).
    */
  def resolve(
      creates: List[CreatedBinding],
      createdRefsByEntityName: Map[EntityName, List[Ref]]
  ): Either[UnsatisfiedCreation, List[(String, ScenarioValue)]] =
    creates.traverse(binding =>
      resolveOne(binding, createdRefsByEntityName.getOrElse(binding.entityTypeName, Nil))
        .map(binding.scenarioName -> _)
    )

  /** `ExactlyOne` demands exactly one created ref; `AllCreated` accepts any number. */
  private def resolveOne(
      binding: CreatedBinding,
      createdRefs: List[Ref]
  ): Either[UnsatisfiedCreation, ScenarioValue] =
    binding.cardinality match
      case BindingCardinality.ExactlyOne =>
        createdRefs match
          case single :: Nil =>
            Right(singleValue(binding.entityTypeName, single))
          case other => Left(UnsatisfiedCreation(binding, other))
      case BindingCardinality.AllCreated =>
        Right(ScenarioValue.CreatedRefs(createdRefs))

  private def singleValue(entityTypeName: EntityName, entityRef: Ref): ScenarioValue =
    if entityTypeName == userEntityName then ScenarioValue.RegisteredUser(entityRef)
    else ScenarioValue.CreatedRef(entityRef)

  def resolvableRefs(values: Map[String, ScenarioValue]): Map[String, Ref] =
    values.flatMap((scenarioName, value) => value.substitutableRef.map(scenarioName -> _))

/** Runs a [[Scenario]] against a real, throwaway, in-process instance of the app. Command
  * validation, authorization, the writer and the projection are the real ones; the job worker's
  * schedule and the event log are replaced, every PORT is replaced by a fake, and `.register` is a
  * fixture primitive that mints a user past the auth ROUTE's registration policy.
  *
  * A port with no fake is refused at boot rather than run against its Live adapter: an effect
  * handler writes to the DB and calls its destination in the same body, so a real call would either
  * go out for real or throw on an unbound secret and take the handler's writes with it.
  */
object MarcelSimulator:

  /** Jobs one job step may run before it is declared never-quiescing (a job that reschedules itself
    * as immediately due).
    */
  val JobTickBudget: Int = 1000

  // One shared hash: no scenario step ever verifies a password, so per-registration bcrypt is
  // pure cost.
  private lazy val scenarioPasswordHash: String =
    Password.hashUnsafe("scenario-simulator")

  private def refusedBeforeRunning(
      startedAt: Instant,
      steps: Vector[ScenarioStep],
      portFakes: PortFakes[?]
  ): Option[SimulatorError] =
    NonEmptyList
      .fromList(ScenarioValidation.duplicateBindingNames(steps))
      .map(SimulatorError.DuplicateBindingNames.apply)
      .orElse(
        NonEmptyList
          .fromList(ScenarioValidation.duplicateExpectLabels(steps))
          .map(SimulatorError.DuplicateExpectLabels.apply)
      )
      .orElse(
        NonEmptyList
          .fromList(ScenarioValidation.conflictingBindingTypes(steps))
          .map(SimulatorError.SameStepBindingTypeConflict.apply)
      )
      .orElse(
        NonEmptyList
          .fromList(ScenarioValidation.backwardsClockSteps(steps, startedAt))
          .map(SimulatorError.AdvanceIntoPast.apply)
      )
      .orElse(
        // The clock is the run's own instrument: `.advance` moves the MovableClock this boot
        // creates, so a scenario-supplied `Clock` fake could only disconnect the time handlers read
        // from the time the scenario drives — refused with the true cause named.
        Option.when(portFakes.boundPortTypeNames.contains(classOf[Clock].getName))(
          SimulatorError.ClockFakeInstalled
        )
      )

  private[simulator] def frameworkShippedFakes(
      clock: MovableClock,
      startedAt: Instant
  ): PortFakes[Any] =
    PortFakes
      .frameworkOnly[Any]
      .withPort[Clock](clock)
      .withPort[Random](new SeededRandom(startedAt.toEpochMilli))
      .withPort[EmailSender](new FakeEmailSender)
      .withPort[FileStorage](new InMemoryFileStorage)

  /** Runs `steps` on the app's production options, stores and ports replaced. */
  private[simulator] def boot[AuthContext, CPorts, EPorts](
      startedAt: Instant,
      steps: Vector[ScenarioStep],
      appOptions: RuntimeOptions[AuthContext, CPorts, EPorts],
      portFakes: PortFakes[?],
      jobTickBudget: Int,
      portSubstitution: PortSubstitution[EPorts]
  ): IO[Either[SimulatorError, Trace]] =
    refusedBeforeRunning(startedAt, steps, portFakes) match
      case Some(refusal) => IO.pure(Left(refusal))
      case None =>
        execute(startedAt, steps, appOptions, portFakes, jobTickBudget, portSubstitution)

  private def execute[AuthContext, CPorts, EPorts](
      startedAt: Instant,
      steps: Vector[ScenarioStep],
      appOptions: RuntimeOptions[AuthContext, CPorts, EPorts],
      portFakes: PortFakes[?],
      jobTickBudget: Int,
      portSubstitution: PortSubstitution[EPorts]
  ): IO[Either[SimulatorError, Trace]] =
    // IO.defer: the clock and fakes are per run; a rerun must not resume them.
    IO.defer:
      val clock = new MovableClock(startedAt)
      val fakes = portFakes.over(frameworkShippedFakes(clock, startedAt)).materialize
      val uploads = fakes.get(classOf[FileStorage].getName) match
        case Some(backend: FileStorageBackend) => backend
        case _ => new InMemoryFileStorage
      substituted(appOptions, portSubstitution, fakes) match
        case Left(refusal) => IO.pure(Left(refusal))
        case Right(adapted) if !isTransactionClockThreaded(adapted, clock) =>
          IO.pure(Left(SimulatorError.ClockNotThreaded))
        case Right(adapted) =>
          scenarioRunScope.use { runDirectory =>
            val options =
              adapted
                .detachedFromDurableStores(runDirectory.resolve("scenario.db"))
                .copy(fileStorage = Some(uploads))
            Runtime
              .create(options)
              .use { runtime =>
                val workers = Runtime.handDrivenWorkers(runtime, options, IO(clock.currentInstant))
                wireFor(runtime, options, runDirectory).flatMap { wire =>
                  new Execution(
                    jobTickBudget,
                    runtime,
                    clock,
                    workers.everyJob,
                    workers.effectsOnly,
                    wire,
                    ScenarioPortRegistries(
                      commandPorts = options.commandPorts.ports,
                      ports = options.ports,
                      frameworkPorts = options.frameworkEffects.portsValue
                    )
                  ).interpret(steps.toList)
                }
              }
          }

  /** The app's OWN HTTP surface, stood up in process for `world.viewedBy(...)` to read through.
    * Assembled exactly as `MarcelServer.run` assembles it — the app's routes under the real
    * `AuthMiddleware` — so a viewer read exercises actor resolution, the route body and the app's
    * `ReadPolicy` rather than a simulator re-implementation of any of the three.
    *
    * Built inside the run scope: `webDirectory` lives under the run's own throwaway directory (the
    * static shell is never requested, but the routes want a path), and nothing here is written
    * process-globally, so the simulator's isolation invariants are untouched.
    */
  private def wireFor[AuthContext, CPorts, EPorts](
      runtime: Runtime[IO, AuthContext, CPorts, EPorts],
      options: RuntimeOptions[AuthContext, CPorts, EPorts],
      runDirectory: Path
  ): IO[ScenarioWire] =
    for
      webDirectory <- IO.blocking(Files.createDirectories(runDirectory.resolve("web")))
      webSocketBuilder <- WebSocketBuilder2[IO]
    yield new ScenarioWire(
      AuthMiddleware(AuthConfig(secret = ScenarioWire.sessionSecret), runtime.currentDb)(
        MarcelServer.routes(
          runtime,
          MarcelServer.schemaDoc(options),
          options.readPolicy,
          options.authContextEncoder,
          // Through the same merge production uses: a system NAME must resolve to the framework's
          // own definition, or a viewer read could be filtered against a different shape than the
          // one the runtime projected.
          Runtime.entityDefsByName(options.entities),
          access = options.access,
          scopeRegistry = options.scopeRegistry,
          adminJobsEnabled = false,
          webDir = fs2.io.file.Path.fromNioPath(webDirectory),
          ws = webSocketBuilder,
          servedIndex = ServedIndex.Source(webDirectory, AppPublicUrl.forScenarios)
        )
      ).orNotFound,
      // The same merge the routes above see: the strip decision and this compensating re-read
      // must never read different definitions of one entity.
      Runtime.mergedRuntimeEntities(options.entities).filter(_.unbounded).map(_.name)
    )

  /** Every viewer an `.expect` may ask about: the anonymous one, always — an app's public read
    * surface needs no registration — plus every scenario name `.register` bound, which is the same
    * rule `resolveActor` applies on the write side. Sorted by name so a run reads the wire in a
    * fixed order.
    */
  private[simulator] def viewersOf(
      bindings: Map[String, ScenarioValue]
  ): List[(ScenarioActor, Option[RefTo[User]])] =
    val registeredViewers = bindings.toList
      .flatMap((scenarioName, value) => value.actingUser.map(scenarioName -> _))
      .sortBy((scenarioName, _) => scenarioName)
      .map((scenarioName, userRef) => (ActingAs(scenarioName): ScenarioActor, Some(userRef)))
    (Anonymous, None) :: registeredViewers

  private[simulator] def substituted[AuthContext, CPorts, EPorts](
      appOptions: RuntimeOptions[AuthContext, CPorts, EPorts],
      portSubstitution: PortSubstitution[EPorts],
      fakesByPortType: Map[String, Any]
  ): Either[SimulatorError, RuntimeOptions[AuthContext, CPorts, EPorts]] =
    val commandPorts = appOptions.commandPorts.substitute(fakesByPortType)
    val ports = PortSubstitution.substitute(
      portSubstitution,
      appOptions.ports,
      fakesByPortType
    )
    val frameworkEffects = appOptions.frameworkEffects.substitute(fakesByPortType)
    (commandPorts, ports, frameworkEffects) match
      case (Right(substitutedCommandPorts), Right(substitutedPorts), Right(substitutedFramework)) =>
        Right(
          appOptions.copy(
            commandPorts = substitutedCommandPorts,
            ports = substitutedPorts,
            frameworkEffects = substitutedFramework,
            appPublicUrl = AppPublicUrl.forScenarios
          )
        )
      case _ =>
        val withoutFake =
          (commandPorts.left.toOption.toList ++ ports.left.toOption.toList ++
            frameworkEffects.left.toOption.toList)
            .flatMap(_.toList)
            .distinctBy(_.portTypeName)
        NonEmptyList
          .fromList(withoutFake)
          .map(SimulatorError.PortsWithoutFakes.apply)
          .toLeft(appOptions)

  private[simulator] def isTransactionClockThreaded[AuthContext, CPorts, EPorts](
      appOptions: RuntimeOptions[AuthContext, CPorts, EPorts],
      clock: MovableClock
  ): Boolean =
    appOptions.commandPorts.transactionClock eq clock

  // Acquired in this order so the configuration is restored only after the runtime has shut down.
  private def scenarioRunScope: Resource[IO, Path] =
    for
      _ <- processGlobalConfigScope
      runDirectory <- throwawayRuntimeDirectory
    yield runDirectory

  /** Serializes scenario runs process-wide. A Cats Effect semaphore, not `java.util.concurrent`:
    * its `permit` waits cancelably, so a queued run aborts without ever taking the permit.
    */
  private val processConfigGate: Semaphore[IO] =
    Semaphore.in[SyncIO, IO](1).unsafeRunSync()

  /** `Runtime.create` installs `Secrets` and the `SensitiveRedaction` key process-globally, so an
    * embedder gets its own configuration back only if the run saves and restores both. The third
    * process-global the commit path writes, `PresenceRegistry`, has only an all-or-nothing
    * `clear()` and so is left alone. A host runtime serving traffic in this same process still
    * reads the scenario's globals while the run lasts — inherent to the one-app-per-process design
    * those globals assume.
    */
  private[simulator] def processGlobalConfigScope: Resource[IO, Unit] =
    for
      _ <- processConfigGate.permit
      _ <- Resource.make(IO((Secrets.stateSnapshot, SensitiveRedaction.currentKey))) {
        (secretsBefore, redactionKeyBefore) =>
          IO {
            Secrets.restore(secretsBefore)
            SensitiveRedaction.restore(redactionKeyBefore)
          }
      }
    yield ()

  /** A fresh directory per run: `Runtime.create` opens the SQLite log's WAL/SHM companions and the
    * `effect-traces.jsonl`/`snapshot.json` sidecars next to `dbPath`, and a shared temp directory
    * would interleave unrelated runs. A failed deletion never fails a passing scenario.
    */
  private[simulator] def throwawayRuntimeDirectory: Resource[IO, Path] =
    Resource.make(IO.blocking(Files.createTempDirectory("marcel-scenario-"))) { runDirectory =>
      IO.blocking {
        val walked = Files.walk(runDirectory)
        try
          walked
            .sorted(Comparator.reverseOrder())
            .forEach(path =>
              val _ = Files.deleteIfExists(path)
            )
        finally walked.close()
      }.handleError(_ => ())
    }

  private final case class RunState(
      bindings: Map[String, ScenarioValue],
      records: Vector[StepRecord]
  )

  private object RunState:
    val empty: RunState = RunState(Map.empty, Vector.empty)

  /** A command step with its FINAL payload in hand — sentinels already substituted on the
    * `.command` path, the closure already run on the `.commandWith` path. Substitution never
    * touches a closure payload: `ref(...)` is a compile error inside the closure, so a
    * sentinel-shaped string there is app data by construction and must reach the runtime verbatim.
    * Everything after this point — invoke, outcome, bindings — is one path for both.
    */
  private final case class ResolvedCommand(
      actor: ScenarioActor,
      commandName: CommandName,
      payload: Json,
      expecting: ExpectedOutcome,
      creates: List[CreatedBinding]
  )

  /** A query step with its final args in hand: where the plain and closure branches become one. */
  private final case class ResolvedQuery(
      actor: ScenarioActor,
      queryName: QueryName,
      args: Json,
      expecting: ExpectedOutcome,
      bindsResultTo: Option[ResultBinding]
  )

  private enum WatchExpectation:
    case BindResult(binding: ResultBinding)
    case ExpectDenial

  private final class Execution[AuthContext, CPorts, EPorts](
      jobTickBudget: Int,
      runtime: Runtime[IO, AuthContext, CPorts, EPorts],
      clock: MovableClock,
      everyJobWorker: JobWorker[EPorts],
      effectJobWorker: JobWorker[EPorts],
      wire: ScenarioWire,
      portRegistries: ScenarioPortRegistries
  ):

    def interpret(steps: List[ScenarioStep]): IO[Either[SimulatorError, Trace]] =
      loop(0, steps, RunState.empty).map(_.map(finalState => Trace(finalState.records.toList)))

    private def loop(
        stepIndex: Int,
        remaining: List[ScenarioStep],
        state: RunState
    ): IO[Either[SimulatorError, RunState]] =
      remaining match
        case Nil => IO.pure(Right(state))
        case step :: rest =>
          runStep(stepIndex, step, state).flatMap:
            case Left(error) => IO.pure(Left(error))
            case Right(next) => loop(stepIndex + 1, rest, next)

    // complexity-allow: one exhaustive dispatch per step kind; splitting it would trade the
    // compiler's exhaustivity check for a catch-all.
    private def runStep(
        stepIndex: Int,
        step: ScenarioStep,
        state: RunState
    ): IO[Either[SimulatorError, RunState]] =
      val description = StepDescription.of(step)
      val outcome = step match
        case register: ScenarioStep.Register => runRegister(stepIndex, description, register, state)
        case command: ScenarioStep.Command =>
          runCommand(stepIndex, description, command, state)
        case command: ScenarioStep.CommandWith =>
          runCommandWith(stepIndex, description, command, state)
        case query: ScenarioStep.Query => runQuery(stepIndex, description, query, state)
        case query: ScenarioStep.QueryWith => runQueryWith(stepIndex, description, query, state)
        case ScenarioStep.Watch(actor, queryName, args, bindsResultTo) =>
          runWatch(
            stepIndex,
            description,
            actor,
            queryName,
            args,
            WatchExpectation.BindResult(bindsResultTo),
            state
          )
        case ScenarioStep.WatchExpecting(actor, queryName, args) =>
          runWatch(
            stepIndex,
            description,
            actor,
            queryName,
            args,
            WatchExpectation.ExpectDenial,
            state
          )
        case expect: ScenarioStep.Expect => runExpect(stepIndex, expect, state)
        case capture: ScenarioStep.Capture => runCapture(stepIndex, description, capture, state)
        case advance: ScenarioStep.Advance => IO.pure(Right(runAdvance(stepIndex, advance, state)))
        case advance: ScenarioStep.AdvanceTo =>
          IO.pure(Right(runAdvanceTo(stepIndex, advance, state)))
        case fireDue: ScenarioStep.FireDue =>
          runJobs(stepIndex, description, fireDue.creates, everyJobWorker, state)(
            StepRecord.JobsFired(stepIndex, clock.currentInstant, _)
          )
        case drainStep: ScenarioStep.DrainEffects =>
          runJobs(stepIndex, description, drainStep.creates, effectJobWorker, state)(
            StepRecord.EffectsDrained(stepIndex, clock.currentInstant, _)
          )
      // The ONE place an unexpected throwable becomes a StepRaised: every step body re-raises
      // what it cannot interpret and this handler renders it against the step.
      outcome.handleError(unexpected =>
        Left(
          SimulatorError.StepRaised(
            stepIndex,
            description,
            unexpected.getClass.getSimpleName,
            Option(unexpected.getMessage).getOrElse("")
          )
        )
      )

    // --- register -----------------------------------------------------------

    private def runRegister(
        stepIndex: Int,
        description: String,
        step: ScenarioStep.Register,
        state: RunState
    ): IO[Either[SimulatorError, RunState]] =
      Email.parse(step.email) match
        case Left(failure) =>
          IO.pure(Left(SimulatorError.InvalidEmail(stepIndex, description, step.email, failure)))
        case Right(email) => registerUser(stepIndex, description, step, email, state)

    private def registerUser(
        stepIndex: Int,
        description: String,
        step: ScenarioStep.Register,
        email: Email,
        state: RunState
    ): IO[Either[SimulatorError, RunState]] =
      val args = RegisterUserCommand(email = email, hashedPassword = scenarioPasswordHash)
      runtime
        .invokeByName(
          RegisterUserCommand.name,
          args.asJson,
          clientReqId = clientReqIdFor(stepIndex)
        )
        .attempt
        .flatMap:
          case Left(rejected: CommandRejectedError) =>
            IO.pure(
              Left(
                SimulatorError
                  .RegistrationRejected(stepIndex, description, step.email, rejected.errors)
              )
            )
          case Left(unexpected) => IO.raiseError(unexpected)
          case Right(events) =>
            createdUserRef(events) match
              case None =>
                IO.raiseError(
                  new IllegalStateException(
                    "RegisterUser persisted no user; the framework auth flow changed shape"
                  )
                )
              case Some(userRef) =>
                IO.pure(Right(bindRegisteredUser(stepIndex, step, userRef, state)))

    private def bindRegisteredUser(
        stepIndex: Int,
        step: ScenarioStep.Register,
        userRef: RefTo[User],
        state: RunState
    ): RunState =
      state.copy(
        bindings = state.bindings
          .updated(step.bindingName, ScenarioValue.RegisteredUser(userRef.toRef)),
        records = state.records :+
          StepRecord.Registered(stepIndex, step.email, step.bindingName, userRef)
      )

    private def createdUserRef(events: List[Event]): Option[RefTo[User]] =
      events.collectFirst {
        case created: Event.EntityCreated if created.entity == ScenarioBindings.userEntityName =>
          RefTo[User](created.ref.value)
      }

    // --- command ------------------------------------------------------------

    /** Sentinel substitution belongs to the plain-command path ONLY: a `.command` payload is the
      * one place `ref(...)` can put a sentinel. Refusal order — actor, then sentinels — is shared
      * with `.commandWith` so both command kinds refuse the same mistake the same way.
      */
    private def runCommand(
        stepIndex: Int,
        description: String,
        step: ScenarioStep.Command,
        state: RunState
    ): IO[Either[SimulatorError, RunState]] =
      resolveActor(stepIndex, description, step.actor, state) match
        case Left(error) => IO.pure(Left(error))
        case Right(actor) =>
          substitutedPayload(stepIndex, description, step.payload, state) match
            case Left(refusal) => IO.pure(Left(refusal))
            case Right(payload) =>
              invokeCommand(
                stepIndex,
                description,
                ResolvedCommand(
                  step.actor,
                  step.commandName,
                  payload,
                  step.expecting,
                  step.creates
                ),
                actor,
                state
              )

    /** The only step whose payload is computed rather than carried. The world is read HERE, right
      * before the invoke, so the closure sees every earlier step's writes — that is the whole point
      * of the step, and the reason the payload cannot be built when the scenario is. The actor is
      * resolved BEFORE the closure runs, matching `.command`'s refusal order: on the dynamic
      * `Scenario.withSteps` path an unknown actor must refuse as `UnknownActor`, not be masked by
      * whatever a closure that could never invoke happens to throw.
      */
    private def runCommandWith(
        stepIndex: Int,
        description: String,
        step: ScenarioStep.CommandWith,
        state: RunState
    ): IO[Either[SimulatorError, RunState]] =
      resolveActor(stepIndex, description, step.actor, state) match
        case Left(error) => IO.pure(Left(error))
        case Right(actor) =>
          runtime.currentDb.flatMap { projection =>
            val world = WorldView(state.bindings)
            computedPayload(
              stepIndex,
              description,
              () =>
                step.payload(
                  ScenarioObservation.omniscientOnly(world, projection, portRegistries)
                )
            ) match
              case Left(refusal) => IO.pure(Left(refusal))
              case Right(payload) =>
                invokeCommand(
                  stepIndex,
                  description,
                  ResolvedCommand(
                    step.actor,
                    step.commandName,
                    payload,
                    step.expecting,
                    step.creates
                  ),
                  actor,
                  state
                )
          }

    /** Runs a `.commandWith`/`.queryWith` closure, turning a throw into the refusal that names the
      * closure rather than the runtime.
      */
    private def computedPayload(
        stepIndex: Int,
        description: String,
        compute: () => Json
    ): Either[SimulatorError, Json] =
      try Right(compute())
      catch
        case raised: Throwable =>
          Left(
            SimulatorError.PayloadClosureRaised(
              stepIndex,
              description,
              raised.getClass.getSimpleName,
              Option(raised.getMessage).getOrElse("")
            )
          )

    private def substitutedPayload(
        stepIndex: Int,
        description: String,
        payload: Json,
        state: RunState
    ): Either[SimulatorError, Json] =
      val substitutableRefs = ScenarioBindings.resolvableRefs(state.bindings)
      ScenarioRef.substitute(payload, substitutableRefs).left.map { unresolvedNames =>
        val collectivelyBound = unresolvedNames.toList.filter(name =>
          state.bindings.get(name).exists {
            case _: ScenarioValue.CreatedRefs => true
            case _: ScenarioValue.RegisteredUser | _: ScenarioValue.CreatedRef |
                _: ScenarioValue.Answered | _: ScenarioValue.Captured =>
              false
          }
        )
        SimulatorError.UnresolvedScenarioRef(
          stepIndex,
          description,
          unresolvedNames,
          substitutableRefs.keys.toList.sorted,
          collectivelyBound
        )
      }

    private def invokeCommand(
        stepIndex: Int,
        description: String,
        step: ResolvedCommand,
        actor: Option[RefTo[User]],
        state: RunState
    ): IO[Either[SimulatorError, RunState]] =
      runtime
        .invokeByNameCommit(
          step.commandName,
          step.payload,
          actor = actor,
          clientReqId = clientReqIdFor(stepIndex)
        )
        .attempt
        .flatMap:
          case Left(unknown: UnknownCommandError) =>
            IO.pure(
              Left(
                SimulatorError
                  .UnknownCommand(stepIndex, description, unknown.command.value)
              )
            )
          case Left(rejected: CommandRejectedError) =>
            IO.pure(rejectedOutcome(stepIndex, description, step, state, rejected.errors))
          case Left(unexpected) => IO.raiseError(unexpected)
          case Right(committed) =>
            IO.pure(acceptedOutcome(stepIndex, description, step, state, committed))

    private def rejectedOutcome(
        stepIndex: Int,
        description: String,
        step: ResolvedCommand,
        state: RunState,
        errors: List[OperationError]
    ): Either[SimulatorError, RunState] =
      val recorded = Right(
        state.copy(records =
          state.records :+ StepRecord.CommandRan(
            stepIndex,
            step.commandName,
            step.actor,
            CommandOutcomeRecord.Rejected(errors)
          )
        )
      )
      RefusalVerdict.of(step.expecting, errors) match
        case RefusalVerdict.Expected => recorded
        case RefusalVerdict.NotExpected =>
          Left(
            SimulatorError.UnexpectedRejection(
              stepIndex,
              description,
              step.commandName.value,
              errors
            )
          )
        case RefusalVerdict.Crashed(defectCodes) =>
          Left(
            SimulatorError.OperationCrashed(
              stepIndex,
              description,
              step.commandName.value,
              defectCodes,
              errors
            )
          )
        case RefusalVerdict.NoReason =>
          Left(
            SimulatorError
              .RefusalWithoutReason(stepIndex, description, step.commandName.value)
          )
        case RefusalVerdict.WrongCode(expectedCode) =>
          Left(
            SimulatorError.RejectionCodeMismatch(
              stepIndex,
              description,
              step.commandName.value,
              expectedCode,
              errors
            )
          )

    private def acceptedOutcome(
        stepIndex: Int,
        description: String,
        step: ResolvedCommand,
        state: RunState,
        committed: Commit
    ): Either[SimulatorError, RunState] =
      SuccessVerdict.of(step.expecting) match
        case SuccessVerdict.RefusalMissing(expectedCode) =>
          Left(
            SimulatorError.ExpectedRejectionMissing(
              stepIndex,
              description,
              step.commandName.value,
              expectedCode
            )
          )
        case SuccessVerdict.AnyRefusalMissing =>
          Left(
            SimulatorError
              .ExpectedAnyRejectionMissing(stepIndex, description, step.commandName.value)
          )
        case SuccessVerdict.Expected =>
          val events = committed.events
          val created = ScenarioBindings.createdRefsByEntityName(events)
          ScenarioBindings.resolve(step.creates, created) match
            case Left(unsatisfied) =>
              Left(unsatisfiedCreation(stepIndex, description, unsatisfied))
            case Right(bound) =>
              Right(
                state.copy(
                  bindings = state.bindings ++ bound,
                  records = state.records :+ StepRecord.CommandRan(
                    stepIndex,
                    step.commandName,
                    step.actor,
                    CommandOutcomeRecord.Accepted(created, events)
                  )
                )
              )

    // --- query --------------------------------------------------------------

    /** The plain-args branch: `ref(...)` sentinels are substituted here, actor refusal first. */
    private def runQuery(
        stepIndex: Int,
        description: String,
        step: ScenarioStep.Query,
        state: RunState
    ): IO[Either[SimulatorError, RunState]] =
      resolveActor(stepIndex, description, step.actor, state) match
        case Left(error) => IO.pure(Left(error))
        case Right(actor) =>
          substitutedPayload(stepIndex, description, step.args, state) match
            case Left(refusal) => IO.pure(Left(refusal))
            case Right(args) =>
              askQuery(
                stepIndex,
                description,
                ResolvedQuery(step.actor, step.queryName, args, step.expecting, step.bindsResultTo),
                actor,
                state
              )

    /** The closure branch. No substitution runs — `ref(...)` is a compile error inside the closure,
      * so a sentinel-shaped string in these args is app data.
      */
    private def runQueryWith(
        stepIndex: Int,
        description: String,
        step: ScenarioStep.QueryWith,
        state: RunState
    ): IO[Either[SimulatorError, RunState]] =
      resolveActor(stepIndex, description, step.actor, state) match
        case Left(error) => IO.pure(Left(error))
        case Right(actor) =>
          runtime.currentDb.flatMap { projection =>
            val world = WorldView(state.bindings)
            computedPayload(
              stepIndex,
              description,
              () =>
                step.args(
                  ScenarioObservation.omniscientOnly(world, projection, portRegistries)
                )
            ) match
              case Left(refusal) => IO.pure(Left(refusal))
              case Right(args) =>
                askQuery(
                  stepIndex,
                  description,
                  ResolvedQuery(
                    step.actor,
                    step.queryName,
                    args,
                    step.expecting,
                    step.bindsResultTo
                  ),
                  actor,
                  state
                )
          }

    private def runWatch(
        stepIndex: Int,
        description: String,
        actor: ScenarioActor,
        queryName: QueryName,
        args: Json,
        expectation: WatchExpectation,
        state: RunState
    ): IO[Either[SimulatorError, RunState]] =
      val resolved =
        for
          viewer <- resolveActor(stepIndex, description, actor, state)
          resolvedArgs <- substitutedPayload(stepIndex, description, args, state)
        yield (viewer, resolvedArgs)
      resolved match
        case Left(refusal) => IO.pure(Left(refusal))
        case Right((viewer, resolvedArgs)) =>
          wire.watchLiveQuery(viewer, LiveQueryKey.of(queryName, resolvedArgs)).map { outcome =>
            (outcome, expectation) match
              case (
                    LiveQueryOutcome.Failure(LiveQueryFailure.Denied),
                    WatchExpectation.ExpectDenial
                  ) =>
                Right(
                  state.copy(records =
                    state.records :+
                      StepRecord.WatchDenied(stepIndex, queryName, actor, resolvedArgs)
                  )
                )
              case (
                    LiveQueryOutcome.Failure(LiveQueryFailure.Denied),
                    WatchExpectation.BindResult(_)
                  ) =>
                Left(SimulatorError.LiveQueryDenied(stepIndex, description, queryName.value))
              case (LiveQueryOutcome.Failure(LiveQueryFailure.Failed), _) =>
                Left(SimulatorError.LiveQueryFailed(stepIndex, description, queryName.value))
              case (LiveQueryOutcome.Ready(_), WatchExpectation.ExpectDenial) =>
                Left(
                  SimulatorError
                    .ExpectedAnyRejectionMissing(stepIndex, description, queryName.value)
                )
              case (LiveQueryOutcome.Ready(result), WatchExpectation.BindResult(binding)) =>
                binding
                  .decode(result)
                  .left
                  .map(
                    SimulatorError
                      .QueryResultUndecodable(stepIndex, description, queryName.value, _)
                  )
                  .map(value =>
                    state.copy(
                      bindings = state.bindings.updated(
                        binding.scenarioName,
                        ScenarioValue.Answered(queryName, value)
                      ),
                      records = state.records :+ StepRecord
                        .Watched(stepIndex, queryName, actor, resolvedArgs, result)
                    )
                  )
          }

    private def askQuery(
        stepIndex: Int,
        description: String,
        step: ResolvedQuery,
        actor: Option[RefTo[User]],
        state: RunState
    ): IO[Either[SimulatorError, RunState]] =
      wire.askQuery(actor, step.queryName, step.args, step.bindsResultTo).map {
        case QueryWireOutcome.QueryNotRegistered =>
          Left(SimulatorError.UnknownQuery(stepIndex, description, step.queryName.value))
        case QueryWireOutcome.Answered(result, binding) =>
          answeredQueryOutcome(stepIndex, description, step, state, result, binding)
        case QueryWireOutcome.Refused(errors) =>
          refusedQueryOutcome(stepIndex, description, step, state, errors)
      }

    private def answeredQueryOutcome(
        stepIndex: Int,
        description: String,
        step: ResolvedQuery,
        state: RunState,
        result: Json,
        binding: Either[String, Option[Any]]
    ): Either[SimulatorError, RunState] =
      SuccessVerdict.of(step.expecting) match
        case SuccessVerdict.RefusalMissing(expectedCode) =>
          Left(
            SimulatorError.ExpectedRejectionMissing(
              stepIndex,
              description,
              step.queryName.value,
              expectedCode
            )
          )
        case SuccessVerdict.AnyRefusalMissing =>
          Left(
            SimulatorError
              .ExpectedAnyRejectionMissing(stepIndex, description, step.queryName.value)
          )
        case SuccessVerdict.Expected =>
          val recorded = state.records :+ StepRecord.Queried(
            stepIndex,
            step.queryName,
            step.actor,
            step.args,
            QueryOutcomeRecord.Answered(result)
          )
          (step.bindsResultTo, binding) match
            case (None, Right(None)) => Right(state.copy(records = recorded))
            case (Some(resultBinding), Right(Some(value))) =>
              Right(
                state.copy(
                  bindings = state.bindings.updated(
                    resultBinding.scenarioName,
                    ScenarioValue.Answered(step.queryName, value)
                  ),
                  records = recorded
                )
              )
            case (_, Left(detail)) =>
              Left(
                SimulatorError.QueryResultUndecodable(
                  stepIndex,
                  description,
                  step.queryName.value,
                  detail
                )
              )
            case _ =>
              throw new IllegalStateException(
                "query binding result did not match the requested binding"
              )

    private def refusedQueryOutcome(
        stepIndex: Int,
        description: String,
        step: ResolvedQuery,
        state: RunState,
        errors: List[OperationError]
    ): Either[SimulatorError, RunState] =
      val recorded = Right(
        state.copy(records =
          state.records :+ StepRecord.Queried(
            stepIndex,
            step.queryName,
            step.actor,
            step.args,
            QueryOutcomeRecord.Refused(errors)
          )
        )
      )
      RefusalVerdict.of(step.expecting, errors) match
        case RefusalVerdict.Expected => recorded
        case RefusalVerdict.NotExpected =>
          Left(
            SimulatorError.UnexpectedQueryRejection(
              stepIndex,
              description,
              step.queryName.value,
              errors
            )
          )
        case RefusalVerdict.Crashed(defectCodes) =>
          Left(
            SimulatorError.OperationCrashed(
              stepIndex,
              description,
              step.queryName.value,
              defectCodes,
              errors
            )
          )
        // Unreachable here: the wire refuses an empty `errors` body first. Kept so the query path
        // takes the shared verdict whole.
        case RefusalVerdict.NoReason =>
          Left(
            SimulatorError.RefusalWithoutReason(stepIndex, description, step.queryName.value)
          )
        case RefusalVerdict.WrongCode(expectedCode) =>
          Left(
            SimulatorError.RejectionCodeMismatch(
              stepIndex,
              description,
              step.queryName.value,
              expectedCode,
              errors
            )
          )

    private def resolveActor(
        stepIndex: Int,
        description: String,
        actor: ScenarioActor,
        state: RunState
    ): Either[SimulatorError, Option[RefTo[User]]] =
      actor match
        case Anonymous => Right(None)
        case ActingAs(scenarioName) =>
          state.bindings
            .get(scenarioName)
            .flatMap(_.actingUser)
            .toRight(SimulatorError.UnknownActor(stepIndex, description, scenarioName))
            .map(Some(_))

    // --- expect -------------------------------------------------------------

    private def runCapture(
        stepIndex: Int,
        description: String,
        step: ScenarioStep.Capture,
        state: RunState
    ): IO[Either[SimulatorError, RunState]] =
      runtime.currentDb.map { projection =>
        val world = WorldView(state.bindings)
        try
          val captured = step.read(
            ScenarioObservation.omniscientOnly(world, projection, portRegistries)
          )
          Right(
            state.copy(
              bindings = state.bindings.updated(step.bindingName, ScenarioValue.Captured(captured)),
              records = state.records :+ StepRecord.Captured(stepIndex, step.bindingName)
            )
          )
        catch
          case raised: Throwable =>
            Left(
              SimulatorError.CaptureClosureRaised(
                stepIndex,
                description,
                raised.getClass.getSimpleName,
                Option(raised.getMessage).getOrElse("")
              )
            )
      }

    private def runExpect(
        stepIndex: Int,
        step: ScenarioStep.Expect,
        state: RunState
    ): IO[Either[SimulatorError, RunState]] =
      // Sequential on purpose: a scenario run is deterministic, down to the order its wire reads
      // reach the app's log.
      (for
        projection <- runtime.currentDb
        viewerReads <- viewerReadsFor(state)
      yield (projection, viewerReads)).map { (projection, viewerReads) =>
        val world = WorldView(state.bindings)
        val recorded =
          state.copy(records = state.records :+ StepRecord.Observed(stepIndex, step.label, world))
        try
          step.assertion(
            ScenarioObservation(world, projection, viewerReads, portRegistries)
          )
          Right(recorded)
        catch
          case failure: Throwable =>
            Left(
              SimulatorError.ExpectationFailed(
                stepIndex,
                step.label,
                Option(failure.getMessage).getOrElse(failure.getClass.getSimpleName)
              )
            )
      }

    /** Materialized BEFORE the assertion runs, for every viewer the scenario has: an `.expect`
      * block is synchronous, a wire read is `IO`, and the closure is opaque — nothing can tell
      * which viewers it will touch without running it. Eager is a deliberate cost decision, not an
      * oversight: one in-process snapshot read (plus one per `@unbounded` entity) per viewer per
      * expect, transient — nothing of it outlives the assertion — and bounded by scenario size,
      * since every viewer and every row exists because a step created it. Scenarios are behavior
      * specs, not bulk-load tests; a scenario large enough for this to hurt should shrink before
      * this read grows a laziness protocol.
      */
    private def viewerReadsFor(state: RunState): IO[ViewerReads] =
      MarcelSimulator
        .viewersOf(state.bindings)
        .traverse((viewer, userRef) => wire.visibleRows(userRef).map(viewer -> _))
        .map(rowsByViewer => ViewerReads(rowsByViewer.toMap))

    // --- advance ------------------------------------------------------------

    private def runAdvance(stepIndex: Int, step: ScenarioStep.Advance, state: RunState): RunState =
      val landedAt = clock.advanceBy(step.by)
      state.copy(records = state.records :+ StepRecord.ClockAdvanced(stepIndex, step.by, landedAt))

    /** A backwards target never reaches here: it is refused before the run boots. */
    private def runAdvanceTo(
        stepIndex: Int,
        step: ScenarioStep.AdvanceTo,
        state: RunState
    ): RunState =
      val landedAt = clock.moveTo(step.at)
      state.copy(records = state.records :+ StepRecord.ClockMovedTo(stepIndex, landedAt))

    // --- fireDue / drainEffects ---------------------------------------------

    private def runJobs(
        stepIndex: Int,
        description: String,
        creates: List[CreatedBinding],
        worker: JobWorker[EPorts],
        state: RunState
    )(record: List[FiredJob] => StepRecord): IO[Either[SimulatorError, RunState]] =
      drain(stepIndex, description, worker, Nil, consecutiveClaimLosses = 0).map:
        case Left(error) => Left(error)
        case Right(fired) =>
          // The runtime's own commits, so this slice carries ephemeral-entity events the durable
          // store never holds and nothing has to re-read the log.
          val stepEvents = fired.flatMap(_.producedEvents)
          NonEmptyList.fromList(rejectedCompletions(stepEvents)) match
            case Some(rejections) =>
              Left(SimulatorError.EffectCompletionRejected(stepIndex, description, rejections))
            case None =>
              NonEmptyList.fromList(failedJobs(fired)) match
                case Some(failures) =>
                  Left(SimulatorError.JobsFailed(stepIndex, description, failures))
                case None => boundOutcome(stepIndex, description, creates, fired, state)(record)

    private def boundOutcome(
        stepIndex: Int,
        description: String,
        creates: List[CreatedBinding],
        fired: List[FiredJob],
        state: RunState
    )(record: List[FiredJob] => StepRecord): Either[SimulatorError, RunState] =
      val created =
        ScenarioBindings.createdRefsByEntityName(fired.flatMap(_.producedEvents))
      ScenarioBindings.resolve(creates, created) match
        case Left(unsatisfied) => Left(unsatisfiedCreation(stepIndex, description, unsatisfied))
        case Right(bound) =>
          Right(
            state.copy(
              bindings = state.bindings ++ bound,
              records = state.records :+ record(fired)
            )
          )

    private def failedJobs(fired: List[FiredJob]): List[FailedJob] =
      fired.flatMap { job =>
        def failed(error: String, retryAt: Option[Instant]) =
          FailedJob(job.jobId.value, job.jobType, error, retryAt)
        val isHandedOff = job.producedEvents.exists {
          case _: Event.EffectAutoReconciliationStarted => true
          case _ => false
        }
        val foundFailure = job.producedEvents
          .collectFirst { case reconciled: Event.EffectReconciled =>
            reconciled.finding
          }
          .collect { case ReconciliationFinding.ProviderFailed(error, _) => error }
        val isLookup = job.jobType == BuiltInJobTypes.EffectReconciliation
        foundFailure
          .map(failed(_, None))
          .orElse(job.outcome match
            case FiredJobOutcome.Failed(_, Some(_)) if isLookup => None
            case FiredJobOutcome.Failed(_, _) if isHandedOff => None
            case FiredJobOutcome.Failed(error, retryAt) => Some(failed(error, retryAt))
            case FiredJobOutcome.Succeeded | _: FiredJobOutcome.Cancelled => None)
      }

    /** A lost claim resyncs the ready index, so a live job wins the retry; one that keeps losing
      * means dueness and claimability disagree — a simulator bug that must not read as quiescence.
      */
    private val ClaimLostRetryLimit = 3

    /** Asks [[JobWorker.hasDueJob]] only at the budget, which bounds jobs run. */
    private def drain(
        stepIndex: Int,
        description: String,
        worker: JobWorker[EPorts],
        firedSoFar: List[FiredJob],
        consecutiveClaimLosses: Int
    ): IO[Either[SimulatorError, List[FiredJob]]] =
      if firedSoFar.sizeIs >= jobTickBudget then
        worker.hasDueJob.map:
          case false => Right(firedSoFar)
          case true =>
            Left(
              SimulatorError.JobsNeverQuiesced(
                stepIndex,
                description,
                jobTickBudget,
                clock.currentInstant.toString
              )
            )
      else
        worker.tickOutcome.flatMap:
          case JobWorker.TickOutcome.NothingDue => IO.pure(Right(firedSoFar))
          case JobWorker.TickOutcome.ClaimLost(_) if consecutiveClaimLosses < ClaimLostRetryLimit =>
            drain(stepIndex, description, worker, firedSoFar, consecutiveClaimLosses + 1)
          case JobWorker.TickOutcome.ClaimLost(job) =>
            IO.raiseError(
              new IllegalStateException(
                s"job ${job.id.value} (${job.jobType}) stayed due but lost its claim " +
                  s"$ClaimLostRetryLimit times in a row; refusing to report quiescence with " +
                  "due work still queued"
              )
            )
          case JobWorker.TickOutcome.Ran(job, commits) =>
            val producedEvents = commits.flatMap(_.events)
            FiredJob.outcomeOf(job.id, producedEvents) match
              case None =>
                IO.raiseError(
                  new IllegalStateException(
                    s"job ${job.id.value} (${job.jobType}) ran but appended no lifecycle event; " +
                      "the worker's outcome contract changed shape"
                  )
                )
              case Some(outcome) =>
                drain(
                  stepIndex,
                  description,
                  worker,
                  firedSoFar :+ FiredJob(job.id, job.jobType, outcome, producedEvents),
                  consecutiveClaimLosses = 0
                )

    private def rejectedCompletions(events: List[Event]): List[RejectedEffectCompletion] =
      events.collect { case rejected: Event.EffectLocalCompletionRejected =>
        RejectedEffectCompletion(
          rejected.trackedEffectId.value,
          rejected.attemptNumber,
          rejected.reason
        )
      }

  // --- shared helpers -------------------------------------------------------

  private def clientReqIdFor(stepIndex: Int): ClientReqId =
    // The runtime deduplicates by this id; a shared one would replay the first commit every step.
    ClientReqId(s"scenario-step-$stepIndex")

  private def unsatisfiedCreation(
      stepIndex: Int,
      description: String,
      unsatisfied: UnsatisfiedCreation
  ): SimulatorError =
    SimulatorError.SingleCreationUnsatisfied(
      stepIndex,
      description,
      unsatisfied.binding.scenarioName,
      unsatisfied.binding.entityTypeName.value,
      unsatisfied.createdRefs.map(_.value)
    )
