package marcel.simulator

import cats.data.NonEmptyList
import marcel.boot.AppStartupFailure
import marcel.core.{DefectCode, OperationError}
import marcel.values.DomainPrimitiveFailure
import marcel.effects.RegisteredPort

import java.time.Instant
import scala.concurrent.duration.FiniteDuration

/** Why the simulator stopped. The messages are the product: they are what a coder agent reads when
  * a scenario fails.
  */
sealed trait SimulatorError:
  def message: String
  def cause: Option[Throwable] = None

object SimulatorError:

  final case class DuplicateExpectLabels(labels: NonEmptyList[String]) extends SimulatorError:
    def message: String =
      s"This scenario labels more than one `.expect` step ${quoted(labels.toList)}.\n" +
        "`trace.at(label)` reads one world per label, so a repeated label makes it ambiguous " +
        "which step's world comes back. Say what each expectation is actually checking."

  final case class DuplicateBindingNames(names: NonEmptyList[String]) extends SimulatorError:
    def message: String =
      s"This scenario binds ${names.toList.mkString(", ")} more than once, so `ref(...)` and " +
        "every assertion naming one of them would be ambiguous.\n" +
        "The compiler cannot catch this through `.pipe(...)` — inside a sub-scenario the " +
        "environment is abstract — so rename the binding in the sub-scenario or in its caller."

  /** Refused before anything ran: the clock never moves backwards — event timestamps, job due-times
    * and `createdAt` stamps all assume forward time.
    */
  final case class AdvanceIntoPast(backwardsSteps: NonEmptyList[BackwardsClockStep])
      extends SimulatorError:
    def message: String =
      val listed = backwardsSteps.toList.map(_.described).mkString("; ")
      s"This scenario moves the clock backwards: $listed.\n" +
        "Time only moves forward in a scenario — event timestamps and job due-times assume it — " +
        "so a negative `.advance(...)`, or an `.advanceTo(...)` naming an instant the clock has " +
        "already passed, is refused instead of silently retreating the clock.\n" +
        "Reorder the steps so the earlier moment comes first, fix the duration's sign, or name a " +
        "later instant."

  /** Refused before anything ran: the run-time twin of the DSL's compile-time same-step
    * same-entity-type ban, for step lists built through `Scenario.withSteps`.
    */
  final case class SameStepBindingTypeConflict(conflicts: NonEmptyList[BindingTypeConflict])
      extends SimulatorError:
    def message: String =
      val listed = conflicts.toList
        .map(conflict => s"step ${conflict.stepIndex} binds '${conflict.entityTypeName}' twice")
        .mkString("; ")
      s"This scenario has a step whose `creates` claims the same entity type more than once: " +
        s"$listed.\n" +
        "Which created entity would go to which name is undecidable, so the step is refused — " +
        "bind them all under one name with `creates = \"...\".asAllOf[...]`."

  /** `boundNames` are the names a `ref(...)` could resolve — the SINGLE bindings.
    * `collectivelyBoundNames` are the unresolved names that ARE bound, but with `asAllOf`: a
    * sentinel is one string and a collective binding has no single ref for it to become, so the
    * message must neither list such a name as available nor claim it was never bound.
    */
  final case class UnresolvedScenarioRef(
      stepIndex: Int,
      stepDescription: String,
      unresolvedNames: NonEmptyList[String],
      boundNames: List[String],
      collectivelyBoundNames: List[String]
  ) extends SimulatorError:
    def message: String =
      val names = unresolvedNames.toList
      val sentinels = names.map(name => s"\"${ScenarioRef.sentinel(name)}\"")
      val collectiveLine =
        if collectivelyBoundNames.isEmpty then ""
        else
          "  bound collectively with `asAllOf` (a single `ref(...)` cannot point into a list): " +
            s"${collectivelyBoundNames.mkString(", ")}\n"
      s"${at(stepIndex, stepDescription)}: ${quoted(names)} " +
        s"${wasWere(names)} referenced with `ref(...)` but no earlier step bound " +
        s"${itThem(names)}.\n" +
        s"  bound at this point: ${namesOrNothing(boundNames)}\n" +
        collectiveLine +
        s"  unresolved in the payload: ${sentinels.mkString(", ")}\n" +
        "An unresolved sentinel would reach the app as a literal string, so the step is refused " +
        "instead of invoked."

  final case class AppFailedToStart(failure: AppStartupFailure) extends SimulatorError:
    def message: String = failure.getMessage
    override def cause: Option[Throwable] = Some(failure)

  /** Refused before anything ran: the app does not read the simulator's clock. */
  case object ClockNotThreaded extends SimulatorError:
    def message: String =
      "The app does not read the simulator's clock.\n" +
        "`CommandPorts` has no `Clock` port, so the runtime and every handler would read host " +
        "wall time — `.advance(...)` would then never make anything due.\nDeclare a " +
        "`clock: Clock` port on `CommandPorts` (the simulator installs its own clock over it)."

  /** Refused before anything ran: the simulator owns the clock, so a user-installed `Clock` fake
    * could only disconnect `.advance` from the time the app reads.
    */
  case object ClockFakeInstalled extends SimulatorError:
    def message: String =
      "This scenario binds a fake for `Clock`, but the clock is the simulator's own " +
        "instrument: the run boots with a movable clock that `.advance(...)` drives and the " +
        "runtime dates the log with, so a bound `Clock` fake would disconnect the time " +
        "handlers read from the time the scenario controls.\n" +
        "Remove `.withPort[Clock](...)`: set the starting instant with " +
        "`.startingAt(...)` and move time with `.advance(...)` / `.advanceTo(...)`."

  /** Refused at boot: a port had no fake, so the run would have reached the real destination. */
  final case class PortsWithoutFakes(ports: NonEmptyList[RegisteredPort]) extends SimulatorError:
    def message: String =
      val listed = ports.toList
        .map(port => s"  ${port.fieldName}: ${port.portTypeName}")
        .mkString("\n")
      val bindings = ports.toList
        .map(port => s"      .withPort[${PortsWithoutFakes.sourceName(port)}](Fake...())")
        .mkString("\n")
      "This app has ports with no fake bound, so the run is refused before it starts:\n" +
        s"$listed\n" +
        "A handler writes to the DB and calls its destination in one body: running it against the " +
        "Live adapter would send for real, or die on an unbound secret and lose the handler's " +
        "writes with it.\nBind a fake per port in TEST scope, where the app's fakes live — " +
        s"${PortsWithoutFakes.fakesFile}:\n" +
        "  object AppPorts:\n" +
        "    val fakes = PortFakes.forApp(AppMain.ports)\n" +
        s"$bindings"

  object PortsWithoutFakes:

    /** Where a generated app keeps its fakes. Named in the refusal because following the hint into
      * the production composition root is exactly the mistake the TEST-scope design removed.
      */
    val fakesFile: String = "test/AppPorts.scala"

    /** The port type as a coder would WRITE it, for a line the message invites them to copy.
      * `portTypeName` is a JVM binary name, so a trait nested in an object arrives as
      * `app.Ports$Notifier`: dropping the package leaves `Ports$Notifier`, which does not parse.
      * `$` is the binary separator for the same nesting Scala source writes with `.`.
      */
    def sourceName(port: RegisteredPort): String =
      port.portTypeName.split('.').last.replace('$', '.')

  final case class UnknownActor(stepIndex: Int, stepDescription: String, scenarioName: String)
      extends SimulatorError:
    def message: String =
      s"${at(stepIndex, stepDescription)}: the step acts as '$scenarioName', but no step bound " +
        "that name to a `marcel.entity.User` — `.register(..., as = \"...\")` or " +
        "`creates = \"...\".as[User]` is what makes a name act."

  final case class InvalidEmail(
      stepIndex: Int,
      stepDescription: String,
      email: String,
      failure: DomainPrimitiveFailure
  ) extends SimulatorError:
    def message: String =
      s"${at(stepIndex, stepDescription)}: '$email' is not a valid email address (${failure.code})."

  final case class RegistrationRejected(
      stepIndex: Int,
      stepDescription: String,
      email: String,
      errors: List[OperationError]
  ) extends SimulatorError:
    def message: String =
      s"${at(stepIndex, stepDescription)}: registering '$email' was rejected with " +
        s"${codesOf(errors)}.\n${detailOf(errors)}"

  final case class UnknownCommand(stepIndex: Int, stepDescription: String, commandName: String)
      extends SimulatorError:
    def message: String =
      s"${at(stepIndex, stepDescription)}: the app declares no command named '$commandName'. " +
        "The name comes from the payload's companion `CommandSpec`, and the app registers the " +
        "handler under that same name, so the handler is missing from the app's command list."

  final case class UnexpectedRejection(
      stepIndex: Int,
      stepDescription: String,
      commandName: String,
      errors: List[OperationError]
  ) extends SimulatorError:
    def message: String =
      s"${at(stepIndex, stepDescription)}: expected '$commandName' to succeed, but it was " +
        s"rejected with ${codesOf(errors)}.\n${detailOf(errors)}" +
        s"If the refusal is the point of this step, declare it: `expecting = " +
        s"RejectedWith(\"${errors.headOption.map(_.code).getOrElse("CODE")}\")`."

  final case class ExpectedRejectionMissing(
      stepIndex: Int,
      stepDescription: String,
      operationName: String,
      expectedErrorCode: String
  ) extends SimulatorError:
    def message: String =
      s"${at(stepIndex, stepDescription)}: expected '$operationName' to be rejected with " +
        s"$expectedErrorCode, but it succeeded."

  final case class RejectionCodeMismatch(
      stepIndex: Int,
      stepDescription: String,
      operationName: String,
      expectedErrorCode: String,
      errors: List[OperationError]
  ) extends SimulatorError:
    def message: String =
      s"${at(stepIndex, stepDescription)}: expected '$operationName' to be rejected with " +
        s"$expectedErrorCode, but it was rejected with ${codesOf(errors)}.\n${detailOf(errors)}"

  /** The [[ExpectedRejectionMissing]] of a step that named no code, so there is none to print. */
  final case class ExpectedAnyRejectionMissing(
      stepIndex: Int,
      stepDescription: String,
      operationName: String
  ) extends SimulatorError:
    def message: String =
      s"${at(stepIndex, stepDescription)}: expected '$operationName' to be rejected, but it " +
        "succeeded. This step says the actor must not do this, and the app allowed it."

  final case class UnknownQuery(stepIndex: Int, stepDescription: String, queryName: String)
      extends SimulatorError:
    def message: String =
      s"${at(stepIndex, stepDescription)}: the app declares no query named '$queryName'. " +
        "The name comes from the args type's companion `QuerySpec`, and the app registers the " +
        "handler under that same name, so the query is missing from `MarcelApp.queries`."

  /** The query answered, but its own result codec could not read the body back. A scenario bug or a
    * drifted result type, never an app decision — the value the name would bind is unusable.
    */
  final case class QueryResultUndecodable(
      stepIndex: Int,
      stepDescription: String,
      queryName: String,
      detail: String
  ) extends SimulatorError:
    def message: String =
      s"${at(stepIndex, stepDescription)}: '$queryName' answered, but $detail"

  final case class UnexpectedQueryRejection(
      stepIndex: Int,
      stepDescription: String,
      queryName: String,
      errors: List[OperationError]
  ) extends SimulatorError:
    def message: String =
      val crashNote =
        if !errors.exists(_.isDefect) then ""
        else "This is a CRASH, not a decision: the app or the framework failed.\n"
      s"${at(stepIndex, stepDescription)}: expected '$queryName' to answer, but it was rejected " +
        s"with ${codesOf(errors)}.\n${detailOf(errors)}$crashNote" +
        "If the refusal is the point of this step, declare it: " +
        s"`.queryExpecting(actor, args, RejectedWith(\"" +
        s"${errors.headOption.map(_.code).getOrElse("CODE")}\"))`.\nOtherwise the refusal came " +
        "from the args validation, the `access` rule or the query body — check the args, whether " +
        "this actor may run the query, and what the body returns on this state."

  final case class LiveQueryDenied(stepIndex: Int, stepDescription: String, queryName: String)
      extends SimulatorError:
    def message: String =
      s"${at(stepIndex, stepDescription)}: the `access` rule of the live query '$queryName' " +
        "denied this actor, so the watch has no result to bind.\n" +
        "Check who the step acts as and what the rule reads on this state."

  final case class LiveQueryFailed(stepIndex: Int, stepDescription: String, queryName: String)
      extends SimulatorError:
    def message: String =
      s"${at(stepIndex, stepDescription)}: the live query '$queryName' produced no result. " +
        "Either its handler threw (the exception text is in the app's own log), the app " +
        "lists no handler under that name in `MarcelApp.liveQueries`, or the handler's args " +
        "type did not decode these args."

  final case class RefusalWithoutReason(
      stepIndex: Int,
      stepDescription: String,
      operationName: String
  ) extends SimulatorError:
    def message: String =
      s"${at(stepIndex, stepDescription)}: '$operationName' was refused, but the refusal " +
        "carried no error code at all, so nothing says whether the app refused this actor.\n" +
        "That is a framework-level failure, not an app decision — the usual cause is a replayed " +
        "`CommandRejected` event whose errors were lost."

  final case class OperationCrashed(
      stepIndex: Int,
      stepDescription: String,
      operationName: String,
      defectCodes: NonEmptyList[DefectCode],
      errors: List[OperationError]
  ) extends SimulatorError:
    def message: String =
      val assertCrash =
        if errors.sizeIs == 1 then
          "Fix the defect — or, if crashing is what this step is about, say so exactly: " +
            s"`RejectedWith(\"${defectCodes.head.wire}\")`.\n"
        else "Fix the defect.\n"
      val codes = defectCodes.toList.map(_.wire).distinct.mkString(", ")
      s"${at(stepIndex, stepDescription)}: '$operationName' did not refuse — it CRASHED on a " +
        s"defect in the app or the framework ($codes).\n" +
        detailOf(errors) + assertCrash +
        "`ExpectedOutcome.Rejected` asks whether the app refused this actor, and a crash answers " +
        "nothing."

  final case class SingleCreationUnsatisfied(
      stepIndex: Int,
      stepDescription: String,
      scenarioName: String,
      entityTypeName: String,
      createdRefs: List[String]
  ) extends SimulatorError:
    def message: String =
      val created =
        if createdRefs.isEmpty then "it created none"
        else s"it created ${createdRefs.size} (${createdRefs.mkString(", ")})"
      val advice =
        if createdRefs.isEmpty then
          s"Either the command does not create a $entityTypeName, or the step that does is a " +
            "later one — move the binding there."
        else
          s"Bind them all under one name with `creates = \"$scenarioName\".asAllOf[...]`, or " +
            "split the command."
      s"${at(stepIndex, stepDescription)}: `creates = \"$scenarioName\".as[...]` claims this " +
        s"step creates exactly one '$entityTypeName' entity, but $created.\n$advice"

  final case class ExpectationFailed(stepIndex: Int, label: String, failureMessage: String)
      extends SimulatorError:
    def message: String =
      s"${at(stepIndex, s""".expect("$label")""")}: the assertion failed.\n  $failureMessage"

  final case class JobsNeverQuiesced(
      stepIndex: Int,
      stepDescription: String,
      firedJobBudget: Int,
      atInstant: String
  ) extends SimulatorError:
    def message: String =
      s"${at(stepIndex, stepDescription)}: the job worker was still finding due work after " +
        s"running $firedJobBudget jobs at $atInstant. A job that reschedules itself as immediately " +
        "due never quiesces."

  /** A job the step ran failed. A handoff to automatic reconciliation and a lookup that will look
    * again are pending, not failures; a lookup that found the call failed is one.
    */
  final case class JobsFailed(
      stepIndex: Int,
      stepDescription: String,
      failures: NonEmptyList[FailedJob]
  ) extends SimulatorError:
    def message: String =
      val detail = failures.toList
        .map(failed =>
          val retry = failed.retryAt.fold(" (no retry scheduled)")(at => s" (retries at $at)")
          s"  ${failed.jobType} ${failed.jobId}: ${failed.error}$retry\n"
        )
        .mkString
      s"${at(stepIndex, stepDescription)}: a job the step fired failed:\n$detail" +
        "A failed job leaves the work undone — a reminder unsent, an effect undelivered — while " +
        "the step itself looks quiescent, so the step is refused instead of reported green. Fix " +
        "the handler, or drive the retry with a later `.advance(...)` step."

  final case class EffectCompletionRejected(
      stepIndex: Int,
      stepDescription: String,
      rejections: NonEmptyList[RejectedEffectCompletion]
  ) extends SimulatorError:
    def message: String =
      val detail = rejections.toList
        .map(rejected =>
          s"  effect ${rejected.trackedEffectId} attempt ${rejected.attemptNumber}: " +
            s"${rejected.reason}\n"
        )
        .mkString
      s"${at(stepIndex, stepDescription)}: an effect delivered, but the events its handler " +
        s"returned on success were refused:\n$detail" +
        "The provider call is kept and the job still reports success, so the rows the handler " +
        "meant to write are simply missing. The usual cause is an `AsyncWriteScope` upstream that " +
        "does not cover what the handler writes — a system principal carries its scope forward and " +
        "intersects it with the handler's."

  /** A `.commandWith`/`.queryWith` closure threw while building its payload — before anything was
    * invoked, so nothing was persisted and nothing was asked. Its own case rather than
    * [[StepRaised]]: the runtime did not raise, the scenario's own closure did, and the two have
    * different fixes.
    */
  final case class PayloadClosureRaised(
      stepIndex: Int,
      stepDescription: String,
      errorClass: String,
      errorMessage: String
  ) extends SimulatorError:
    def message: String =
      s"${at(stepIndex, stepDescription)}: the step's payload closure raised " +
        s"$errorClass: $errorMessage\n" +
        "The closure runs against the world as it reads at that point, so the usual causes are a " +
        "name no step has bound YET (move the step later, or bind it earlier) and a row that no " +
        "longer decodes because it was deleted. Nothing was invoked: the step never reached the app."

  /** A `.capture` read closure threw. Its own case rather than [[PayloadClosureRaised]]: a capture
    * only OBSERVES, so the steps before it already ran and stay persisted — the payload message's
    * "nothing was invoked" would be a lie here.
    */
  final case class CaptureClosureRaised(
      stepIndex: Int,
      stepDescription: String,
      errorClass: String,
      errorMessage: String
  ) extends SimulatorError:
    def message: String =
      s"${at(stepIndex, stepDescription)}: the step's capture closure raised " +
        s"$errorClass: $errorMessage\n" +
        "The closure reads the world as it stands at that point, so the usual causes are a name no " +
        "step has bound YET (move the step later, or bind it earlier) and a row that no longer " +
        "decodes because it was deleted. Nothing was captured, and the run stops here with " +
        "everything the earlier steps persisted."

  final case class StepRaised(
      stepIndex: Int,
      stepDescription: String,
      errorClass: String,
      errorMessage: String
  ) extends SimulatorError:
    def message: String =
      s"${at(stepIndex, stepDescription)}: the runtime raised $errorClass: $errorMessage"

  // --- shared phrasing ------------------------------------------------------

  private def at(stepIndex: Int, stepDescription: String): String =
    s"step $stepIndex ($stepDescription)"

  private def codesOf(errors: List[OperationError]): String =
    if errors.isEmpty then "no error code" else errors.map(_.code).distinct.mkString(", ")

  private def detailOf(errors: List[OperationError]): String =
    if errors.isEmpty then ""
    else errors.map(error => s"  ${error.diagnosticLine}\n").mkString

  private def quoted(names: List[String]): String = names.map(name => s"'$name'").mkString(", ")

  private def namesOrNothing(names: List[String]): String =
    if names.isEmpty then "nothing" else names.mkString(", ")

  private def wasWere(names: List[String]): String = if names.sizeIs == 1 then "was" else "were"

  private def itThem(names: List[String]): String = if names.sizeIs == 1 then "it" else "them"

/** How one step would move the clock backwards, in the terms the step itself is written in: an
  * `.advance` names a duration, an `.advanceTo` names an instant. Two cases rather than one
  * duration, because the gap between two valid instants can exceed what a `FiniteDuration` holds.
  */
enum BackwardsClockStep:
  case ByDuration(stepIndex: Int, by: FiniteDuration)
  case ToInstant(stepIndex: Int, at: Instant, clockStandsAt: Instant)

  def described: String = this match
    case ByDuration(stepIndex, by) => s"step $stepIndex moves the clock by $by"
    case ToInstant(stepIndex, at, clockStandsAt) =>
      s"step $stepIndex moves the clock to $at, which it already passed at $clockStandsAt"

final case class BindingTypeConflict(stepIndex: Int, entityTypeName: String)

final case class FailedJob(
    jobId: String,
    jobType: String,
    error: String,
    retryAt: Option[Instant]
)

final case class RejectedEffectCompletion(
    trackedEffectId: String,
    attemptNumber: Int,
    reason: String
)

final class SimulatorFailure(val error: SimulatorError)
    extends RuntimeException(error.message, error.cause.orNull)
