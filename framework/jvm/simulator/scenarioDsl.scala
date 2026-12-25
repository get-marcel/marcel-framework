package marcel.simulator

import cats.data.NonEmptyList
import cats.effect.IO
import io.circe.{Decoder, Encoder, Json}
import marcel.effects.{FrameworkEffectPorts, MovableClock, PortFakes, PortSubstitution}
import marcel.boot.{AppStartup, AppStartupFailure, MarcelApp, RuntimeOptions}
import marcel.codec.MarcelCodec
import marcel.core.{
  CommandName,
  DefectCode,
  EntityInstance,
  EntityName,
  OperationError,
  QueryName,
  RawDb,
  Ref,
  RefTo
}
import marcel.entity.User
import marcel.read.{LiveQuerySpec, TypedDb}
import marcel.sync.JsonMarkerSubstitution

import java.time.Instant
import scala.annotation.{implicitNotFound, unused}
import scala.concurrent.duration.{Duration, FiniteDuration}
import scala.reflect.ClassTag
import scala.util.NotGiven

/** The typed scenario DSL: names are string-literal singleton types in a phantom environment, so an
  * unbound or wrongly-typed name is a compile error. A scenario is inert data; [[MarcelSimulator]]
  * executes it. The odd-looking type-level shapes here are deliberate — each carries its reason in
  * one line at its definition; read it before simplifying.
  */

// ---------------------------------------------------------------------------
// The type-level record of bound values
// ---------------------------------------------------------------------------

/** The one binding kind: a scenario's values are an intersection of these, so membership is a
  * subtyping question. Covariant in the value so [[FreshName]] can detect any existing binding as
  * `N Bound Any`.
  */
infix sealed trait Bound[Name, +Value]

/** A name the run will give a session to. Only `.register` and a command's
  * `creates = "name".as[User]` bind one, so a `RefTo[User]` that a `.capture` or a `.query` bound
  * is a value and nothing more — it cannot reach `UnknownActor` at run time, because it does not
  * compile. A stronger [[Bound]], so a sub-scenario that acts as a name asks for `Acts[N]` and gets
  * the `ref(...)` and `world.value` reads with it.
  */
sealed trait Acts[Name] extends Bound[Name, RefTo[User]]

@implicitNotFound(
  "Scenario name ${N} is not bound to a value of ${V} here.\n" +
    "Bind it on an earlier step — `creates = ${N}.as[...]`, `.register(..., as = ${N})`, " +
    "`.query(..., as = ${N})` or `.capture(${N})(...)` — or fix the spelling.\n" +
    "Values bound at this point: ${ScenarioValues}"
)
final class BoundTo[ScenarioValues, N <: String, V]

object BoundTo:
  // Anonymous on purpose: a named given adds an "import given" note to every failure message.
  given [ScenarioValues <: (N Bound V), N <: String, V]: BoundTo[ScenarioValues, N, V] = new BoundTo

@implicitNotFound(
  "Scenario name ${N} is already bound in this scenario; pick a different name.\n" +
    "Values bound at this point: ${ScenarioValues}"
)
final class FreshName[ScenarioValues, N <: String]

object FreshName:
  given [ScenarioValues, N <: String](using
      @unused notBoundYet: NotGiven[BoundTo[ScenarioValues, N, Any]]
  ): FreshName[ScenarioValues, N] = new FreshName

/** `C` is carried purely so the message can print the offending bindings — `@implicitNotFound`
  * renders the name type members as `?7.FirstName`, never as `"ana"`.
  */
@implicitNotFound(
  "A name this step binds is already bound in this scenario; pick a different name.\n" +
    "This step binds: ${C}\n" +
    "Values bound at this point: ${ScenarioValues}"
)
final class FreshBindings[ScenarioValues, C, N1 <: String, N2 <: String]

object FreshBindings:
  given [ScenarioValues, C, N1 <: String, N2 <: String](using
      @unused firstIsFresh: FreshName[ScenarioValues, N1],
      @unused secondIsFresh: FreshName[ScenarioValues, N2]
  ): FreshBindings[ScenarioValues, C, N1, N2] = new FreshBindings

/** Freshness alone cannot catch this: neither name is in the record yet while the step that
  * introduces both is being typed.
  */
@implicitNotFound(
  "One step cannot bind the same name twice; pick a different name for each binding.\n" +
    "This step binds: ${C}"
)
final class DistinctBindingNames[C, N1 <: String, N2 <: String]

object DistinctBindingNames:
  given [C, N1 <: String, N2 <: String](using
      @unused notTheSameName: NotGiven[N1 =:= N2]
  ): DistinctBindingNames[C, N1, N2] = new DistinctBindingNames

@implicitNotFound(
  "One step cannot bind two names to the same entity type.\n" +
    "Which of the entities the step creates would go to which name is undecidable.\n" +
    "Bind them all under one name with `creates = \"...\".asAllOf[...]` instead.\n" +
    "This step binds: ${C}"
)
final class DistinctBindingTypes[C, E1, E2]

object DistinctBindingTypes:
  given [C, E1, E2](using
      @unused notTheSameEntity: NotGiven[E1 =:= E2]
  ): DistinctBindingTypes[C, E1, E2] = new DistinctBindingTypes

// ---------------------------------------------------------------------------
// Actors
// ---------------------------------------------------------------------------

sealed trait ScenarioActor
case object Anonymous extends ScenarioActor
final case class ActingAs(scenarioName: String) extends ScenarioActor

/** Deliberately shared by the write side (`.command(actor, ...)`) and the read side
  * (`world.viewedBy(actor)`): "who is doing this" is one concept, so it gets one type class and one
  * failure message. Hence the wording below says "actor", not "caller" or "viewer".
  */
@implicitNotFound(
  "${A} is not an actor in this scenario.\n" +
    "An actor is `Anonymous`, a name from `.register(\"someone@example.com\", as = \"owner\")`, " +
    "or one a command created with `creates = \"someone\".as[User]`.\n" +
    "A `RefTo[User]` that a `.capture` or a `.query(..., as = ...)` bound is a value, not an " +
    "actor: the run has no session for it.\n" +
    "Values bound at this point: ${ScenarioValues}"
)
trait ActorIn[ScenarioValues, A]:
  def actorFor(actor: A): ScenarioActor

object ActorIn:
  given anonymousActor[ScenarioValues]: ActorIn[ScenarioValues, Anonymous.type] = _ => Anonymous
  given registeredUserActor[ScenarioValues <: Acts[N], N <: String & Singleton]
      : ActorIn[ScenarioValues, N] = ActingAs(_)

// ---------------------------------------------------------------------------
// Creation bindings
// ---------------------------------------------------------------------------

enum BindingCardinality:
  case ExactlyOne
  case AllCreated

/** The scenario name stays a plain `String` on purpose: in the typed DSL it IS a string literal
  * singleton type, so wrapping it would put the environment's own type out of reach.
  */
final case class CreatedBinding(
    scenarioName: String,
    entityTypeName: EntityName,
    cardinality: BindingCardinality
)

/** `E` is what the same-type ban compares; `BoundType` (`RefTo[E]` or `List[RefTo[E]]`) is what the
  * name binds to. Separate parameters, not match types: a match type here leaks unreduced into
  * every inferred scenario type.
  */
final case class Creates[N <: String, E, BoundType, ActorMark](recorded: CreatedBinding)

/** A command that creates a `marcel.entity.User` makes that name act, exactly as `.register` does.
  * No counterpart for `asAllOf`: one session is one user, so a list of refs is never an actor.
  */
type ActsIfUser[N, E] = E match
  case User => Acts[N]
  case _ => Any

extension [N <: String & Singleton](scenarioName: N)
  def as[E](using entityName: EntityNameOf[E]): Creates[N, E, RefTo[E], ActsIfUser[N, E]] =
    Creates(CreatedBinding(scenarioName, entityName.value, BindingCardinality.ExactlyOne))

  def asAllOf[E](using entityName: EntityNameOf[E]): Creates[N, E, List[RefTo[E]], Any] =
    Creates(CreatedBinding(scenarioName, entityName.value, BindingCardinality.AllCreated))

/** Deliberately a match type, not a member of [[Binds]]: it reduces before it is printed, so error
  * messages show the concrete values instead of `?1.Bound & ?2.Bound`.
  */
type BoundBy[C] = C match
  case (Creates[n1, e1, b1, a1], Creates[n2, e2, b2, a2]) =>
    (n1 Bound b1) & a1 & (n2 Bound b2) & a2
  case Creates[n, e, b, a] => (n Bound b) & a

/** Deliberately type members, not type parameters: inferred as parameters of `command`, a tuple
  * literal passed as a named argument instantiates the names to their union and every pair is
  * rejected as binding one name twice.
  */
@implicitNotFound(
  "`creates` takes one binding — `\"name\".as[Entity]` or `\"name\".asAllOf[Entity]` — or a tuple " +
    "of two of them.\nFound ${C}."
)
trait Binds[C]:
  type FirstName <: String
  type FirstEntity
  type SecondName <: String
  type SecondEntity
  def recordedBindings(creates: C): List[CreatedBinding]

object Binds:

  type Of[C, N1 <: String, E1, N2 <: String, E2] = Binds[C] {
    type FirstName = N1
    type FirstEntity = E1
    type SecondName = N2
    type SecondEntity = E2
  }

  private final class OneBinding[N <: String & Singleton, E, B, A]
      extends Binds[Creates[N, E, B, A]]:
    type FirstName = N
    type FirstEntity = E
    type SecondName = Nothing
    type SecondEntity = Nothing
    def recordedBindings(creates: Creates[N, E, B, A]): List[CreatedBinding] =
      List(creates.recorded)

  private final class TwoBindings[
      N1 <: String & Singleton,
      E1,
      B1,
      A1,
      N2 <: String & Singleton,
      E2,
      B2,
      A2
  ] extends Binds[(Creates[N1, E1, B1, A1], Creates[N2, E2, B2, A2])]:
    type FirstName = N1
    type FirstEntity = E1
    type SecondName = N2
    type SecondEntity = E2
    def recordedBindings(
        creates: (Creates[N1, E1, B1, A1], Creates[N2, E2, B2, A2])
    ): List[CreatedBinding] =
      List(creates._1.recorded, creates._2.recorded)

  given [N <: String & Singleton, E, B, A]: Binds.Of[Creates[N, E, B, A], N, E, Nothing, Nothing] =
    new OneBinding

  given [N1 <: String & Singleton, E1, B1, A1, N2 <: String & Singleton, E2, B2, A2]: Binds.Of[
    (Creates[N1, E1, B1, A1], Creates[N2, E2, B2, A2]),
    N1,
    E1,
    N2,
    E2
  ] = new TwoBindings

// ---------------------------------------------------------------------------
// References
// ---------------------------------------------------------------------------

/** `RefTo[E]` is an opaque `String`, so a sentinel survives circe encoding and is rewritten to the
  * real ref before invoking. No list counterpart: a payload is built before the entity count is
  * known, so collective bindings are observation-only.
  */
object ScenarioRef:
  val prefix: String = "$scenario-ref:"
  def sentinel(scenarioName: String): String = prefix + scenarioName
  def unapply(raw: String): Option[String] =
    Option.when(raw.startsWith(prefix))(raw.drop(prefix.length))

  private val marker: JsonMarkerSubstitution.Marker =
    JsonMarkerSubstitution.Marker.StringPrefix(prefix)

  /** Rewrites whole-string `"$scenario-ref:<name>"` values, never object keys, to the refs earlier
    * steps minted. Every unresolvable name comes back on the `Left`, in document order.
    */
  def substitute(
      payload: Json,
      refsByScenarioName: Map[String, Ref]
  ): Either[NonEmptyList[String], Json] =
    val (rewritten, unresolvedNames) = JsonMarkerSubstitution.rewrite(
      payload,
      List(marker),
      scenarioName => refsByScenarioName.get(scenarioName).map(ref => Json.fromString(ref.value))
    )
    NonEmptyList.fromList(unresolvedNames.distinct).toLeft(rewritten)

/** Handed to a command payload as a `given` so the free-standing `ref` can see the scenario's
  * compile-time record of bound values.
  */
@implicitNotFound(
  "`ref(...)` only works inside a command payload — the argument of `.command(actor, <here>)`.\n" +
    "Inside a `.commandWith(actor)(world => ...)` closure it is neither available nor needed: " +
    "the world holds the real refs, so write `world.value(\"name\")`."
)
final class Bindings[ScenarioValues]

/** Deliberately two `using` clauses: the first must pin `ScenarioValues` down before the second is
  * attempted, or a failure prints an uninstantiated record.
  */
def ref[N <: String & Singleton, E, ScenarioValues](scenarioName: N)(using
    @unused bindings: Bindings[ScenarioValues]
)(using @unused bound: BoundTo[ScenarioValues, N, RefTo[E]]): RefTo[E] =
  RefTo[E](ScenarioRef.sentinel(scenarioName))

// ---------------------------------------------------------------------------
// Expected command outcomes
// ---------------------------------------------------------------------------

/** What a step demands of the operation it runs — shared by commands and queries. */
enum ExpectedOutcome:
  case Succeeds

  /** Exact: the rejection must consist of exactly ONE error, carrying this code. A `contains` check
    * would keep passing while the command quietly starts failing more rules — and so would
    * collapsing repeats of one code, which is the same regression on two fields at once.
    */
  case RejectedWith(errorCode: String)

  /** Any rejection passes, whatever it said; the codes that came back are recorded in the trace.
    * For the author who must not name the app's error vocabulary — an adversarial or code-blind
    * suite. A coder's test asserts the exact code with [[RejectedWith]].
    */
  case Rejected

/** What a refusal the app produced means for the step that ran it. One rule for commands and
  * queries alike, so the two paths cannot judge a refusal differently.
  */
enum RefusalVerdict:
  case Expected

  case NotExpected

  /** A refusal holding an [[OperationError.Defect]]: the app or framework failed, so it answers no
    * access question.
    */
  case Crashed(defectCodes: NonEmptyList[DefectCode])

  case NoReason

  case WrongCode(expectedErrorCode: String)

object RefusalVerdict:

  /** [[Crashed]] and [[NoReason]] fire only under [[ExpectedOutcome.Rejected]], which names no code
    * and would otherwise read a fallen-over app as a correct denial: a defect code such as
    * `DefectCode.HandlerThrew` is a crash rather than a refusal, so [[ExpectedOutcome.Rejected]]
    * fails on it while `RejectedWith(FrameworkErrors.HandlerThrew)` names it and still passes.
    */
  def of(expecting: ExpectedOutcome, errors: List[OperationError]): RefusalVerdict =
    expecting match
      case ExpectedOutcome.Succeeds => NotExpected
      // Exact, per RejectedWith's contract: exactly one error, carrying the expected code.
      // `.distinct` here would collapse the same code on two fields into a false pass.
      case ExpectedOutcome.RejectedWith(expectedCode) if errors.map(_.code) == List(expectedCode) =>
        Expected
      case ExpectedOutcome.RejectedWith(expectedCode) => WrongCode(expectedCode)
      case ExpectedOutcome.Rejected =>
        NonEmptyList.fromList(errors) match
          // A rejection replayed from a persisted `CommandRejected` event carries whatever the log
          // holds, so an empty list is reachable here.
          case None => NoReason
          case Some(_) =>
            NonEmptyList
              .fromList(errors.collect { case OperationError.Defect(code, _) => code })
              .fold(Expected)(Crashed.apply)

/** The success-side twin of [[RefusalVerdict]], shared by the same two paths. */
enum SuccessVerdict:
  case Expected

  case RefusalMissing(expectedErrorCode: String)

  /** [[RefusalMissing]] with no code to print, because the step named none. */
  case AnyRefusalMissing

object SuccessVerdict:
  def of(expecting: ExpectedOutcome): SuccessVerdict = expecting match
    case ExpectedOutcome.Succeeds => Expected
    case ExpectedOutcome.RejectedWith(expectedCode) => RefusalMissing(expectedCode)
    case ExpectedOutcome.Rejected => AnyRefusalMissing

// ---------------------------------------------------------------------------
// Steps
// ---------------------------------------------------------------------------

/** What one scenario name is bound to for the rest of the run. Every origin lands in the same
  * per-run map, so `world.value` has one implementation.
  */
enum ScenarioValue:
  /** A user row, from `.register` or a command; only a name bound here acts in later steps. */
  case RegisteredUser(userRef: Ref)
  case CreatedRef(entityRef: Ref)
  case CreatedRefs(entityRefs: List[Ref])

  /** Decoded when the query answered, through the result codec its `QuerySpec` names — never
    * re-decoded on a read.
    */
  case Answered(queryName: QueryName, result: Any)
  case Captured(captured: Any)

  /** What `world.value(name)` hands back, at the type the compile-time record says it has. */
  def read: Any = this match
    case RegisteredUser(userRef) => RefTo[User](userRef.value)
    case CreatedRef(entityRef) => RefTo[Any](entityRef.value)
    case CreatedRefs(entityRefs) => entityRefs.map(entityRef => RefTo[Any](entityRef.value))
    case Answered(_, result) => result
    case Captured(captured) => captured

  /** The ref a `ref("name")` sentinel in a later payload becomes. Only a single row has one: a
    * sentinel is one string, so neither a list nor a computed value can become it.
    */
  def substitutableRef: Option[Ref] = this match
    case RegisteredUser(userRef) => Some(userRef)
    case CreatedRef(entityRef) => Some(entityRef)
    case _: CreatedRefs | _: Answered | _: Captured => None

  /** The user this name acts as, when it is one. The write side (`resolveActor`) and the read side
    * (`viewersOf`) ask exactly this, so neither has to know the shape of the other cases.
    */
  def actingUser: Option[RefTo[User]] = this match
    case RegisteredUser(userRef) => Some(RefTo[User](userRef.value))
    case _: CreatedRef | _: CreatedRefs | _: Answered | _: Captured => None

/** Untyped on purpose: the future dynamic layer, whose names exist only at run time, produces
  * exactly this.
  */
final case class WorldView(valuesByScenarioName: Map[String, ScenarioValue]):
  def bound(scenarioName: String): Option[ScenarioValue] = valuesByScenarioName.get(scenarioName)

  /** Throws rather than returning an `Option`: every caller reached here through evidence that the
    * name is bound, so a miss is a simulator or dynamic-layer bug.
    */
  def valueOf(scenarioName: String): Any =
    bound(scenarioName)
      .map(_.read)
      .getOrElse(throw ScenarioObservationFailure(s"scenario name '$scenarioName' was never bound"))

/** What the app's own HTTP read surface served each viewer at one observation point, keyed by the
  * actor the request was authenticated as. Populated by the simulator before an `.expect` runs,
  * because an assertion block is synchronous and a wire read is not.
  */
final case class ViewerReads(rowsByViewer: Map[ScenarioActor, RawDb]):
  def rowsFor(viewer: ScenarioActor): Option[RawDb] = rowsByViewer.get(viewer)

object ViewerReads:
  /** No viewer read anything — what a dynamic-layer or unit-test observation carries. */
  val none: ViewerReads = ViewerReads(Map.empty)

final case class ScenarioPortRegistries(commandPorts: Any, ports: Any, frameworkPorts: Any)

final case class ScenarioObservation(
    world: WorldView,
    projection: TypedDb[Any],
    viewerReads: ViewerReads,
    portRegistries: ScenarioPortRegistries
)

object ScenarioObservation:
  def omniscientOnly(
      world: WorldView,
      projection: TypedDb[Any],
      portRegistries: ScenarioPortRegistries
  ): ScenarioObservation =
    ScenarioObservation(world, projection, ViewerReads.none, portRegistries)

/** Not an `Either`: reaching this means an simulator bug or an entity that no longer decodes. The
  * simulator catches it and reports it against the step's label.
  */
final class ScenarioObservationFailure(message: String) extends RuntimeException(message)

/** Shared by the omniscient [[World]] and the per-viewer [[ViewerWorld]] so a row that stopped
  * decoding reads the same either way.
  */
private[simulator] object ObservedRow:
  def decoded[E](describedAs: String, row: Json)(using codec: MarcelCodec[E]): E =
    codec
      .decodeJson(row)
      .fold(
        failure =>
          throw ScenarioObservationFailure(s"$describedAs did not decode: ${failure.message}"),
        identity
      )

/** Typed facade over [[WorldView]], checked against the same record of bound values as `ref`.
  * Omniscient by design: it reads the raw projection, so no read rule filters it — for "what may
  * THIS actor see", go through [[viewedBy]].
  */
final class World[S, CPorts, EPorts, Fakes <: Tuple, ScenarioValues](
    observation: ScenarioObservation
):

  def view: WorldView = observation.world

  /** The whole projection as the app's own typed Db — the read for rows no scenario name points at.
    * The schema comes from the app the scenario was built with, so no type argument is spelled
    * here. Omniscient like the rest of [[World]]: for what one actor may see, go through
    * [[viewedBy]]. It sits at the writer's log position when the step ran, so
    * `db.<entity>.readHistory(ref)` reads every change committed up to that step.
    */
  def db: TypedDb[S] = observation.projection.as[S]

  def ports: PortsView[CPorts, EPorts, FrameworkEffectPorts, Fakes] =
    new PortsView(observation.portRegistries)

  /** The ONE reader: what `scenarioName` is bound to, at the type the step that bound it gave it —
    * a `RefTo[E]` from `creates`, a `RefTo[User]` from `register`, a query's own result type from
    * `.query(..., as = ...)`, the lambda's type from `.capture(...)`.
    */
  def value[N <: String & Singleton, V](scenarioName: N)(using
      @unused bound: BoundTo[ScenarioValues, N, V]
  ): V = view.valueOf(scenarioName).asInstanceOf[V]

  /** The row the name's ref points at, as it reads NOW — the `db` lookup [[value]] does not do.
    * Compiles only for a name bound to a `RefTo[E]`.
    */
  def entityFor[N <: String & Singleton, E](scenarioName: N)(using
      @unused bound: BoundTo[ScenarioValues, N, RefTo[E]]
  )(using entityName: EntityNameOf[E], codec: MarcelCodec[E]): E =
    decodedRow(entityName.value, boundRef(scenarioName), s"entity bound to '$scenarioName'")

  def entitiesFor[N <: String & Singleton, E](scenarioName: N)(using
      @unused bound: BoundTo[ScenarioValues, N, List[RefTo[E]]]
  )(using entityName: EntityNameOf[E], codec: MarcelCodec[E]): List[E] =
    view
      .valueOf(scenarioName)
      .asInstanceOf[List[RefTo[E]]]
      .map(entityRef => decodedRow(entityName.value, entityRef, s"entity bound to '$scenarioName'"))

  private def boundRef[E](scenarioName: String): RefTo[E] =
    view.valueOf(scenarioName).asInstanceOf[RefTo[E]]

  private def decodedRow[E](entityName: EntityName, entityRef: RefTo[E], describedAs: String)(using
      codec: MarcelCodec[E]
  ): E =
    ObservedRow.decoded(
      describedAs,
      observation.projection.rawDb
        .getOrElse(entityName, Map.empty)
        .get(entityRef.toRef)
        .map(Json.fromFields)
        .getOrElse(Json.Null)
    )

  /** The app as ONE actor reads it, over the app's own HTTP read surface, so the app's declared
    * `ReadPolicy` decided every row that comes back. `Anonymous` is the unauthenticated client —
    * the viewer that catches "this is public and should not be".
    *
    * The actor is spelled exactly as on the write side (`.command(actor, ...)`) and checked by the
    * same [[ActorIn]] evidence, so a name the scenario never registered is a compile error.
    */
  def viewedBy[A <: Singleton](actor: A)(using
      actorIn: ActorIn[ScenarioValues, A]
  ): ViewerWorld[S, ScenarioValues] =
    val viewer = actorIn.actorFor(actor)
    new ViewerWorld[S, ScenarioValues](
      viewer,
      view,
      observation.viewerReads
        .rowsFor(viewer)
        .getOrElse(
          throw ScenarioObservationFailure(
            s"no wire read was taken for ${ViewerWorld.describe(viewer)}"
          )
        )
    )

/** The rows the app's `/__marcel/db` routes serve one viewer, filtered by its `ReadPolicy`. */
final class ViewerWorld[S, ScenarioValues] private[simulator] (
    private val viewer: ScenarioActor,
    private val world: WorldView,
    private val visibleRows: RawDb
):

  /** The rows the app served this viewer, with a `DbBasis.Detached` basis. Framework system
    * entities always read as `Nil` here; read them through `World.db`.
    */
  def db: TypedDb[S] = TypedDb.detached[S](visibleRows)

  /** The row bound to `scenarioName` as this viewer reads it, or `None` when the app hides it.
    *
    * `Option`, unlike the omniscient `World.entityFor`: "the app does not show me this row" is a
    * real state of a filtered read and is usually the assertion itself. A name that was never bound
    * still refuses loudly, because that is a scenario bug, not a verdict.
    */
  def entityFor[N <: String & Singleton, E](scenarioName: N)(using
      @unused bound: BoundTo[ScenarioValues, N, RefTo[E]]
  )(using entityName: EntityNameOf[E], codec: MarcelCodec[E]): Option[E] =
    val entityRef = boundRef[E](scenarioName)
    visibleRow(entityName.value, entityRef)
      .map(row => decodedRow(entityName.value, entityRef, row))

  /** Whether the app shows this viewer the row bound to `scenarioName`. The absence assertion in
    * its most direct form, and it needs no codec.
    */
  def canSee[N <: String & Singleton, E](scenarioName: N)(using
      @unused bound: BoundTo[ScenarioValues, N, RefTo[E]]
  )(using entityName: EntityNameOf[E]): Boolean =
    visibleRow(entityName.value, boundRef[E](scenarioName)).isDefined

  private def boundRef[E](scenarioName: String): RefTo[E] =
    world.valueOf(scenarioName).asInstanceOf[RefTo[E]]

  private def visibleRow[E](entityName: EntityName, entityRef: RefTo[E]): Option[EntityInstance] =
    visibleRows.getOrElse(entityName, Map.empty).get(entityRef.toRef)

  private def decodedRow[E](entityName: EntityName, entityRef: RefTo[E], row: EntityInstance)(using
      codec: MarcelCodec[E]
  ): E =
    ObservedRow.decoded(
      s"row ${entityRef.value} of '${entityName.value}' as served to " +
        ViewerWorld.describe(viewer),
      Json.fromFields(row)
    )

object ViewerWorld:

  def describe(viewer: ScenarioActor): String = viewer match
    case Anonymous => "the anonymous viewer"
    case ActingAs(scenarioName) => s"""the viewer "$scenarioName""""

/** The name a query step binds its answer to, and the decoder that reads the body ONCE, when the
  * query answers, into the result type the query's `QuerySpec` names. A function rather than plain
  * data because the result type cannot cross the step ADT.
  */
final case class ResultBinding(scenarioName: String, decode: Json => Either[String, Any])

object ResultBinding:
  /** Binds the answer as the raw body: what `Scenario.withSteps` and the future dynamic layer,
    * which have no result type to decode into, can still build.
    */
  def raw(scenarioName: String): ResultBinding = ResultBinding(scenarioName, Right(_))

  def of[R](scenarioName: String, queryName: QueryName)(using decoder: Decoder[R]): ResultBinding =
    ResultBinding(
      scenarioName,
      body =>
        decoder
          .decodeJson(body)
          .left
          .map(failure =>
            s"the result '${queryName.value}' answered, bound to '$scenarioName', did not " +
              s"decode: ${failure.message}"
          )
    )

enum ScenarioStep:
  case Command(
      actor: ScenarioActor,
      commandName: CommandName,
      payload: Json,
      expecting: ExpectedOutcome,
      creates: List[CreatedBinding]
  )

  /** An input step carrying a CLOSURE rather than plain data, which a future property-based layer
    * cannot generate or shrink without evaluating it. [[Capture]] is the other one; `Expect` also
    * holds a closure but only OBSERVES, so dropping it changes nothing the run does. `CommandWith`
    * exists because a value the APP computed during the run (a minted code, a stamped instant) has
    * no other way into a later payload.
    *
    * `ScenarioObservation => Json`, not `World[...] => P`: the encoder is applied inside the
    * closure the DSL builds, so the step needs neither `ScenarioValues` nor `P` and the enum stays
    * free of type parameters.
    */
  case CommandWith(
      actor: ScenarioActor,
      commandName: CommandName,
      payload: ScenarioObservation => Json,
      expecting: ExpectedOutcome,
      creates: List[CreatedBinding]
  )

  /** A read-only server query, posted as the actor through the app's own
    * `POST /__marcel/queries/<name>`. `bindsResultTo` is `None` exactly when the step expects a
    * refusal — a refused query answers no result.
    */
  case Query(
      actor: ScenarioActor,
      queryName: QueryName,
      args: Json,
      expecting: ExpectedOutcome,
      bindsResultTo: Option[ResultBinding]
  )

  /** [[Query]] whose args are computed when the step runs — the read-side twin of [[CommandWith]],
    * and a closure rather than plain data for the same reason.
    */
  case QueryWith(
      actor: ScenarioActor,
      queryName: QueryName,
      args: ScenarioObservation => Json,
      expecting: ExpectedOutcome,
      bindsResultTo: Option[ResultBinding]
  )

  /** Reads a live query's current result as the actor, through the app's own
    * `POST /__marcel/db?sync=2` with the query watched. A denied or failed run fails the step.
    */
  case Watch(
      actor: ScenarioActor,
      queryName: QueryName,
      args: Json,
      bindsResultTo: ResultBinding
  )
  case Register(email: String, bindingName: String)

  /** Binds a name to a value READ OFF THE WORLD at this point in the run — the before-state a later
    * assertion compares against. The value is held in memory for the run and never encoded.
    */
  case Capture(bindingName: String, read: ScenarioObservation => Any)
  case Expect(label: String, assertion: ScenarioObservation => Unit)
  case Advance(by: FiniteDuration)

  /** Moves the clock to a named instant rather than by a duration — what a scenario anchored on a
    * business date ("the deadline", "the first of the month") says directly.
    */
  case AdvanceTo(at: Instant)
  case FireDue(creates: List[CreatedBinding])
  case DrainEffects(creates: List[CreatedBinding])
  case WatchExpecting(actor: ScenarioActor, queryName: QueryName, args: Json)

// ---------------------------------------------------------------------------
// Scenario
// ---------------------------------------------------------------------------

/** A scenario and the app it runs against, fixed together by [[Scenario.of]]. None of the five type
  * parameters is ever written by an author; the app's `AuthContext` is absent because no step or
  * assertion mentions it, so [[AppUnderTest]] closes over it instead.
  */
final class Scenario[S, CPorts, EPorts, Fakes <: Tuple, ScenarioValues] private[simulator] (
    private[simulator] val app: AppUnderTest[CPorts, EPorts],
    private[simulator] val portFakes: PortFakes.Aux[EPorts, Fakes],
    val steps: Vector[ScenarioStep],
    val startedAt: Instant
):

  private def add[NextValues](step: ScenarioStep): Scenario[S, CPorts, EPorts, Fakes, NextValues] =
    new Scenario(app, portFakes, steps :+ step, startedAt)

  /** Runs this scenario against its app, raising [[SimulatorFailure]] on any refusal — the form a
    * use-case test writes.
    */
  def run(): IO[Trace] =
    runOutcome().flatMap:
      case Right(trace) => IO.pure(trace)
      case Left(refusal) => IO.raiseError(new SimulatorFailure(refusal))

  /** [[run]] returning the refusal instead of raising it. */
  def runOutcome(): IO[Either[SimulatorError, Trace]] =
    runOutcomeWithJobTickBudget(MarcelSimulator.JobTickBudget)

  private[simulator] def runOutcomeWithJobTickBudget(
      jobTickBudget: Int
  ): IO[Either[SimulatorError, Trace]] =
    app.run(startedAt, steps, portFakes, jobTickBudget)

  /** The future dynamic (property-based) layer's door, and the shape a unit test over the
    * interpreter builds: steps that were never typed against this scenario's environment. Every
    * guarantee the typed surface gives falls back to the simulator's run-time refusals here.
    */
  private[simulator] def withSteps(
      replacement: Vector[ScenarioStep]
  ): Scenario[S, CPorts, EPorts, Fakes, Any] =
    new Scenario(app, portFakes, replacement, startedAt)

  /** The instant the scenario's clock starts at. Omitted, a scenario starts at
    * [[Scenario.DefaultStart]].
    */
  def startingAt(at: Instant): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues] =
    new Scenario(app, portFakes, steps, at)

  /** Replaces the fake bound for port `P` — over the app-level fakes this scenario was built with,
    * and over the framework's own. The `Clock` is the one port this cannot take: the run owns it.
    */
  def withPort[P](using
      portType: ClassTag[P]
  ): Scenario.PortBinder[S, CPorts, EPorts, Fakes, ScenarioValues, P] =
    new Scenario.PortBinder(this, portFakes.withPort[P](using portType))

  /** Registers a user bound to `as`, also in an invite-only app. */
  def register[N <: String & Singleton](email: String, as: N)(using
      @unused fresh: FreshName[ScenarioValues, N]
  ): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues & Acts[N]] =
    add(ScenarioStep.Register(email, as))

  /** The `command` overloads deliberately differ in ARITY (no defaults, and an expected refusal is
    * [[commandExpecting]], not a third argument): arity picks the overload before the payload — a
    * context function, not converted during overload resolution — is typed. The `creates` overload
    * has two `using` clauses on purpose: `binds` must resolve first so the freshness checks see its
    * type members instantiated.
    */
  def command[A <: Singleton, P](actor: A, payload: Bindings[ScenarioValues] ?=> P)(using
      actorIn: ActorIn[ScenarioValues, A],
      encoder: Encoder[P],
      commandName: CommandNameOf[P]
  ): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues] =
    add(commandStep(actor, payload, ExpectedOutcome.Succeeds, Nil))

  def command[A <: Singleton, P, C](
      actor: A,
      payload: Bindings[ScenarioValues] ?=> P,
      creates: C
  )(using
      actorIn: ActorIn[ScenarioValues, A],
      encoder: Encoder[P],
      commandName: CommandNameOf[P],
      binds: Binds[C]
  )(using
      @unused fresh: FreshBindings[ScenarioValues, C, binds.FirstName, binds.SecondName],
      @unused distinctNames: DistinctBindingNames[C, binds.FirstName, binds.SecondName],
      @unused distinctTypes: DistinctBindingTypes[C, binds.FirstEntity, binds.SecondEntity]
  ): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues & BoundBy[C]] =
    add(commandStep(actor, payload, ExpectedOutcome.Succeeds, binds.recordedBindings(creates)))

  /** A command whose refusal is the point. It binds nothing, and cannot: a refused command persists
    * no events.
    */
  def commandExpecting[A <: Singleton, P](
      actor: A,
      payload: Bindings[ScenarioValues] ?=> P,
      expecting: ExpectedOutcome
  )(using
      actorIn: ActorIn[ScenarioValues, A],
      encoder: Encoder[P],
      commandName: CommandNameOf[P]
  ): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues] =
    add(commandStep(actor, payload, expecting, Nil))

  private def commandStep[A, P](
      actor: A,
      payload: Bindings[ScenarioValues] ?=> P,
      expecting: ExpectedOutcome,
      creates: List[CreatedBinding]
  )(using
      actorIn: ActorIn[ScenarioValues, A],
      encoder: Encoder[P],
      commandName: CommandNameOf[P]
  ): ScenarioStep =
    val resolvedPayload = payload(using new Bindings[ScenarioValues])
    ScenarioStep.Command(
      actorIn.actorFor(actor),
      commandName.value,
      encoder(resolvedPayload),
      expecting,
      creates
    )

  /** A command whose payload the closure builds WHEN THE STEP RUNS — the only way a value the app
    * itself produced reaches a later command. Everywhere else use plain [[command]] with
    * `ref(...)`, which is neither available nor needed here: the world holds the real refs.
    *
    * {{{
    * .command("cliente", ReserveBookingCommand(ref("slot")), creates = "booking".as[Booking])
    * .commandWith("cliente")(world =>
    *   CancelBookingCommand(world.value("booking"), world.entityFor("booking").confirmationCode)
    * )
    * }}}
    */
  def commandWith[A <: Singleton, P](
      actor: A
  )(payload: World[S, CPorts, EPorts, Fakes, ScenarioValues] => P)(using
      actorIn: ActorIn[ScenarioValues, A],
      encoder: Encoder[P],
      commandName: CommandNameOf[P]
  ): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues] =
    add(commandWithStep(actor, payload, ExpectedOutcome.Succeeds, Nil))

  /** [[commandWith]] binding what the command creates, through the same evidence as `.command`. */
  def commandWith[A <: Singleton, P, C](actor: A, creates: C)(
      payload: World[S, CPorts, EPorts, Fakes, ScenarioValues] => P
  )(using
      actorIn: ActorIn[ScenarioValues, A],
      encoder: Encoder[P],
      commandName: CommandNameOf[P],
      binds: Binds[C]
  )(using
      @unused fresh: FreshBindings[ScenarioValues, C, binds.FirstName, binds.SecondName],
      @unused distinctNames: DistinctBindingNames[C, binds.FirstName, binds.SecondName],
      @unused distinctTypes: DistinctBindingTypes[C, binds.FirstEntity, binds.SecondEntity]
  ): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues & BoundBy[C]] =
    add(commandWithStep(actor, payload, ExpectedOutcome.Succeeds, binds.recordedBindings(creates)))

  /** [[commandWith]] whose refusal is the point — the run-time-payload twin of
    * [[commandExpecting]], and what asserts that the WRONG app-computed value is refused (a
    * mistyped confirmation code, a stale version). It binds nothing, and cannot: a refused command
    * persists no events.
    */
  def commandWithExpecting[A <: Singleton, P](actor: A, expecting: ExpectedOutcome)(
      payload: World[S, CPorts, EPorts, Fakes, ScenarioValues] => P
  )(using
      actorIn: ActorIn[ScenarioValues, A],
      encoder: Encoder[P],
      commandName: CommandNameOf[P]
  ): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues] =
    add(commandWithStep(actor, payload, expecting, Nil))

  private def commandWithStep[A, P](
      actor: A,
      payload: World[S, CPorts, EPorts, Fakes, ScenarioValues] => P,
      expecting: ExpectedOutcome,
      creates: List[CreatedBinding]
  )(using
      actorIn: ActorIn[ScenarioValues, A],
      encoder: Encoder[P],
      commandName: CommandNameOf[P]
  ): ScenarioStep =
    ScenarioStep.CommandWith(
      actorIn.actorFor(actor),
      commandName.value,
      // The encoder is summoned here, at build time, and applied there, at execution time: what the
      // step carries is the composition, so the typed payload never has to cross the ADT.
      // Omniscient-only: a payload closure reads persisted state; `viewedBy` inside one refuses at
      // run time, naming the viewer it has no wire read for.
      observation =>
        encoder(payload(new World[S, CPorts, EPorts, Fakes, ScenarioValues](observation))),
      expecting,
      creates
    )

  // --- queries --------------------------------------------------------------

  /** Runs a read-only server query as `actor`, expects it to answer, and binds the decoded result
    * to `as` — read back with `world.value(as)`. The wire name and the result type come from the
    * args type's companion `QuerySpec`, and `ref(...)` works in the args as in a `.command`
    * payload.
    *
    * It goes over the app's own `POST /__marcel/queries/<name>` with the actor's session, so the
    * query's access rule runs for real and any refusal fails this step ([[queryExpecting]] is the
    * step for one you mean).
    */
  def query[A <: Singleton, Args, N <: String & Singleton](
      actor: A,
      args: Bindings[ScenarioValues] ?=> Args,
      as: N
  )(using
      actorIn: ActorIn[ScenarioValues, A],
      encoder: Encoder[Args],
      querySpec: QuerySpecOf[Args]
  )(using
      @unused fresh: FreshName[ScenarioValues, N],
      resultDecoder: Decoder[querySpec.Result]
  ): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues & (N Bound querySpec.Result)] =
    add(
      queryStep(
        actor,
        args,
        ExpectedOutcome.Succeeds,
        Some(ResultBinding.of[querySpec.Result](as, querySpec.name))
      )
    )

  /** A query whose refusal is the point — the read-side twin of [[commandExpecting]], and what
    * proves a query's access rule denies who it should. It binds nothing.
    */
  def queryExpecting[A <: Singleton, Args](
      actor: A,
      args: Bindings[ScenarioValues] ?=> Args,
      expecting: ExpectedOutcome
  )(using
      actorIn: ActorIn[ScenarioValues, A],
      encoder: Encoder[Args],
      querySpec: QuerySpecOf[Args]
  ): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues] =
    add(queryStep(actor, args, expecting, None))

  private def queryStep[A, Args](
      actor: A,
      args: Bindings[ScenarioValues] ?=> Args,
      expecting: ExpectedOutcome,
      bindsResultTo: Option[ResultBinding]
  )(using
      actorIn: ActorIn[ScenarioValues, A],
      encoder: Encoder[Args],
      querySpec: QuerySpecOf[Args]
  ): ScenarioStep =
    val resolvedArgs = args(using new Bindings[ScenarioValues])
    ScenarioStep.Query(
      actorIn.actorFor(actor),
      querySpec.name,
      encoder(resolvedArgs),
      expecting,
      bindsResultTo
    )

  /** [[query]] whose args are computed when the step runs — the read-side twin of [[commandWith]],
    * and the only way a query can carry a value the app itself minted. Same cost: the args are a
    * closure, not data, so use plain [[query]] and `ref(...)` wherever they suffice.
    */
  def queryWith[A <: Singleton, Args, N <: String & Singleton](actor: A, as: N)(
      args: World[S, CPorts, EPorts, Fakes, ScenarioValues] => Args
  )(using
      actorIn: ActorIn[ScenarioValues, A],
      encoder: Encoder[Args],
      querySpec: QuerySpecOf[Args]
  )(using
      @unused fresh: FreshName[ScenarioValues, N],
      resultDecoder: Decoder[querySpec.Result]
  ): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues & (N Bound querySpec.Result)] =
    add(
      queryWithStep(
        actor,
        args,
        ExpectedOutcome.Succeeds,
        Some(ResultBinding.of[querySpec.Result](as, querySpec.name))
      )
    )

  /** [[queryWith]] whose refusal is the point: what asserts that the wrong app-computed value — a
    * mistyped code, another customer's token — is refused. It binds nothing.
    */
  def queryWithExpecting[A <: Singleton, Args](actor: A, expecting: ExpectedOutcome)(
      args: World[S, CPorts, EPorts, Fakes, ScenarioValues] => Args
  )(using
      actorIn: ActorIn[ScenarioValues, A],
      encoder: Encoder[Args],
      querySpec: QuerySpecOf[Args]
  ): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues] =
    add(queryWithStep(actor, args, expecting, None))

  private def queryWithStep[A, Args](
      actor: A,
      args: World[S, CPorts, EPorts, Fakes, ScenarioValues] => Args,
      expecting: ExpectedOutcome,
      bindsResultTo: Option[ResultBinding]
  )(using
      actorIn: ActorIn[ScenarioValues, A],
      encoder: Encoder[Args],
      querySpec: QuerySpecOf[Args]
  ): ScenarioStep =
    ScenarioStep.QueryWith(
      actorIn.actorFor(actor),
      querySpec.name,
      // Summoned here, applied there, so the typed args never cross the ADT — as `.commandWith`.
      observation =>
        encoder(args(new World[S, CPorts, EPorts, Fakes, ScenarioValues](observation))),
      expecting,
      bindsResultTo
    )

  /** Reads the current result of a live query as `actor` and binds it to `as`, read back with
    * `world.value(as)`; `ref(...)` works in the args as in a `.command` payload. The result is read
    * once, so a later command does not update it, and a denied or failed run fails the step.
    */
  def watch[A <: Singleton, Args, R, N <: String & Singleton](
      actor: A,
      spec: LiveQuerySpec[?, ?, Args, ?, R],
      args: Bindings[ScenarioValues] ?=> Args,
      as: N
  )(using
      actorIn: ActorIn[ScenarioValues, A],
      @unused fresh: FreshName[ScenarioValues, N]
  ): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues & (N Bound R)] =
    add(
      ScenarioStep.Watch(
        actorIn.actorFor(actor),
        spec.name,
        spec.argsEncoder(args(using new Bindings[ScenarioValues])),
        ResultBinding.of[R](as, spec.name)(using spec.resultDecoder)
      )
    )

  /** Checks that the app denies `actor` access to the live query at this step. A result or a
    * handler error fails the step. The trace records the denial without an error code.
    */
  def watchExpecting[A <: Singleton, Args](
      actor: A,
      spec: LiveQuerySpec[?, ?, Args, ?, ?],
      args: Bindings[ScenarioValues] ?=> Args,
      @unused expecting: ExpectedOutcome.Rejected.type
  )(using
      actorIn: ActorIn[ScenarioValues, A]
  ): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues] =
    add(
      ScenarioStep.WatchExpecting(
        actorIn.actorFor(actor),
        spec.name,
        spec.argsEncoder(args(using new Bindings[ScenarioValues]))
      )
    )

  def expect(label: String)(
      assertion: World[S, CPorts, EPorts, Fakes, ScenarioValues] => Unit
  ): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues] =
    add(
      ScenarioStep.Expect(
        label,
        observation => assertion(new World[S, CPorts, EPorts, Fakes, ScenarioValues](observation))
      )
    )

  /** Binds `name` to a value read off the world AT THIS POINT — the before-state a later `.expect`
    * compares against. Nothing about the value is encoded, so it can be anything the world
    * produces, and it never makes `name` an actor.
    *
    * {{{
    * .capture("before")(world => world.db.appointments.all.size)
    * .command("owner", CancelAppointmentCommand(ref("appt")))
    * .expect("cancelling removed exactly one")(world =>
    *   assertEquals(world.db.appointments.all.size, world.value("before") - 1)
    * )
    * }}}
    */
  def capture[N <: String & Singleton, V](name: N)(
      read: World[S, CPorts, EPorts, Fakes, ScenarioValues] => V
  )(using
      @unused fresh: FreshName[ScenarioValues, N]
  ): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues & (N Bound V)] =
    add(
      ScenarioStep.Capture(
        name,
        observation => read(new World[S, CPorts, EPorts, Fakes, ScenarioValues](observation))
      )
    )

  def advance(by: FiniteDuration): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues] =
    add(ScenarioStep.Advance(by))

  /** Moves the clock TO `at`. Refused before the run boots when `at` is earlier than where the
    * scenario's clock already stands ([[SimulatorError.AdvanceIntoPast]]) — the same refusal a
    * negative [[advance]] gets, for the same reason: nothing the app persisted can un-happen.
    */
  def advanceTo(at: Instant): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues] =
    add(ScenarioStep.AdvanceTo(at))

  def fireDue(): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues] = add(ScenarioStep.FireDue(Nil))

  def fireDue[C](creates: C)(using
      binds: Binds[C]
  )(using
      @unused fresh: FreshBindings[ScenarioValues, C, binds.FirstName, binds.SecondName],
      @unused distinctNames: DistinctBindingNames[C, binds.FirstName, binds.SecondName],
      @unused distinctTypes: DistinctBindingTypes[C, binds.FirstEntity, binds.SecondEntity]
  ): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues & BoundBy[C]] =
    add(ScenarioStep.FireDue(binds.recordedBindings(creates)))

  /** Runs only the pending effect-execution jobs: [[fireDue]] answers "time passed, what fired?",
    * `drainEffects` answers "did the effects this scenario already requested deliver?".
    */
  def drainEffects(): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues] = add(
    ScenarioStep.DrainEffects(Nil)
  )

  def drainEffects[C](creates: C)(using
      binds: Binds[C]
  )(using
      @unused fresh: FreshBindings[ScenarioValues, C, binds.FirstName, binds.SecondName],
      @unused distinctNames: DistinctBindingNames[C, binds.FirstName, binds.SecondName],
      @unused distinctTypes: DistinctBindingTypes[C, binds.FirstEntity, binds.SecondEntity]
  ): Scenario[S, CPorts, EPorts, Fakes, ScenarioValues & BoundBy[C]] =
    add(ScenarioStep.DrainEffects(binds.recordedBindings(creates)))

  def pipe[B](applySubScenario: Scenario[S, CPorts, EPorts, Fakes, ScenarioValues] => B): B =
    applySubScenario(this)

object Scenario:

  /** Where a scenario's clock starts when it does not say. A fixed instant, never "now": two runs
    * of one scenario must produce the same log.
    */
  val DefaultStart: Instant = Instant.parse("2026-01-01T09:00:00Z")

  /** Binds a scenario to the app it will run against and to the TEST-scope fakes that stand in for
    * its ports. A dependent method, so `fakes.Fakes` — the `(port, fake)` record the unannotated
    * value's inferred type carries — reaches `world.ports` without anyone spelling it.
    */
  def of[S, AuthContext, CPorts, EPorts](
      app: => MarcelApp[S, AuthContext, CPorts, EPorts, ?],
      fakes: PortFakes[EPorts]
  )(using
      portSubstitution: PortSubstitution[EPorts]
  ): Scenario[S, CPorts, EPorts, fakes.Fakes, Any] =
    fromStartup[S, AuthContext, CPorts, EPorts, fakes.Fakes](
      () => AppStartup.options(app),
      fakes,
      portSubstitution
    )

  private def fromStartup[S, AuthContext, CPorts, EPorts, Fakes <: Tuple](
      startApp: () => Either[AppStartupFailure, RuntimeOptions[AuthContext, CPorts, EPorts]],
      fakes: PortFakes.Aux[EPorts, Fakes],
      portSubstitution: PortSubstitution[EPorts]
  ): Scenario[S, CPorts, EPorts, Fakes, Any] =
    new Scenario(
      AppUnderTest.of(startApp, portSubstitution),
      fakes,
      Vector.empty,
      DefaultStart
    )

  /** [[of]] for a `RuntimeOptions` built by hand rather than by a `MarcelApp` — framework fixtures
    * and the dynamic layer. The schema is spelled here because `RuntimeOptions` does not carry it:
    * its `entities` is a `List[EntityDef[?]]`, so the type `world.db` reads through has to come
    * from somewhere, and for a real app that somewhere is `MarcelApp`'s first type parameter.
    */
  def ofOptions[S]: OptionsBinder[S] = new OptionsBinder[S]

  final class OptionsBinder[S] private[simulator] ():

    def apply[AuthContext, CPorts, EPorts](
        appOptions: RuntimeOptions[AuthContext, CPorts, EPorts]
    )(using PortSubstitution[EPorts]): Scenario[S, CPorts, EPorts, PortFakes.FrameworkFakes, Any] =
      apply(appOptions, PortFakes.frameworkOnly[EPorts])

    def apply[AuthContext, CPorts, EPorts, Fakes <: Tuple](
        appOptions: RuntimeOptions[AuthContext, CPorts, EPorts],
        fakes: PortFakes.Aux[EPorts, Fakes]
    )(using portSubstitution: PortSubstitution[EPorts]): Scenario[S, CPorts, EPorts, Fakes, Any] =
      fromStartup[S, AuthContext, CPorts, EPorts, Fakes](
        () => Right(appOptions),
        fakes,
        portSubstitution
      )

  /** Second half of `withPort[P](fake)` — see [[PortFakes.Binder]] for why it is two steps. */
  final class PortBinder[S, CPorts, EPorts, Fakes <: Tuple, ScenarioValues, P] private[simulator] (
      private val scenario: Scenario[S, CPorts, EPorts, Fakes, ScenarioValues],
      private val binder: PortFakes.Binder[EPorts, Fakes, P]
  ):
    def apply[F <: P](fake: => F): Scenario[S, CPorts, EPorts, (P, F) *: Fakes, ScenarioValues] =
      new Scenario(scenario.app, binder(fake), scenario.steps, scenario.startedAt)

/** The app a scenario runs against, with its `AuthContext` closed over. */
final class AppUnderTest[CPorts, EPorts] private[simulator] (
    private[simulator] val run: (
        Instant,
        Vector[ScenarioStep],
        PortFakes[EPorts],
        Int
    ) => IO[Either[SimulatorError, Trace]]
)

object AppUnderTest:
  private[simulator] def of[AuthContext, CPorts, EPorts](
      startApp: () => Either[AppStartupFailure, RuntimeOptions[AuthContext, CPorts, EPorts]],
      portSubstitution: PortSubstitution[EPorts]
  ): AppUnderTest[CPorts, EPorts] =
    new AppUnderTest((startedAt, steps, portFakes, jobTickBudget) =>
      IO(startApp()).flatMap {
        case Left(startupFailure) => IO.pure(Left(SimulatorError.AppFailedToStart(startupFailure)))
        case Right(appOptions) =>
          MarcelSimulator.boot(
            startedAt,
            steps,
            appOptions,
            portFakes,
            jobTickBudget,
            portSubstitution
          )
      }
    )

// ---------------------------------------------------------------------------
// Construction-time validation
// ---------------------------------------------------------------------------

/** Run before executing a scenario: `FreshName` cannot see through `pipe` (the sub-scenario's
  * `ScenarioValues` is abstract, so `NotGiven` succeeds), and nothing types an `.expect` label —
  * only a pass over the finished step list catches either.
  */
object ScenarioValidation:

  /** Entity bindings only: a query step binds a result, never an entity. */
  private def creationBindings(step: ScenarioStep): List[CreatedBinding] = step match
    case ScenarioStep.Command(_, _, _, _, creates) => creates
    case ScenarioStep.CommandWith(_, _, _, _, creates) => creates
    case ScenarioStep.FireDue(creates) => creates
    case ScenarioStep.DrainEffects(creates) => creates
    case _: ScenarioStep.Register | _: ScenarioStep.Expect | _: ScenarioStep.Advance |
        _: ScenarioStep.AdvanceTo | _: ScenarioStep.Query | _: ScenarioStep.QueryWith |
        _: ScenarioStep.Watch | _: ScenarioStep.WatchExpecting | _: ScenarioStep.Capture =>
      Nil

  /** Every name any step binds: one namespace across created refs, query results and captures. */
  def bindingNames(steps: Vector[ScenarioStep]): Vector[String] =
    steps.flatMap:
      case ScenarioStep.Register(_, bindingName) => Vector(bindingName)
      case ScenarioStep.Capture(bindingName, _) => Vector(bindingName)
      case ScenarioStep.Query(_, _, _, _, bindsResultTo) =>
        bindsResultTo.map(_.scenarioName).toVector
      case ScenarioStep.QueryWith(_, _, _, _, bindsResultTo) =>
        bindsResultTo.map(_.scenarioName).toVector
      case ScenarioStep.Watch(_, _, _, bindsResultTo) => Vector(bindsResultTo.scenarioName)
      case step => creationBindings(step).map(_.scenarioName)

  def duplicateBindingNames(steps: Vector[ScenarioStep]): List[String] =
    repeated(bindingNames(steps))

  def expectLabels(steps: Vector[ScenarioStep]): Vector[String] =
    steps.collect { case expect: ScenarioStep.Expect => expect.label }

  def duplicateExpectLabels(steps: Vector[ScenarioStep]): List[String] =
    repeated(expectLabels(steps))

  /** Non-empty means the scenario would move the clock backwards, whether by a negative `advance`
    * or by an `advanceTo` an instant the clock has already passed. Both are the same mistake and
    * land in the same list, each reported the way its own step is written. Neither is catchable at
    * compile time: a duration's sign and an instant's order are run-time values.
    *
    * Instants are compared, never subtracted: two valid instants can lie further apart than a
    * `FiniteDuration` holds, and converting would throw where the answer is simply "forward". The
    * cursor moves through `MovableClock.after`, the arithmetic the run's own clock uses, so this
    * pass cannot disagree with where the run lands.
    */
  def backwardsClockSteps(
      steps: Vector[ScenarioStep],
      startedAt: Instant
  ): List[BackwardsClockStep] =
    val (backwards, _) = steps.iterator.zipWithIndex
      .foldLeft((List.empty[BackwardsClockStep], startedAt)):
        case ((reported, cursor), (ScenarioStep.Advance(by), stepIndex)) =>
          val refusal =
            Option.when(by < Duration.Zero)(BackwardsClockStep.ByDuration(stepIndex, by))
          val moved = if by < Duration.Zero then cursor else MovableClock.after(cursor, by)
          (reported ++ refusal, moved)
        case ((reported, cursor), (ScenarioStep.AdvanceTo(at), stepIndex)) =>
          val refusal =
            Option.when(at.isBefore(cursor))(BackwardsClockStep.ToInstant(stepIndex, at, cursor))
          (reported ++ refusal, if at.isBefore(cursor) then cursor else at)
        case (carried, _) => carried
    backwards

  /** The run-time twin of [[DistinctBindingTypes]], re-checked here because `Scenario.withSteps`
    * bypasses the typed surface entirely.
    */
  def conflictingBindingTypes(steps: Vector[ScenarioStep]): List[BindingTypeConflict] =
    steps.iterator.zipWithIndex.flatMap { (step, stepIndex) =>
      creationBindings(step)
        .groupBy(_.entityTypeName)
        .collect {
          case (entityTypeName, bindingsOfType) if bindingsOfType.sizeIs > 1 =>
            BindingTypeConflict(stepIndex, entityTypeName.value)
        }
        .toList
        .sortBy(_.entityTypeName)
    }.toList

  private def repeated(values: Vector[String]): List[String] =
    values.distinct.filter(value => values.count(_ == value) > 1).toList
