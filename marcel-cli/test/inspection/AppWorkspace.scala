package marcel.cli.inspection

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import marcel.cli.compile.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import marcel.cli.workspace.*

/** Keep stub FQNs and filenames aligned with TASTy extraction. */
private[cli] object AppWorkspace:

  /** Use test.sh's heap; suites share one Bloop daemon. */
  val bloopHeapOpt: String =
    s"--bloop-java-opt=-Xmx${sys.env.getOrElse("MARCEL_BLOOP_HEAP", "18g")}"

  val accessStub: String =
    """package marcel

package core {
trait Entity[A]
final case class EntityDef[A](name: String)
}

package entity {
trait MarcelEntityCompanion[E]
}

package policy {
final case class PermissionScope private[marcel] (value: String)
trait MarcelScope

final class AccessRule[-S, -AuthContext, -Target, +P]:
  def and[S1 <: S, A1 <: AuthContext, T1 <: Target](
      other: AccessRule[S1, A1, T1, Any]
  ): AccessRule[S1, A1, T1, P] = new AccessRule[S1, A1, T1, P]
  def or[S1 <: S, A1 <: AuthContext, T1 <: Target, P2](
      other: AccessRule[S1, A1, T1, P2]
  ): AccessRule[S1, A1, T1, P | P2] = new AccessRule[S1, A1, T1, P | P2]

object AccessRule:
  def public[S, Target]: AccessRule[S, Any, Target, Unit] = new AccessRule
  def authenticated[S, Target]: AccessRule[S, Any, Target, String] = new AccessRule
  def when[S, AuthContext, Target](
      predicate: Target => Boolean
  ): AccessRule[S, AuthContext, Target, Unit] = new AccessRule
  def requireScope[S, Target](scope: PermissionScope): AccessRule[S, Any, Target, String] =
    new AccessRule
  def requireScope[S, Target](scope: MarcelScope): AccessRule[S, Any, Target, String] =
    new AccessRule
  def requireAnyScope[S, Target](scopes: MarcelScope*): AccessRule[S, Any, Target, String] =
    new AccessRule
  def requireAllScopes[S, Target](scopes: MarcelScope*): AccessRule[S, Any, Target, String] =
    new AccessRule
}
"""

  /** Match workflow overloads and defaults for TASTy inspection. */
  val workflowStub: String =
    """package marcel

package policy {
import scala.deriving.Mirror

final case class AccessCtx[S, AuthContext](actor: Option[String])
}

package rules {
import scala.deriving.Mirror
import marcel.policy.*

final case class WorkflowTransition[E, Status](
    name: String,
    from: List[Status],
    to: Status,
    access: AccessRule[Any, Any, E, Any],
    guard: (E, AccessCtx[Any, Any]) => Boolean
)

def transition[E, Status](
    name: String,
    from: Status,
    to: Status,
    access: AccessRule[Any, Any, E, Any] = AccessRule.authenticated[Any, E],
    guard: (E, AccessCtx[Any, Any]) => Boolean = Transitions.noGuard[E]
): WorkflowTransition[E, Status] =
  WorkflowTransition(name, List(from), to, access, guard)

def transition[E, Status](
    name: String,
    from: List[Status],
    to: Status
): WorkflowTransition[E, Status] =
  WorkflowTransition(name, from, to, AccessRule.authenticated[Any, E], Transitions.noGuard[E])

def transition[E, Status](
    name: String,
    from: List[Status],
    to: Status,
    access: AccessRule[Any, Any, E, Any],
    guard: (E, AccessCtx[Any, Any]) => Boolean
): WorkflowTransition[E, Status] =
  WorkflowTransition(name, from, to, access, guard)

final class Transitions[E, Status](
    val fieldName: String,
    val read: E => Status,
    val initial: Status,
    val transitions: List[WorkflowTransition[E, Status]],
    val terminal: Set[Status],
    val deletableFrom: Option[Set[Status]],
    val allStates: List[Status]
)

object Transitions:
  def noGuard[E]: (E, AccessCtx[Any, Any]) => Boolean = (_, _) => true

  inline def apply[E, Status <: scala.reflect.Enum](inline field: E => Status)(
      initial: Status,
      transitions: WorkflowTransition[E, Status]*
  )(
      terminal: Set[Status] = Set.empty,
      deletableFrom: Option[Set[Status]] = None
  )(using m: Mirror.SumOf[Status]): Transitions[E, Status] =
    new Transitions("status", field, initial, transitions.toList, terminal, deletableFrom, Nil)
}
"""

  /** Preserve typestate and ordinary-call TASTy shape. */
  val temporalStub: String =
    """package marcel

package entity {
import java.time.Instant
import scala.concurrent.duration.FiniteDuration
import marcel.core.*

trait MarcelEntity[E]:
  def entityDef: EntityDef[E]
}

package core {
import java.time.Instant
import scala.concurrent.duration.FiniteDuration

final case class EventDraft(name: String)
}

package async {
import java.time.Instant
import scala.concurrent.duration.FiniteDuration

final case class AsyncWriteScope(value: Int)

object AsyncWriteScope:
  val none: AsyncWriteScope = AsyncWriteScope(0)
}

package values {
import java.time.Instant
import scala.concurrent.duration.FiniteDuration

final case class DateTimeInterval(start: Instant, end: Instant)
}

package rules {
import java.time.Instant
import scala.concurrent.duration.FiniteDuration
import marcel.async.*
import marcel.core.*
import marcel.entity.*

trait TemporalField[T]:
  def toInstant(value: T): Option[Instant]

object TemporalField:
  given TemporalField[Instant] with
    def toInstant(value: Instant): Option[Instant] = Some(value)
  given TemporalField[Option[Instant]] with
    def toInstant(value: Option[Instant]): Option[Instant] = value

final case class TemporalStep[E](offsetMs: Long, drafts: E => List[EventDraft])

object Step:
  def before[E](d: FiniteDuration)(drafts: E => List[EventDraft]): TemporalStep[E] =
    TemporalStep(-d.toMillis, drafts)
  def atDeadline[E](drafts: E => List[EventDraft]): TemporalStep[E] =
    TemporalStep(0L, drafts)
  def after[E](d: FiniteDuration)(drafts: E => List[EventDraft]): TemporalStep[E] =
    TemporalStep(d.toMillis, drafts)

final class TemporalRule[E] private[marcel] (val key: String)

object TemporalRule:
  def at[E](using m: MarcelEntity[E]): AtBuilder[E] = new AtBuilder[E](m)

final class AtBuilder[E] private[marcel] (m: MarcelEntity[E]):
  def apply[T](field: E => T, key: String)(using tf: TemporalField[T]): TemporalRuleBuilder[E] =
    new TemporalRuleBuilder[E](key)

enum AlreadyPast:
  case Skip, FireNow

final class TemporalRuleBuilder[E] private[marcel] (key: String):
  def minus(d: FiniteDuration): TemporalRuleBuilder[E] = this
  def plus(d: FiniteDuration): TemporalRuleBuilder[E] = this
  def onlyWhile(p: E => Boolean): TemporalRuleBuilder[E] = this
  def withSystemWriteScope(scope: AsyncWriteScope): TemporalRuleBuilder[E] = this
  // The ONE deliberate divergence from the framework in this file: a hop the real
  // `TemporalRuleBuilder` does NOT have, so the "unsupported external temporal builder call" path
  // stays covered by a fixture. Every other hop must exist in the framework —
  // `FrameworkTypesConformanceSuite` asserts the allowlist and the real builder agree exactly, so
  // a hop that lives only here can never be mistaken for one the contract should learn.
  def withUnknownHop(d: FiniteDuration): TemporalRuleBuilder[E] = this
  def ifAlreadyPast(policy: AlreadyPast): TemporalRuleTerminal[E] =
    new TemporalRuleTerminal[E](key)

final class TemporalRuleTerminal[E] private[marcel] (key: String):
  def emit(drafts: E => List[EventDraft]): TemporalRuleGroup = new TemporalRuleGroup(Nil)
  def escalate(steps: (String, TemporalStep[E])*): TemporalRuleGroup = new TemporalRuleGroup(Nil)

final class TemporalRuleGroup private[marcel] (val rules: List[TemporalRule[?]])

final case class TemporalRuleSet[S](rules: List[TemporalRule[?]])

object TemporalRules:
  def empty[S]: TemporalRuleSet[S] = TemporalRuleSet[S](Nil)
  def of[S](groups: TemporalRuleGroup*): TemporalRuleSet[S] = TemporalRuleSet[S](Nil)
}
"""

  /** Match DSL defaults and argument lists used by extraction. */
  val writeConstraintStub: String =
    """package marcel

package rules {
import marcel.core.*

enum MutationVerb:
  case Create, Update, Delete

final case class WriteConstraintMetadata(
    ruleId: String,
    code: String,
    entity: String,
    verbs: Set[MutationVerb],
    fields: Set[String] = Set.empty
)

final case class WriteConstraintContext(events: List[String])

final class WriteConstraint private[marcel] (
    val metadata: WriteConstraintMetadata,
    private[marcel] val evaluate: WriteConstraintContext => Option[String]
)

object WriteConstraint:
  def on[E](
      ruleId: String,
      code: String,
      verbs: Set[MutationVerb] = Set(MutationVerb.Create, MutationVerb.Update, MutationVerb.Delete),
      fields: Set[String] = Set.empty
  )(
      check: WriteConstraintContext => Option[String]
  )(using entity: EntityDef[E]): WriteConstraint =
    new WriteConstraint(WriteConstraintMetadata(ruleId, code, entity.name, verbs, fields), check)

final class WriteConstraintSet private[marcel] (val entries: List[WriteConstraint]):
  def isEmpty: Boolean = entries.isEmpty

object WriteConstraintSet:
  val empty: WriteConstraintSet = new WriteConstraintSet(Nil)
  def apply(entries: WriteConstraint*): WriteConstraintSet = new WriteConstraintSet(entries.toList)
}
"""

  val routesStub: String =
    """package marcel

package core {
final case class RefTo[E](value: String)
}

package routes {
import marcel.core.*

trait UrlArg[A]
object UrlArg:
  given UrlArg[String] with {}
  given UrlArg[Int] with {}
  given [E]: UrlArg[RefTo[E]] with {}

sealed trait UrlHole[I, O]
final class PlainHole[A] extends UrlHole[A, A]
final class EntityHole[E] extends UrlHole[E, RefTo[E]]

enum UrlSeg:
  case Lit(value: String)
  case Hole(hole: UrlHole[?, ?])

object UrlSeg:
  def lits(path: String): List[UrlSeg] =
    path.split('/').toList.filter(_.nonEmpty).map(UrlSeg.Lit(_))

final class HoleSpec[I, O](val hole: UrlHole[I, O])

def arg[A](using codec: UrlArg[A]): HoleSpec[A, A] = new HoleSpec(new PlainHole[A])
def entity[E](using ed: EntityDef[E]): HoleSpec[E, RefTo[E]] = new HoleSpec(new EntityHole[E])

final class Pattern1[I, O](val segs: List[UrlSeg]):
  def /(lit: String): Pattern1[I, O] = new Pattern1(segs ++ UrlSeg.lits(lit))
  def /[I2, O2](h: HoleSpec[I2, O2]): Pattern2[I, O, I2, O2] =
    new Pattern2(segs :+ UrlSeg.Hole(h.hole))

final class Pattern2[I1, O1, I2, O2](val segs: List[UrlSeg]):
  def /(lit: String): Pattern2[I1, O1, I2, O2] = new Pattern2(segs ++ UrlSeg.lits(lit))

extension (path: String)
  def /[I, O](h: HoleSpec[I, O]): Pattern1[I, O] =
    new Pattern1(UrlSeg.lits(path) :+ UrlSeg.Hole(h.hole))

sealed abstract class RouteEntry[+P]

object Route:
  def static[C](path: String)(page: => C): Route0[C] = new Route0(UrlSeg.lits(path))
  def apply[C]: RouteFor[C] = new RouteFor[C]

final class RouteFor[C]:
  def apply[I, O](pattern: Pattern1[I, O])(build: I => C)(
      extract: C => O
  ): Route1[C, I, O, Nothing] = new Route1(pattern.segs)
  def apply[I1, O1, I2, O2](pattern: Pattern2[I1, O1, I2, O2])(
      build: (I1, I2) => C
  )(extract: C => (O1, O2)): Route2[C, I1, O1, I2, O2, Nothing] =
    new Route2(pattern.segs)

final class Route0[C](val segs: List[UrlSeg]) extends RouteEntry[C]

final class Route1[C, I, O, +F](val segs: List[UrlSeg]) extends RouteEntry[C | F]:
  def onMissing[G](f: O => G): Route1[C, I, O, G] = new Route1(segs)

final class Route2[C, I1, O1, I2, O2, +F](val segs: List[UrlSeg]) extends RouteEntry[C | F]:
  def onMissing[G](f: (O1, O2) => G): Route2[C, I1, O1, I2, O2, G] = new Route2(segs)

final class Routes[Page, Entries <: Tuple](val entries: List[RouteEntry[Page]])

object Routes:
  transparent inline def apply[Page](inline entries: RouteEntry[Page]*): Routes[Page, Tuple] =
    Routes.typed[Page, Tuple](entries*)
  def typed[Page, Entries <: Tuple](entries: RouteEntry[Page]*): Routes[Page, Entries] =
    new Routes(entries.toList)
  def unsafe[Page](entries: Seq[RouteEntry[Page]]): Routes[Page, Tuple] =
    new Routes(entries.toList)
}
"""

  /** Opaque types and aliases exercise canonical type rendering. */
  val primitivesStub: String =
    """package marcel

package values {
opaque type NonEmptyString = String
opaque type PositiveInt = Int
opaque type BoundedInt[Min <: Int, Max <: Int] = Int
opaque type LengthString[Min <: Int, Max <: Int] = String
opaque type MoneyCents[Currency <: String] = Long
object NonEmptyString:
  def unsafe(value: String): NonEmptyString = value

object PositiveInt:
  def unsafe(value: Int): PositiveInt = value

object BoundedInt:
  def unsafe[Min <: Int, Max <: Int](value: Int): BoundedInt[Min, Max] = value

object LengthString:
  def unsafe[Min <: Int, Max <: Int](value: String): LengthString[Min, Max] = value

object MoneyCents:
  def unsafe[Currency <: String](value: Long): MoneyCents[Currency] = value
}

package core {
opaque type RefTo[E] = String

type Label = String

object RefTo:
  def unsafe[E](value: String): RefTo[E] = value
}
"""

  /** Mirror inline builders and extension symbols used by DomainWriteRule. */
  val entityWriteStub: String =
    """package marcel

package core {
import marcel.entity.Patch

trait Entity[A]

final case class EntityDef[A](name: String)

enum EventDraft:
  case EntityCreated(entity: String)
  case FieldUpdated(entity: String)
  case EntityDeleted(entity: String)

object EventDraft:
  def createEntity[A]: CreateEntityBuilder[A] = new CreateEntityBuilder[A]
  def updateEntity[S](patch: Patch[S]): EventDraft = EventDraft.FieldUpdated(patch.entity)
  inline def deleteEntity[A](ref: String)(using ed: EntityDef[A]): EventDraft =
    EventDraft.EntityDeleted(ed.name)

  final class CreateEntityBuilder[A]:
    inline def apply[B](value: B)(using ed: EntityDef[A]): EventDraft =
      EventDraft.EntityCreated(ed.name)
    inline def validated[B](value: B)(using ed: EntityDef[A]): Either[String, EventDraft] =
      Right(EventDraft.EntityCreated(ed.name))
}

package entity {
import marcel.core.*

final class Patch[S](val entity: String)

trait MarcelEntityCompanion[A](using val entityDef: EntityDef[A]):
  inline def create[NewA](value: NewA): EventDraft = EventDraft.createEntity[A](value)
  inline def createValidated[NewA](value: NewA): Either[String, EventDraft] =
    EventDraft.createEntity[A].validated(value)
}

package evolution {
import marcel.core.*

trait Migration[S]:
  def run(): List[EventDraft]
}
"""

  /** Match the filename-derived top-level extension symbol. */
  val entityExtStub: String =
    """package marcel

package entity {
import marcel.core.*

extension [A <: Entity[A]](entity: A)(using ed: EntityDef[A])
  def update(transform: A => A): EventDraft = EventDraft.FieldUpdated(ed.name)
  def delete: EventDraft = EventDraft.EntityDeleted(ed.name)
}
"""

  /** TypedDb must not leak the schema into page-referenced types. */
  val specStub: String =
    """package marcel

package core {
trait CommandSpec[-S, -AuthContext, A, +P]
}

package read {
trait QuerySpec[-S, -AuthContext, A, +P, R]
trait LiveQuerySpec[-S, -AuthContext, A, +P, R]

final class TypedDb[+S](val tag: String)
}
"""

  /** Match Scala.js handle FQNs and extension filenames. */
  val actionHandleStub: String =
    """package marcel.page

import marcel.core.*

final case class ActionHandle[S, AuthContext, A](spec: CommandSpec[S, AuthContext, A, Any])

extension [S, AuthContext, A, P](spec: CommandSpec[S, AuthContext, A, P])
  def action: ActionHandle[S, AuthContext, A] =
    ActionHandle(spec.asInstanceOf[CommandSpec[S, AuthContext, A, Any]])
"""

  val formHandleStub: String =
    """package marcel.page

import marcel.core.*

final case class CommandFormHandle[S, AuthContext, A](spec: CommandSpec[S, AuthContext, A, Any]):
  def clearOnConfirm: CommandFormHandle[S, AuthContext, A] = this

extension [S, AuthContext, A, P](spec: CommandSpec[S, AuthContext, A, P])
  def form: CommandFormHandle[S, AuthContext, A] =
    CommandFormHandle(spec.asInstanceOf[CommandSpec[S, AuthContext, A, Any]])
"""

  val queryHandleStub: String =
    """package marcel.page

import marcel.read.*

final class QueryHandle[S, AuthContext, A, R] private (
    spec: QuerySpec[S, AuthContext, A, Any, R]
)

object QueryHandle:
  private[marcel] def fresh[S, AuthContext, A, R](
      spec: QuerySpec[S, AuthContext, A, Any, R]
  ): QueryHandle[S, AuthContext, A, R] =
    new QueryHandle(spec)

extension [S, AuthContext, A, P, R](spec: QuerySpec[S, AuthContext, A, P, R])
  def query: QueryHandle[S, AuthContext, A, R] =
    QueryHandle.fresh(spec.asInstanceOf[QuerySpec[S, AuthContext, A, Any, R]])
"""

  val liveStub: String =
    """package marcel.page

import marcel.read.*

enum Live[+R]:
  case Pending
  case Ready(value: R)

extension [A, R](spec: LiveQuerySpec[?, ?, A, ?, R])
  def watch(args: A): Live[R] = Live.Pending
"""

  def write(root: WorkspaceLayout, relative: String, value: String): Unit =
    val path = root.resolve(relative)
    Files.createDirectories(path.getParent)
    Files.writeString(path, value, StandardCharsets.UTF_8)

  /** Keeps test.sh's Scala.js java.time shim. */
  def fixture(prefix: String, platform: Platform, extraDirectives: List[String] = Nil)(
      files: (String, String)*
  ): WorkspaceLayout =
    val root = WorkspaceLayout(Files.createTempDirectory(prefix))
    val base = platform match
      case Platform.Jvm => "//> using scala 3.9.0\n//> using jvm 25\n"
      case Platform.ScalaJs => "//> using scala 3.9.0\n"
    write(root, WorkspaceLayout.ProjectFile, (base :: extraDirectives.map(_ + "\n")).mkString)
    files.foreach((relative, value) => write(root, relative, value))
    root

  /** For probes that run their own TASTy inspector over the compiled fixture. */
  def compiled[A](prefix: String, platform: Platform)(files: (String, String)*)(
      use: ScalaCliCompiler.Output => A
  ): A =
    ScalaCliCompiler
      .withCompiled(fixture(prefix, platform)(files*), platform)(use)
      .fold(failure => throw AssertionError(s"$prefix did not compile: $failure"), identity)

  def inspectedJvmAt(root: WorkspaceLayout): AppInspection.JvmPlatform =
    AppInspection
      .inspectJvmPlatform(root)
      .fold(failure => throw AssertionError(s"$root: $failure"), identity)

  def ran[A](outcome: PassOutcome[A]): A =
    outcome.fold(failure => throw AssertionError(s"pass crashed: $failure"), identity)

  def inspectedJvm[A](prefix: String, extraDirectives: List[String] = Nil)(
      files: (String, String)*
  )(use: (WorkspaceLayout, AppInspection.JvmPlatform) => A): A =
    val root = fixture(prefix, Platform.Jvm, extraDirectives)(files*)
    use(root, inspectedJvmAt(root))

  def inspectedScalaJs[A](prefix: String, extraDirectives: List[String] = Nil)(
      files: (String, String)*
  )(use: (WorkspaceLayout, AppInspection.ScalaJsPlatform) => A): A =
    val root = fixture(prefix, Platform.ScalaJs, extraDirectives)(files*)
    AppInspection
      .inspectScalaJsPlatform(root)
      .fold(
        failure => throw AssertionError(s"$prefix: $failure"),
        inspected => use(root, inspected)
      )

  def inspect(prefix: String, platform: Platform, extraDirectives: List[String] = Nil)(
      files: (String, String)*
  ): AppContractSnapshot = platform match
    case Platform.Jvm => inspectedJvm(prefix, extraDirectives)(files*)((_, app) => app.contract)
    case Platform.ScalaJs =>
      inspectedScalaJs(prefix, extraDirectives)(files*)((_, inspected) => inspected.contract)
