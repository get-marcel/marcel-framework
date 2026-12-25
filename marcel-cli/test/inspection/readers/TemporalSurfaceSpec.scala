package marcel.cli.inspection.readers

import marcel.forms.IntervalEndpoint
import marcel.cli.compile.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import munit.FunSuite

class TemporalSurfaceSpec extends FunSuite:

  private val appSource =
    """package app

import marcel.async.*
import marcel.core.*
import marcel.entity.*
import marcel.rules.*
import marcel.values.*

import java.time.Instant
import scala.concurrent.duration.*

case class Task(id: String, createdAt: Instant, updatedAt: Instant, dueAt: Instant, open: Boolean)
    extends Entity[Task]

object Task extends MarcelEntityCompanion[Task]:
  given MarcelEntity[Task] with
    def entityDef: EntityDef[Task] = EntityDef("task")

case class Ticket(id: String, createdAt: Instant, updatedAt: Instant, slaDeadline: Instant)
    extends Entity[Ticket]

object Ticket extends MarcelEntityCompanion[Ticket]:
  given MarcelEntity[Ticket] with
    def entityDef: EntityDef[Ticket] = EntityDef("ticket")

case class Window(start: Instant, end: Instant)

case class Maybe[A](value: Option[A]):
  def map[B](f: A => B): Option[B] = value.map(f)

case class Booking(
    id: String,
    createdAt: Long,
    updatedAt: Long,
    period: DateTimeInterval,
    extension: Option[DateTimeInterval],
    window: Window,
    spare: Option[Window],
    maybePeriod: Maybe[DateTimeInterval]
) extends Entity[Booking]

object Booking extends MarcelEntityCompanion[Booking]:
  given MarcelEntity[Booking] with
    def entityDef: EntityDef[Booking] = EntityDef("booking")

case class Schema(task: Task, ticket: Ticket, booking: Booking)

val fallbackPeriod: DateTimeInterval = DateTimeInterval(Instant.EPOCH, Instant.EPOCH)
val fallbackBooking: Booking =
  Booking("fallback", 0L, 0L, fallbackPeriod, None, Window(Instant.EPOCH, Instant.EPOCH), None, Maybe(None))

val IntervalRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule.at[Booking](_.period.start, key = "period-opens").ifAlreadyPast(AlreadyPast.Skip).emit(_ => Nil),
  TemporalRule.at[Booking](_.extension.map(_.end), key = "extension-ends").ifAlreadyPast(AlreadyPast.Skip).emit(_ => Nil),
  TemporalRule.at[Booking](row => row.extension.map(_ => fallbackPeriod.end), key = "captured-endpoint").ifAlreadyPast(AlreadyPast.Skip).emit(_ => Nil),
  TemporalRule.at[Booking](_ => fallbackBooking.period.start, key = "captured-row").ifAlreadyPast(AlreadyPast.Skip).emit(_ => Nil),
  TemporalRule.at[Booking](_.window.start, key = "lookalike-interval").ifAlreadyPast(AlreadyPast.Skip).emit(_ => Nil),
  TemporalRule.at[Booking](_.spare.map(_.end), key = "lookalike-mapped").ifAlreadyPast(AlreadyPast.Skip).emit(_ => Nil),
  TemporalRule.at[Booking](_.maybePeriod.map(_.end), key = "lookalike-map").ifAlreadyPast(AlreadyPast.Skip).emit(_ => Nil)
)

val reminderWriteScope: AsyncWriteScope = AsyncWriteScope(7)

// A whole rule chain spelled in a comment. Excluding this is the only reason the text pass had
// to tokenize the file; a comment is simply not in TASTy.
// val Ghost: TemporalRuleSet[Schema] =
//   TemporalRules.of[Schema](TemporalRule.at[Task](_.dueAt, key = "ghost").emit(_ => Nil))

val AppTemporalRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule
    .at[Task](_.dueAt, key = "due-reminder")
    .minus(24.hours)
    .onlyWhile { row =>
      val prose = "nested .plus(99.days) and .emit(fake)"
      val interpolated = s"$prose .escalate(\"quoted\" -> Step.atDeadline(fake))"
      // A COMPLETE chain evaluated inside the predicate is a value of the predicate, never a
      // rule of the app: nothing below the chain's own arguments is inspected.
      val shadow = TemporalRule.at[Task](_.dueAt, key = "predicate-shadow").ifAlreadyPast(AlreadyPast.FireNow).emit(_ => Nil)
      interpolated.nonEmpty && shadow.rules.isEmpty && row.open
    }
    .ifAlreadyPast(AlreadyPast.FireNow).emit { row =>
      val shadow = TemporalRule.at[Task](_.dueAt, key = "draft-shadow").ifAlreadyPast(AlreadyPast.FireNow).emit(_ => Nil)
      if shadow.rules.isEmpty && row.open then Nil else List(EventDraft("overdue"))
    },
  TemporalRule.at[Task](row => row.dueAt, "grace").plus(Duration(90, "minutes")).ifAlreadyPast(AlreadyPast.FireNow).emit(_ => Nil),
  // `.withSystemWriteScope` is a NEUTRAL hop: the chain keeps parsing through it and its argument
  // is never inspected. Spelled here as a shared `val` on purpose — an app with several rules
  // factors its budget out, and nothing about the contract may depend on the argument being a
  // literal. Without the hop the timer's budget is empty and every draft it emits is refused at
  // fire time, so a rule that omits it is the broken one.
  TemporalRule
    .at[Task](_.dueAt, key = "scoped-reminder")
    .minus(2.hours)
    .withSystemWriteScope(reminderWriteScope)
    .onlyWhile(_.open)
    .ifAlreadyPast(AlreadyPast.FireNow).emit(_ => Nil),
  TemporalRule
    .at[Ticket](_.slaDeadline, key = "scoped-sla")
    .withSystemWriteScope(AsyncWriteScope.none)
    .ifAlreadyPast(AlreadyPast.FireNow).escalate("late" -> Step.after(15.minutes)(_ => Nil)),
  // `.ifAlreadyPast` is the one refining hop whose ARGUMENT the contract reads, because the
  // contract declares the same choice. Both cases must round-trip, or a rule that skips a
  // late instant would be recorded as one that fires it.
  TemporalRule
    .at[Task](_.dueAt, key = "skip-when-late")
    .minus(1.hours)
    .ifAlreadyPast(AlreadyPast.Skip)
    .emit(_ => Nil)
)

val EscalationRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule
    .at[Ticket](_.slaDeadline, key = "sla")
    .plus(1.hours)
    .onlyWhile(ticket => ticket.slaDeadline != null)
    .ifAlreadyPast(AlreadyPast.FireNow).escalate(
      "warn" -> Step.before(30.minutes)(_ => Nil),
      // The tuple spelling of the same pair: `->` resolves to `Predef.ArrowAssoc.->` and a tuple
      // literal to `Tuple2.apply`. Both are pairs the COMPILER built, so both are readable.
      ("breach", Step.atDeadline[Ticket](_ => Nil)),
      "manager" -> Step.after(2.hours)(_ => Nil)
    )
)
"""

  private val issueSource =
    """package app

import marcel.rules.*

import java.time.Instant
import scala.concurrent.duration.*

def computedKey(value: String): String = value.toUpperCase
def keySuffix: String = "-live"
val opaqueAnchor: Task => Instant = _.dueAt
def customStep: TemporalStep[Task] = Step.atDeadline(_ => Nil)

// A helper whose RESULT is a `(String, TemporalStep)` pair, and which rewrites both sides.
def makeStep(key: String, step: TemporalStep[Task]): (String, TemporalStep[Task]) =
  (key.toUpperCase, TemporalStep(999L, step.drafts))

trait TemporalRuleHost:
  def hostedRules: TemporalRuleSet[Schema]

val ComputedKeyRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule.at[Task](_.dueAt, key = computedKey("x")).ifAlreadyPast(AlreadyPast.FireNow).emit(_ => Nil)
)

val ConcatenatedKeyRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule.at[Task](_.dueAt, key = "x" + keySuffix).ifAlreadyPast(AlreadyPast.FireNow).emit(_ => Nil)
)

val ReorderedKeyRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule.at[Task](key = keySuffix, field = _.dueAt).ifAlreadyPast(AlreadyPast.FireNow).emit(_ => Nil)
)

val OpaqueAnchorRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule.at[Task](opaqueAnchor, key = "opaque").ifAlreadyPast(AlreadyPast.FireNow).emit(_ => Nil)
)

val UnsupportedUnitRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule.at[Task](_.dueAt, key = "nano").minus(5.nanos).ifAlreadyPast(AlreadyPast.FireNow).emit(_ => Nil)
)

val UnboundedDurationRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule.at[Task](_.dueAt, key = "huge").plus(9223372036855L.millis).ifAlreadyPast(AlreadyPast.FireNow).emit(_ => Nil)
)

val ZeroDurationRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule.at[Task](_.dueAt, key = "zero").plus(0.seconds).ifAlreadyPast(AlreadyPast.FireNow).emit(_ => Nil)
)

val NegativeDurationRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule.at[Task](_.dueAt, key = "negative").plus((-5).seconds).ifAlreadyPast(AlreadyPast.FireNow).emit(_ => Nil)
)

val NonPositiveStepRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule
    .at[Task](_.dueAt, key = "zero-step")
    .ifAlreadyPast(AlreadyPast.FireNow).escalate("early" -> Step.before(0.seconds)(_ => Nil)),
  TemporalRule
    .at[Task](_.dueAt, key = "negative-step")
    .ifAlreadyPast(AlreadyPast.FireNow).escalate("late" -> Step.after((-5).seconds)(_ => Nil))
)

val OverflowingStepRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule
    .at[Task](_.dueAt, key = "overflow")
    .ifAlreadyPast(AlreadyPast.FireNow).escalate("late" -> Step.after(9223372036855L.millis)(_ => Nil))
)

// `withUnknownHop` exists only in the stub (see AppWorkspace.temporalStub), standing in for a
// builder member the framework grows and the contract allowlist has not learned yet. It must stay
// LOUD: silently walking past an unknown hop is how an offset the runtime applies would go
// unrecorded.
val UnsupportedBuilderRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule
    .at[Task](_.dueAt, key = "unknown-hop")
    .withUnknownHop(5.minutes)
    .ifAlreadyPast(AlreadyPast.FireNow).emit(_ => Nil)
)

val EmptyEscalationRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule.at[Task](_.dueAt, key = "empty").ifAlreadyPast(AlreadyPast.FireNow).escalate()
)

val ComputedStepKeyRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule
    .at[Task](_.dueAt, key = "computed-step")
    .ifAlreadyPast(AlreadyPast.FireNow).escalate(computedKey("late") -> Step.atDeadline(_ => Nil))
)

val IndirectStepRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule.at[Task](_.dueAt, key = "indirect-step").ifAlreadyPast(AlreadyPast.FireNow).escalate("late" -> customStep)
)

val HelperPairStepRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule
    .at[Task](_.dueAt, key = "helper-pair")
    .ifAlreadyPast(AlreadyPast.FireNow).escalate(makeStep("late", Step.after(2.hours)(_ => Nil)))
)

val TrailingStepRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule
    .at[Task](_.dueAt, key = "trailing-step")
    .ifAlreadyPast(AlreadyPast.FireNow).escalate("late" -> Step.atDeadline[Task](_ => Nil).copy(5L, _ => Nil))
)

val PrebuiltGroup = TemporalRule.at[Task](_.dueAt, key = "prebuilt").ifAlreadyPast(AlreadyPast.FireNow).emit(_ => Nil)

val IndirectRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](PrebuiltGroup)

def helperRules(): TemporalRuleSet[Schema] = TemporalRules.of[Schema]()

val DelegatedRules: TemporalRuleSet[Schema] = helperRules()

val EmptyRules: TemporalRuleSet[Schema] = TemporalRules.empty[Schema]

// A policy behind a `val` would leave the contract asserting a runtime behaviour nothing read.
val chosenPolicy: AlreadyPast = AlreadyPast.Skip

val IndirectPolicyRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule
    .at[Task](_.dueAt, key = "indirect-policy")
    .ifAlreadyPast(chosenPolicy)
    .emit(_ => Nil)
)
"""

  private val appMainSource =
    """package app

import marcel.rules.*

object AppMain:
  def temporalRules: TemporalRuleSet[Schema] = AppTemporalRules
"""

  private val sharedFiles: List[(String, String)] = List(
    "shared/access.scala" -> AppWorkspace.accessStub,
    "shared/temporal.scala" -> AppWorkspace.temporalStub,
    "shared/App.scala" -> appSource,
    "shared/Issues.scala" -> issueSource
  )

  private lazy val actual: AppContractSnapshot =
    AppWorkspace.inspect("marcel-temporal-surface", Platform.Jvm)(
      (sharedFiles :+ ("jvm/AppMain.scala" -> appMainSource))*
    )

  private lazy val actualJs: AppContractSnapshot =
    AppWorkspace.inspect(
      "marcel-temporal-surface-js",
      Platform.ScalaJs,
      List("//> using dep \"io.github.cquiroz::scala-java-time::2.6.0\"")
    )(sharedFiles*)

  private def messages: List[String] = actual.temporalRuleIssues.map(_.message)

  private def reported(fragment: String): Int = messages.count(_.contains(fragment))

  private def rule(key: String): ActualTemporalRule =
    actual.temporalRules
      .find(_.key == key)
      .getOrElse(fail(s"no rule '$key' in ${actual.temporalRules.map(_.key)}"))

  test("rules come from the resolved builder chain, offsets from literal durations") {
    assertEquals(
      actual.temporalRules
        .filterNot(rule => rule.key.startsWith("captured-") || rule.key.startsWith("lookalike-"))
        .map(value =>
          (value.entityRef, value.key, value.anchor.toString, value.offsetMillis, value.registered)
        ),
      List(
        ("Booking", "extension-ends", "extension.end", 0L, false),
        ("Booking", "period-opens", "period.start", 0L, false),
        ("Task", "due-reminder", "dueAt", -86_400_000L, true),
        ("Task", "grace", "dueAt", 5_400_000L, true),
        ("Task", "scoped-reminder", "dueAt", -7_200_000L, true),
        ("Task", "skip-when-late", "dueAt", -3_600_000L, true),
        ("Ticket", "scoped-sla/late", "slaDeadline", 900_000L, true),
        ("Ticket", "sla/breach", "slaDeadline", 3_600_000L, false),
        ("Ticket", "sla/manager", "slaDeadline", 10_800_000L, false),
        ("Ticket", "sla/warn", "slaDeadline", 1_800_000L, false)
      )
    )
  }

  test("an interval anchor reads as the endpoint its selector names, optional or not") {
    assertEquals(
      rule("period-opens").anchor,
      TemporalAnchor("period", Some(IntervalEndpoint.Start))
    )
    assertEquals(
      rule("extension-ends").anchor,
      TemporalAnchor("extension", Some(IntervalEndpoint.End))
    )
    assertEquals(reported("period-opens") + reported("extension-ends"), 0)
  }

  test("an endpoint of a captured value is never read as the row's interval endpoint") {
    assertEquals(rule("captured-endpoint").anchor.endpoint, None)
    assertEquals(rule("captured-row").anchor.endpoint, None)
  }

  test("an endpoint is read only from a DateTimeInterval, mapped only through Option") {
    assertEquals(
      List("lookalike-interval", "lookalike-mapped", "lookalike-map").map(rule(_).anchor),
      List(TemporalAnchor("window"), TemporalAnchor("spare"), TemporalAnchor("maybePeriod"))
    )
  }

  test("a declared system write scope is a neutral hop, not an issue") {
    assertEquals(reported("withSystemWriteScope"), 0)
    assertEquals(reported("scoped-reminder"), 0)
    assertEquals(reported("scoped-sla"), 0)
    assertEquals(rule("scoped-reminder").offsetMillis, -7_200_000L)
    assertEquals(rule("scoped-sla/late").offsetMillis, 900_000L)
  }

  test("the already-past answer is recorded per rule, from the literal enum case") {
    assertEquals(rule("due-reminder").whenAlreadyPast, AlreadyPast.FireNow)
    assertEquals(rule("skip-when-late").whenAlreadyPast, AlreadyPast.Skip)
    assertEquals(rule("sla/warn").whenAlreadyPast, AlreadyPast.FireNow)
  }

  test("an already-past policy that is not a literal enum case is refused, not guessed") {
    assertEquals(
      reported(".ifAlreadyPast must name AlreadyPast.Skip or AlreadyPast.FireNow literally"),
      1
    )
    assert(
      !actual.temporalRules.map(_.key).contains("indirect-policy"),
      actual.temporalRules.map(_.key).toString
    )
  }

  test("a chain in a comment, a string, a predicate or a draft factory is not a rule") {
    val keys = actual.temporalRules.map(_.key)
    List("ghost", "fake", "quoted", "predicate-shadow", "draft-shadow", "prebuilt").foreach(key =>
      assert(!keys.exists(_.contains(key)), s"'$key' leaked into $keys")
    )
    assertEquals(reported("predicate-shadow"), 0)
    assertEquals(reported("draft-shadow"), 0)
  }

  test("escalation steps combine their offset with the anchor's and keep the '<key>/<step>' key") {
    assertEquals(
      actual.temporalRules
        .filter(_.key.startsWith("sla/"))
        .map(value => value.key -> value.offsetMillis),
      List("sla/breach" -> 3_600_000L, "sla/manager" -> 10_800_000L, "sla/warn" -> 1_800_000L)
    )
  }

  test("a duration outside FiniteDuration is refused, at the builder and inside a step") {
    assertEquals(reported("temporal duration exceeds scala.concurrent.duration.FiniteDuration"), 2)
    assertEquals(reported("unsupported temporal duration unit 'nanos'"), 1)
    val keys = actual.temporalRules.map(_.key)
    assert(!keys.contains("huge") && !keys.exists(_.startsWith("overflow/")), keys.toString)
  }

  test("a literal zero duration is refused, pointing at dropping the hop") {
    assertEquals(reported("temporal duration must be positive, not 0: drop the .plus hop"), 1)
    assert(!actual.temporalRules.map(_.key).contains("zero"))
  }

  test("a negative duration is refused, pointing at the opposite hop") {
    assertEquals(reported("temporal duration must be positive, not -5: use .minus"), 1)
    assert(!actual.temporalRules.map(_.key).contains("negative"))
  }

  test("a zero or negative step duration names the one step that replaces it") {
    assertEquals(reported("temporal duration must be positive, not 0: use Step.atDeadline"), 1)
    assertEquals(reported("temporal duration must be positive, not -5: use Step.before"), 1)
    val keys = actual.temporalRules.map(_.key)
    assert(!keys.exists(key => key.startsWith("zero-step/") || key.startsWith("negative-step/")))
  }

  test("keys, anchors and builder hops must be literal, or they are reported") {
    assertEquals(reported("temporal rule key must be a whole string literal"), 3)
    assertEquals(reported("temporal anchor must be a direct entity field selector"), 1)
    assertEquals(
      reported("unsupported external temporal builder call '.withUnknownHop'"),
      1
    )
    assert(!actual.temporalRules.map(_.key).contains("unknown-hop"))
  }

  test("escalation shapes that cannot be normalized keep their own diagnosis") {
    assertEquals(reported("temporal escalation has no steps"), 1)
    assertEquals(reported("temporal escalation step key must be a whole string literal"), 1)
    assertEquals(
      reported("temporal escalation step must use a direct Step.before/atDeadline/after call"),
      1
    )
    assertEquals(reported("temporal escalation step contains trailing external code"), 1)
  }

  test("only a pair the compiler built is a step — an app helper returning one is not") {
    val keys = actual.temporalRules.map(_.key)
    assert(!keys.exists(_.startsWith("helper-pair/")), keys.toString)
    assertEquals(reported("temporal escalation step must be a literal (key -> Step) pair"), 1)
    assertEquals(
      List("sla/warn", "sla/breach").map(key => key -> rule(key).offsetMillis),
      List("sla/warn" -> 1_800_000L, "sla/breach" -> 3_600_000L)
    )
  }

  test("a rule set must be a literal TemporalRules.of returning literal chains") {
    assertEquals(reported("temporal rule set 'hostedRules' must have a direct literal RHS"), 1)
    assertEquals(reported("temporal rule set must directly return TemporalRules.of(...)"), 2)
    assertEquals(reported("temporal rule must end in literal .emit or .escalate"), 1)
  }

  test("registration comes from what AppMain.temporalRules returns, by symbol") {
    val registered = actual.temporalRuleSets.filter(_.registered).map(_.name)
    assertEquals(registered, List("AppTemporalRules"))
    assertEquals(
      actual.temporalRules.filter(_.registered).map(_.key).toSet,
      Set("due-reminder", "grace", "scoped-reminder", "scoped-sla/late", "skip-when-late")
    )
  }

  test("sourceOffset is the rule expression's own position in its file") {
    val reminder = rule("due-reminder")
    assertEquals(reminder.source.file, "shared/App.scala")
    assert(
      appSource.substring(reminder.sourceOffset).startsWith("TemporalRule"),
      appSource.substring(reminder.sourceOffset).take(40)
    )
    val warn = rule("sla/warn")
    assert(
      appSource.substring(warn.sourceOffset).startsWith("\"warn\""),
      appSource.substring(warn.sourceOffset).take(40)
    )
    assertEquals(
      warn.source.line,
      appSource.linesIterator.indexWhere(_.trim.startsWith("\"warn\"")) + 1
    )
  }

  test("shared temporal rules come from the jvm build, the only one that sees AppMain") {
    assertEquals(
      actualJs.temporalRules.map(_.copy(registered = false)),
      actual.temporalRules.map(_.copy(registered = false))
    )
    assertEquals(actualJs.temporalRules.map(_.registered), List.fill(15)(false))
    assertEquals(actualJs.temporalRuleIssues, actual.temporalRuleIssues)

    val combined = SourceRootOwnership.combine(actual, actualJs)
    assertEquals(combined.temporalRules, actual.temporalRules)
    assertEquals(combined.temporalRuleIssues, actual.temporalRuleIssues)
  }

  test("an aliased set type is a set, an Option of one is not, and AppMain registers by symbol") {
    val aliasedSource =
      """package app

import marcel.rules.*

type Rules = TemporalRuleSet[Schema]

val AliasedRules: Rules = TemporalRules.of[Schema](
  TemporalRule.at[Task](_.dueAt, key = "aliased").ifAlreadyPast(AlreadyPast.FireNow).emit(_ => Nil)
)

val MaybeRules: Option[TemporalRuleSet[Schema]] = Some(AliasedRules)
"""
    val aliasedMain =
      """package app

import marcel.rules.*

object AppMain:
  def temporalRules: TemporalRuleSet[Schema] = AliasedRules
"""
    val aliased = AppWorkspace.inspect("marcel-temporal-surface-alias", Platform.Jvm)(
      (sharedFiles ++ List(
        "shared/Aliased.scala" -> aliasedSource,
        "jvm/AppMain.scala" -> aliasedMain
      ))*
    )
    assertEquals(
      aliased.temporalRuleSets
        .filter(_.source.file == "shared/Aliased.scala")
        .map(set => set.name -> set.registered),
      List("AliasedRules" -> true)
    )
    assertEquals(
      aliased.temporalRules.filter(_.key == "aliased").map(_.registered),
      List(true)
    )
    assert(!aliased.temporalRuleIssues.exists(_.message.contains("MaybeRules")))
  }

  test("outside shared/ only literal member sets are read; parameters and locals never are") {
    val serverRules =
      """package app

import marcel.rules.*

import scala.concurrent.duration.*

val ServerRules: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
  TemporalRule.at[Task](row => row.dueAt, "server").plus(Duration(5, "minutes")).ifAlreadyPast(AlreadyPast.FireNow).emit(_ => Nil)
)

object ServerScheduling:
  val Nightly: TemporalRuleSet[Schema] = TemporalRules.of[Schema](
    TemporalRule.at[Task](row => row.dueAt, "nightly").plus(Duration(1, "hours")).ifAlreadyPast(AlreadyPast.FireNow).emit(_ => Nil)
  )

"""
    val sharedRegistering =
      """package app

import marcel.rules.*

object Registering:
  def register(rules: TemporalRuleSet[Schema]): Int =
    val local: TemporalRuleSet[Schema] = rules
    if local == rules then 1 else 0

final class RuleHolder(val held: TemporalRuleSet[Schema])
"""
    val serverWiring =
      """package app

import marcel.rules.*

object RuleAliases:
  private val rules: TemporalRuleSet[Schema] = AppTemporalRules
  val all: List[TemporalRuleSet[Schema]] = List(AppTemporalRules)
  val deferred = () => AppTemporalRules
  def exposed: TemporalRuleSet[Schema] = rules

trait Wiring:
  def temporalRules: TemporalRuleSet[Schema]
"""
    val withServerRules = AppWorkspace.inspect("marcel-temporal-surface-jvm-set", Platform.Jvm)(
      (sharedFiles ++ List(
        "jvm/AppMain.scala" -> appMainSource,
        "jvm/ServerRules.scala" -> serverRules,
        "jvm/ServerWiring.scala" -> serverWiring,
        "shared/Registering.scala" -> sharedRegistering
      ))*
    )
    val server = withServerRules.temporalRules.filter(_.key == "server")
    assertEquals(
      server.map(value => (value.source.file, value.registered)),
      List(
        "jvm/ServerRules.scala" -> false
      )
    )
    assertEquals(
      withServerRules.temporalRuleSets
        .filter(_.source.file == "jvm/ServerRules.scala")
        .map(_.name),
      List("ServerRules", "Nightly")
    )
    assertEquals(
      withServerRules.temporalRuleIssues.filter(_.source.file == "jvm/ServerRules.scala"),
      Nil
    )
    val wiringFile = "jvm/ServerWiring.scala"
    assertEquals(withServerRules.temporalRuleSets.filter(_.source.file == wiringFile), Nil)
    assertEquals(withServerRules.temporalRuleIssues.filter(_.source.file == wiringFile), Nil)
    val registeringFile = "shared/Registering.scala"
    assertEquals(withServerRules.temporalRuleSets.filter(_.source.file == registeringFile), Nil)
    assertEquals(
      withServerRules.temporalRuleIssues.filter(_.source.file == registeringFile),
      Nil
    )
    assertEquals(
      SourceRootOwnership.contractSurfacesOutsideShared(withServerRules).map(_.message).sorted,
      List(
        "temporal rule Task.nightly is declared in jvm/ServerRules.scala, outside shared/",
        "temporal rule Task.server is declared in jvm/ServerRules.scala, outside shared/"
      )
    )
  }
