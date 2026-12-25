package marcel.cli.inspection.readers

import marcel.cli.compile.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.tasty.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import munit.FunSuite

class WriteConstraintSurfaceSpec extends FunSuite:

  private val entitySource =
    """package app

import java.time.Instant
import marcel.core.*

case class Booking(id: String, createdAt: Instant, updatedAt: Instant, startsAt: String, professionalId: String)
    extends Entity[Booking]

object Booking:
  given EntityDef[Booking] = EntityDef("booking")

case class Schema(booking: Booking)
"""

  private val constraintSource =
    """package app

import marcel.rules.*

object RuleErrors:
  inline val CancelWindowClosed = "CANCEL_WINDOW_CLOSED"

val BookingWriteConstraints: WriteConstraintSet = WriteConstraintSet(
  // A whole declaration spelled in a comment. Excluding this is the only reason the text pass had
  // to erase comments; a comment is simply not in TASTy.
  // WriteConstraint.on[Booking](ruleId = "commented", code = "COMMENTED")(_ => None)
  WriteConstraint.on[Booking](
    ruleId = "booking-hours",
    code = "OUTSIDE_BUSINESS_HOURS",
    verbs = Set(MutationVerb.Create, MutationVerb.Update),
    fields = Set("startsAt")
  )(_ => None),
  // Named arguments written out of parameter order: the compiler hoists them into local vals and
  // reorders the call, and the declaration still has to read.
  WriteConstraint.on[Booking](
    fields = Set("professionalId"),
    verbs = Set(MutationVerb.Update),
    code = "INCOMPATIBLE_PROFESSIONAL",
    ruleId = "professional-compatibility"
  ) { context =>
    val spelled = "WriteConstraint.on[Booking](ruleId = string-ghost, code = GHOST)"
    // A COMPLETE declaration evaluated inside the predicate is a value of the predicate, never a
    // constraint of the app: nothing past the declaration's own first argument list is inspected.
    val shadow = WriteConstraint.on[Booking](ruleId = "predicate-shadow", code = "SHADOW")(_ => None)
    if spelled.isEmpty && shadow.metadata.fields.isEmpty && context.events.isEmpty then None
    else Some("rejected")
  },
  // No verbs argument at all: the framework's default is every mutation kind.
  WriteConstraint.on[Booking](ruleId = "always-on", code = "ALWAYS")(_ => None),
  WriteConstraint.on[Booking](ruleId = "cancel-window", code = RuleErrors.CancelWindowClosed)(_ =>
    None
  ),
  // `verbs` omitted next to a named `fields`: the compiler hoists BOTH the written argument and
  // the filled-in default into local vals, so the default has to stay readable as "absent".
  WriteConstraint.on[Booking](
    ruleId = "fields-only",
    code = "FIELDS_ONLY",
    fields = Set("startsAt")
  )(_ => None),
  // Repeated literal elements: the declaration builds a `Set`, so the runtime holds one of each
  // and the contract must not report a wider surface than that.
  WriteConstraint.on[Booking](
    ruleId = "deduplicated",
    code = "DEDUPLICATED",
    verbs = Set(MutationVerb.Create, MutationVerb.Create, MutationVerb.Update),
    fields = Set("startsAt", "startsAt")
  )(_ => None),
  WriteConstraint.on[Booking](
    ruleId = "delete-only",
    code = "DELETE_ONLY",
    verbs = Set(MutationVerb.Delete),
    fields = Set.empty
  )(_ => None)
)

val SpareWriteConstraints: WriteConstraintSet = WriteConstraintSet(
  WriteConstraint.on[Booking](ruleId = "spare", code = "SPARE")(_ => None)
)
"""

  private val issueSource =
    """package app

import marcel.rules.*

val computedRuleId: String = "booking-hours".toUpperCase
val chosenVerb: MutationVerb = MutationVerb.Delete
val extraField: String = "professionalId"
val allVerbs: Set[MutationVerb] = Set(MutationVerb.Create, MutationVerb.Update)
def pick(verb: MutationVerb): MutationVerb = verb

val referencedConstraint: WriteConstraint =
  WriteConstraint.on[Booking](ruleId = "referenced", code = "REFERENCED")(_ => None)

trait WriteConstraintHost:
  def hostedConstraints: WriteConstraintSet

val ComposedConstraints: WriteConstraintSet = WriteConstraintSet(referencedConstraint)

val MixedConstraints: WriteConstraintSet = WriteConstraintSet(
  WriteConstraint.on[Booking](ruleId = "mixed-inline", code = "MIXED")(_ => None),
  referencedConstraint
)

// A block the AUTHOR wrote: the entry is a local val, not an inline declaration. The compiler
// spells a permuted named-argument list with a block too, which is why the two are told apart by
// the lifted val's flags and never by the block's shape.
val BlockLocalConstraints: WriteConstraintSet = WriteConstraintSet({
  val declared = WriteConstraint.on[Booking](ruleId = "block-local", code = "BLOCK")(_ => None)
  declared
})

val SideEffectConstraints: WriteConstraintSet = WriteConstraintSet({
  val prefix = extraField.take(3)
  WriteConstraint.on[Booking](ruleId = "side-effect", code = prefix)(_ => None)
})

val ComputedIdConstraints: WriteConstraintSet = WriteConstraintSet(
  WriteConstraint.on[Booking](ruleId = computedRuleId, code = "COMPUTED")(_ => None)
)

val PositionalConstraints: WriteConstraintSet = WriteConstraintSet(
  WriteConstraint.on[Booking]("positional", "POSITIONAL")(_ => None)
)

val ComposedVerbConstraints: WriteConstraintSet = WriteConstraintSet(
  WriteConstraint.on[Booking](
    ruleId = "composed-verbs",
    code = "COMPOSED",
    verbs = Set(MutationVerb.Create) ++ Set(MutationVerb.Update)
  )(_ => None)
)

val IndirectVerbConstraints: WriteConstraintSet = WriteConstraintSet(
  WriteConstraint.on[Booking](ruleId = "indirect-verbs", code = "INDIRECT", verbs = allVerbs)(_ =>
    None
  )
)

val MixedVerbConstraints: WriteConstraintSet = WriteConstraintSet(
  WriteConstraint.on[Booking](
    ruleId = "mixed-verbs",
    code = "MIXED_VERBS",
    verbs = Set(MutationVerb.Create, chosenVerb)
  )(_ => None)
)

val ComputedVerbConstraints: WriteConstraintSet = WriteConstraintSet(
  WriteConstraint.on[Booking](
    ruleId = "computed-verbs",
    code = "COMPUTED_VERBS",
    verbs = Set(pick(MutationVerb.Delete))
  )(_ => None)
)

val EmptyVerbConstraints: WriteConstraintSet = WriteConstraintSet(
  WriteConstraint.on[Booking](ruleId = "empty-verbs", code = "EMPTY_VERBS", verbs = Set.empty)(_ =>
    None
  )
)

val MixedFieldConstraints: WriteConstraintSet = WriteConstraintSet(
  WriteConstraint.on[Booking](
    ruleId = "mixed-fields",
    code = "MIXED_FIELDS",
    fields = Set("startsAt", extraField)
  )(_ => None)
)

val SplatConstraints: WriteConstraintSet = WriteConstraintSet(List(referencedConstraint)*)

val EmptyConstraints: WriteConstraintSet = WriteConstraintSet.empty

def helperConstraints(): WriteConstraintSet = WriteConstraintSet()

val DelegatedConstraints: WriteConstraintSet = helperConstraints()
"""

  private val appMainSource =
    """package app

import marcel.rules.*

object AppMain:
  def writeConstraints: WriteConstraintSet = BookingWriteConstraints
"""

  private lazy val actual: AppContractSnapshot =
    AppWorkspace.inspect("marcel-write-constraint-surface", Platform.Jvm)(
      "shared/access.scala" -> AppWorkspace.accessStub,
      "shared/WriteConstraints.scala" -> AppWorkspace.writeConstraintStub,
      "shared/App.scala" -> entitySource,
      "jvm/BookingWriteConstraints.scala" -> constraintSource,
      "jvm/Issues.scala" -> issueSource,
      "jvm/AppMain.scala" -> appMainSource
    )

  private def messages: List[String] = actual.writeConstraintIssues.map(_.message)

  private def reported(fragment: String): Int = messages.count(_.contains(fragment))

  test("constraints come from resolved WriteConstraint.on calls, in declaration order") {
    assertEquals(
      actual.writeConstraints.map(value =>
        (
          value.ruleId,
          value.code,
          value.entityRef,
          value.verbs.map(_.wireName),
          value.fields,
          value.registered
        )
      ),
      List(
        (
          "booking-hours",
          "OUTSIDE_BUSINESS_HOURS",
          "Booking",
          List("create", "update"),
          List("startsAt"),
          true
        ),
        (
          "professional-compatibility",
          "INCOMPATIBLE_PROFESSIONAL",
          "Booking",
          List("update"),
          List("professionalId"),
          true
        ),
        ("always-on", "ALWAYS", "Booking", List("create", "update", "delete"), Nil, true),
        (
          "cancel-window",
          "CANCEL_WINDOW_CLOSED",
          "Booking",
          List("create", "update", "delete"),
          Nil,
          true
        ),
        (
          "fields-only",
          "FIELDS_ONLY",
          "Booking",
          List("create", "update", "delete"),
          List("startsAt"),
          true
        ),
        (
          "deduplicated",
          "DEDUPLICATED",
          "Booking",
          List("create", "update"),
          List("startsAt"),
          true
        ),
        ("delete-only", "DELETE_ONLY", "Booking", List("delete"), Nil, true),
        ("spare", "SPARE", "Booking", List("create", "update", "delete"), Nil, false),
        ("mixed-inline", "MIXED", "Booking", List("create", "update", "delete"), Nil, false)
      )
    )
    assertEquals(
      actual.writeConstraints.find(_.ruleId == "always-on").map(_.verbs),
      Some(FrameworkTypes.DefaultMutationVerbs)
    )
  }

  test("a declaration in a comment, a string or a predicate is not a constraint") {
    val ruleIds = actual.writeConstraints.map(_.ruleId)
    List("commented", "string-ghost", "predicate-shadow", "referenced").foreach(ruleId =>
      assert(!ruleIds.contains(ruleId), s"'$ruleId' leaked into $ruleIds")
    )
    assertEquals(reported("predicate-shadow"), 0)
  }

  test("a set is normalizable only when every entry is an inline literal declaration") {
    assertEquals(
      reported(
        "write constraint set 'ComposedConstraints' is non-normalizable: inline literal " +
          "WriteConstraint.on declarations are required"
      ),
      1
    )
    assertEquals(reported("write constraint set 'MixedConstraints' is non-normalizable"), 1)
    assert(actual.writeConstraints.map(_.ruleId).contains("mixed-inline"))
  }

  test("a block the author wrote is code, not an inline declaration") {
    List("BlockLocalConstraints", "SideEffectConstraints").foreach(name =>
      assertEquals(reported(s"write constraint set '$name' is non-normalizable"), 1, name)
    )
    List("block-local", "side-effect").foreach(ruleId =>
      assert(!actual.writeConstraints.map(_.ruleId).contains(ruleId), ruleId)
    )
    assertEquals(
      actual.writeConstraints
        .find(_.ruleId == "professional-compatibility")
        .map(value => (value.verbs.map(_.wireName), value.fields)),
      Some((List("update"), List("professionalId")))
    )
  }

  test("ruleId and code must be named literals") {
    assertEquals(
      reported("WriteConstraint.on requires literal named ruleId and code arguments"),
      2
    )
    List("COMPUTED", "POSITIONAL").foreach(code =>
      assert(!actual.writeConstraints.map(_.code).contains(code), code)
    )
  }

  test("composed set metadata is refused instead of truncated") {
    assertEquals(reported("WriteConstraint.on verbs must be a single literal Set(...) argument"), 1)
    assertEquals(
      reported("WriteConstraint.on verbs requires one literal Set(...) or Set.empty argument"),
      1
    )
    List("composed-verbs", "indirect-verbs").foreach(ruleId =>
      assert(!actual.writeConstraints.map(_.ruleId).contains(ruleId), ruleId)
    )
  }

  test("set elements must each be literal, and empty verbs are refused") {
    assertEquals(
      reported("WriteConstraint.on verbs elements must each be a literal MutationVerb value"),
      2
    )
    assertEquals(
      reported("WriteConstraint.on verbs requires at least one literal MutationVerb value"),
      1
    )
    assertEquals(
      reported("WriteConstraint.on fields elements must each be a string literal"),
      1
    )
    assertEquals(actual.writeConstraints.find(_.ruleId == "delete-only").map(_.fields), Some(Nil))
    assertEquals(
      actual.writeConstraints
        .find(_.ruleId == "deduplicated")
        .map(value => (value.verbs.map(_.wireName), value.fields)),
      Some((List("create", "update"), List("startsAt")))
    )
  }

  test("a set must be a literal WriteConstraintSet(...) with a literal entry list") {
    List("hostedConstraints", "EmptyConstraints", "DelegatedConstraints").foreach(name =>
      assertEquals(
        reported(s"write constraint set '$name' must be a literal WriteConstraintSet(...) value"),
        1,
        name
      )
    )
    assertEquals(
      reported("write constraint set 'SplatConstraints' has an uninspectable literal body"),
      1
    )
    assertEquals(reported("helperConstraints"), 0)
  }

  test("an aliased set type is a set, an Option of one is not, and AppMain registers by symbol") {
    val aliasedSource =
      """package app

import marcel.rules.*

type Constraints = WriteConstraintSet

val AliasedConstraints: Constraints = WriteConstraintSet(
  WriteConstraint.on[Booking](ruleId = "aliased", code = "ALIASED")(_ => None)
)

val MaybeConstraints: Option[WriteConstraintSet] = Some(AliasedConstraints)
"""
    val aliasedMain =
      """package app

import marcel.rules.*

object AppMain:
  def writeConstraints: WriteConstraintSet = AliasedConstraints
"""
    val aliased = AppWorkspace.inspect("marcel-write-constraint-surface-alias", Platform.Jvm)(
      "shared/access.scala" -> AppWorkspace.accessStub,
      "shared/WriteConstraints.scala" -> AppWorkspace.writeConstraintStub,
      "shared/App.scala" -> entitySource,
      "jvm/Aliased.scala" -> aliasedSource,
      "jvm/AppMain.scala" -> aliasedMain
    )
    assertEquals(
      aliased.writeConstraintSets.map(set => set.name -> set.registered),
      List("AliasedConstraints" -> true)
    )
    assertEquals(
      aliased.writeConstraints.map(rule => rule.ruleId -> rule.registered),
      List("aliased" -> true)
    )
    assertEquals(aliased.writeConstraintIssues, Nil)
  }

  test("parameters and locals of a set type are never declared sets") {
    val wiringSource =
      """package app

import marcel.rules.*

object ConstraintWiring:
  def install(installed: WriteConstraintSet): Int =
    val local: WriteConstraintSet = installed
    if local == installed then 1 else 0
"""
    val wiring = AppWorkspace.inspect("marcel-write-constraint-surface-wiring", Platform.Jvm)(
      "shared/access.scala" -> AppWorkspace.accessStub,
      "shared/WriteConstraints.scala" -> AppWorkspace.writeConstraintStub,
      "shared/App.scala" -> entitySource,
      "jvm/ConstraintWiring.scala" -> wiringSource
    )
    assertEquals(wiring.writeConstraintSets, Nil)
    assertEquals(wiring.writeConstraintIssues, Nil)
  }

  test("inspector faults are ordered by file and line") {
    val stubWithoutCode = AppWorkspace.writeConstraintStub
      .replace("      code: String,\n", "")
      .replace("WriteConstraintMetadata(ruleId, code,", "WriteConstraintMetadata(ruleId, ruleId,")
    // Each file's object sorts the other way, so TASTy reading order is reversed.
    def setSource(objectName: String, padding: Int): String =
      s"package app\n\nimport marcel.rules.*\n" + "\n" * padding + s"object $objectName:\n" +
        s"  val constraints: WriteConstraintSet = WriteConstraintSet(\n" +
        s"    WriteConstraint.on[Booking](ruleId = \"$objectName\")(_ => None)\n  )\n"
    val root = AppWorkspace.fixture("marcel-write-constraint-faults", Platform.Jvm)(
      "shared/access.scala" -> AppWorkspace.accessStub,
      "shared/WriteConstraints.scala" -> stubWithoutCode,
      "shared/App.scala" -> entitySource,
      "jvm/Zebra.scala" -> setSource("Alpha", 1),
      "jvm/Apple.scala" -> setSource("Zulu", 4)
    )
    val faults = AppInspection.inspectJvmPlatform(root) match
      case Left(InspectionFailure.UndecodableCalls(_, _, found)) => found.toList
      case other => fail(s"expected undecodable calls, got $other")
    assertEquals(
      faults,
      List("jvm/Apple.scala" -> 10, "jvm/Zebra.scala" -> 7).map((file, line) =>
        InspectorFault(
          CallDecodeError.NotDeclared(FrameworkTypes.WriteConstraintCode),
          SourceLocation(file, line)
        )
      )
    )
  }

  test("every declared set is inventoried, registration comes from AppMain by symbol") {
    val registered = actual.writeConstraintSets.filter(_.registered).map(_.name)
    assertEquals(registered, List("BookingWriteConstraints"))
    assert(
      actual.writeConstraintSets.map(_.name).contains("SpareWriteConstraints"),
      actual.writeConstraintSets.map(_.name).toString
    )
    assertEquals(
      actual.writeConstraints.filter(_.registered).map(_.ruleId).toSet,
      Set(
        "booking-hours",
        "professional-compatibility",
        "always-on",
        "cancel-window",
        "fields-only",
        "deduplicated",
        "delete-only"
      )
    )
  }

  test("write constraints live under jvm/, so the Scala.js build neither adds nor repeats one") {
    val actualJs = AppWorkspace.inspect("marcel-write-constraint-surface-js", Platform.ScalaJs)(
      "shared/access.scala" -> AppWorkspace.accessStub,
      "shared/WriteConstraints.scala" -> AppWorkspace.writeConstraintStub,
      "shared/App.scala" -> entitySource
    )
    assert(actual.writeConstraints.forall(value => SourceRoot.Jvm.contains(value.source)))
    assertEquals(actualJs.writeConstraints, Nil)
    val combined = SourceRootOwnership.combine(actual, actualJs)
    assertEquals(combined.writeConstraints, actual.writeConstraints)
    assertEquals(combined.writeConstraintSets, actual.writeConstraintSets)
    assertEquals(combined.entities, actual.entities)
  }
