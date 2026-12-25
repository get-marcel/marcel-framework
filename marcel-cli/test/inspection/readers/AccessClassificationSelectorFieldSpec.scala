package marcel.cli.inspection.readers

import marcel.cli.compile.*
import marcel.cli.inspection.*
import munit.FunSuite

import scala.collection.mutable
import scala.quoted.Quotes
import scala.tasty.inspector.{Inspector, Tasty, TastyInspector}

/** Covers selector-field extraction from compiled lambdas. */
class AccessClassificationSelectorFieldSpec extends FunSuite:

  private lazy val selectedFields: Map[String, Option[String]] =
    AppWorkspace.compiled("selector-field", Platform.Jvm)(
      "shared/probe.scala" -> probeSource,
      "jvm/probes.scala" -> probeCallsSource
    ) { output =>
      val collector = SelectorCollector()
      val inspected = TastyInspector.inspectAllTastyFiles(
        output.tastyFiles.map(_.toString),
        Nil,
        output.classpath.map(_.toString)
      )(collector)
      assert(inspected, "TASTy inspection of the selector fixture failed")
      collector.selected.toMap
    }

  private def selected(label: String): Option[String] =
    selectedFields.getOrElse(label, fail(s"the fixture recorded no probe labelled '$label'"))

  test("a placeholder selector names the field it reads") {
    assertEquals(selected("placeholder"), Some("token"))
  }

  test("a named-parameter lambda names the same field as the placeholder form") {
    assertEquals(selected("named-parameter"), Some("token"))
  }

  test("a typed-parameter lambda is read through its type ascription") {
    assertEquals(selected("typed-parameter"), Some("token"))
  }

  test("a chained selection names the FIRST hop, which is the argument the contract records") {
    assertEquals(selected("chained-selection"), Some("owner"))
  }

  test("a method call on a field still names the field, not the method") {
    assertEquals(selected("method-on-field"), Some("token"))
  }

  test("a named call site is read through the NamedArg wrapper") {
    assertEquals(selected("named-call-site"), Some("token"))
  }

  test("a multi-statement lambda body is read through its block") {
    assertEquals(selected("block-body"), Some("token"))
  }

  test("an enum-valued field is named like any other, which is how a status field is found") {
    assertEquals(selected("enum-field"), Some("status"))
  }

  test("a lambda that returns a constant names no field") {
    assertEquals(selected("constant-body"), None)
  }

  test("a lambda that returns its own parameter names no field") {
    assertEquals(selected("identity-body"), None)
  }

  test("a term that is not a lambda at all names no field") {
    assertEquals(selected("not-a-lambda"), None)
  }

  private val probeSource =
    """package app

enum Status:
  case Confirmed, Cancelled

final case class Owner(email: String)

final case class Booking(token: String, status: Status, owner: Owner)

object Probe:
  def record[A](label: String, selector: A => Any): Unit = ()
"""

  private val probeCallsSource =
    """package app

object Probes:
  val identity: Booking => Any = (booking: Booking) => booking

  def run(): Unit =
    Probe.record[Booking]("placeholder", _.token)
    Probe.record[Booking]("named-parameter", booking => booking.token)
    Probe.record[Booking]("typed-parameter", (booking: Booking) => booking.token)
    Probe.record[Booking]("chained-selection", _.owner.email)
    Probe.record[Booking]("method-on-field", _.token.trim)
    Probe.record[Booking](label = "named-call-site", selector = _.token)
    Probe.record[Booking](
      "block-body",
      booking =>
        val unusedPrefix = "seen"
        booking.token
    )
    Probe.record[Booking]("enum-field", _.status)
    Probe.record[Booking]("constant-body", _ => "constant")
    Probe.record[Booking]("identity-body", booking => booking)
    Probe.record[Booking]("not-a-lambda", identity)
"""

  /** Maps each probe label to its selector field. */
  private final class SelectorCollector extends Inspector:
    val selected: mutable.LinkedHashMap[String, Option[String]] = mutable.LinkedHashMap.empty

    def inspect(using quotes: Quotes)(tastys: List[Tasty[quotes.type]]): Unit =
      import quotes.reflect.*

      def calledSymbol(term: Term): Symbol =
        term match
          case Apply(function, _) => calledSymbol(function)
          case TypeApply(function, _) => calledSymbol(function)
          case other => other.symbol

      def labelOf(term: Term): Option[String] =
        term match
          case NamedArg(_, expression) => labelOf(expression)
          case Literal(StringConstant(value)) => Some(value)
          case _ => None

      val probeForms = Set("app.Probe.record", "app.Probe$.record")

      object traverser extends TreeTraverser:
        override def traverseTree(node: Tree)(owner: Symbol): Unit =
          node match
            case call: Apply if probeForms(calledSymbol(call).fullName) =>
              call.args match
                case List(label, selector) =>
                  labelOf(label).foreach(name =>
                    selected(name) = AccessClassification.selectorField(using quotes)(selector)
                  )
                case _ => ()
            case _ => ()
          super.traverseTree(node)(owner)

      tastys.foreach(tasty => traverser.traverseTree(tasty.ast)(Symbol.spliceOwner))
