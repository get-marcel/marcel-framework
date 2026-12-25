package marcel.cli.inspection.tasty

import marcel.cli.compile.*
import marcel.cli.inspection.*
import marcel.cli.report.*
import munit.FunSuite

import scala.quoted.Quotes
import scala.tasty.inspector.{Inspector, Tasty, TastyInspector}

/** Reads each probed call through FrameworkCall and pins what it decodes. */
class FrameworkCallSpec extends FunSuite:

  private final case class Reading(
      callee: String,
      peeledCallee: String,
      isDirectCall: Boolean,
      typeArguments: List[String],
      isMake: Boolean,
      isBuilderMember: Boolean,
      form: Option[String],
      arguments: List[String],
      receiver: Option[String],
      positionStart: Int,
      name: Either[CallDecodeError, String],
      constantName: Either[CallDecodeError, Option[String]],
      namedLabel: Either[CallDecodeError, String],
      inlineName: Option[Either[CallDecodeError, String]],
      count: Either[CallDecodeError, String],
      optionalCount: Either[CallDecodeError, Option[String]],
      mode: Either[CallDecodeError, Option[String]],
      modeCase: Either[CallDecodeError, String],
      modeCaseName: Option[String],
      lambdaParameters: Option[List[String]],
      inner: Either[CallDecodeError, Option[String]],
      argumentCallees: List[Option[String]],
      nestedName: Option[Either[CallDecodeError, String]],
      boundNames: List[String],
      elements: Option[Int],
      writtenVarargs: Option[Int],
      resultReferenced: Option[String],
      receiverCallee: Option[String],
      collected: List[String],
      literals: List[String],
      hasAlphaLiteral: Boolean,
      hasMakeCall: Boolean,
      headSecond: Option[Either[CallDecodeError, String]],
      ownArguments: Map[String, Option[String]],
      foreignArgument: Option[String]
  )

  private lazy val readings: Map[String, Reading] =
    AppWorkspace.compiled("framework-call", Platform.Jvm)(
      "shared/Dsl.scala" -> dslSource,
      "jvm/Probes.scala" -> probesSource
    ) { output =>
      val reader = ProbeReader()
      val inspected = TastyInspector.inspectAllTastyFiles(
        output.tastyFiles.map(_.toString),
        Nil,
        output.classpath.map(_.toString)
      )(reader)
      assert(inspected, "TASTy inspection of the FrameworkCall fixture failed")
      reader.readings
    }

  private val faultSource = SourceLocation("jvm/Probes.scala", 7)

  private def make(name: String): FrameworkParameter =
    FrameworkMethod("app.Dsl.make").parameter(name)

  private val pickMode = FrameworkMethod("app.Dsl.pick").parameter("mode")

  private val pickCount = FrameworkMethod("app.Dsl.pick").parameter("count")

  private def reading(label: String): Reading =
    readings.getOrElse(label, fail(s"the fixture recorded no probe labelled '$label'"))

  test("a positional argument is read by its parameter's name") {
    val found = reading("positional")
    assertEquals(found.callee, "app.Dsl.make")
    assertEquals(found.name, Right("alpha"))
    assertEquals(found.count, Right("2"))
    assertEquals(found.arguments, List("\"alpha\"", "2", "\"beta\""))
    assertEquals(found.positionStart, probesSource.indexOf("Dsl.make(\"alpha\", 2, \"beta\")"))
  }

  test("isOneOf and formIn match the full name the compiler spells, app.Dsl$.make") {
    assert(reading("positional").isMake)
    assert(!reading("typed").isMake)
    assertEquals(reading("named").form, Some("make"))
    assertEquals(reading("case").form, None)
  }

  test("isMemberOf matches the class that declares the callee") {
    assert(reading("typed").isBuilderMember)
    assert(!reading("positional").isBuilderMember)
  }

  test("named arguments are read by name in any order") {
    assertEquals(reading("named").name, Right("alpha"))
    assertEquals(reading("named").namedLabel, Right("beta"))
    assertEquals(reading("reordered").name, Right("alpha"))
    assertEquals(reading("reordered").namedLabel, Right("beta"))
  }

  test("impure reordered named arguments are read through the vals the compiler lifts") {
    val found = reading("lifted")
    assertEquals(found.callee, "app.Dsl.make")
    assertEquals(found.name, Right("alpha"))
    assertEquals(found.namedLabel, Left(CallDecodeError.NotStringLiteral(make("label"))))
    assertEquals(found.count, Left(CallDecodeError.Omitted(make("count"))))
    assertEquals(found.arguments, List("\"alpha\"", "app.Dsl.make$default$2", "seed.trim()"))
  }

  test("a receiver the compiler lifts is read as its resolved value") {
    val found = reading("lifted-receiver")
    assertEquals(found.receiverCallee, Some("app.Dsl.builder"))
    assert(found.receiver.exists(_.contains("builder(1)")), found.receiver.toString)
  }

  test("TASTy keeps an inline call unexpanded, read by the inline method's parameters") {
    assertEquals(reading("inline").callee, "app.Dsl.inlineMake")
    assertEquals(reading("inline").name, Right("alpha"))
  }

  test("a transparent inline call is read through its expansion and argument proxies") {
    assertEquals(reading("transparent").peeledCallee, "app.Dsl.make")
    assertEquals(reading("transparent").name, Right("alpha"))
    val lifted = reading("transparent-lifted")
    assertEquals(lifted.callee, "app.Dsl.make")
    assertEquals(lifted.arguments.headOption, Some("seed.trim()"))
    assertEquals(lifted.name, Left(CallDecodeError.NotStringLiteral(make("name"))))
  }

  test("of stops at author statements; resultOf reads the call the block ends in") {
    assert(reading("positional").isDirectCall)
    val found = reading("after-statements")
    assert(!found.isDirectCall)
    assertEquals(found.callee, "app.Dsl.wrap")
    assertEquals(found.arguments, List("local"))
  }

  test("of reads past imports, which cannot change the call a block ends in") {
    val found = reading("imported")
    assert(found.isDirectCall)
    assertEquals(found.modeCase, Right("fast"))
  }

  test("argumentCall reads an argument's call through the outer call's inline bindings") {
    assertEquals(reading("nested").nestedName, Some(Right("\"inner\"")))
    assertEquals(reading("transparent-nested").nestedName, Some(Right("seed.trim()")))
  }

  test("an argument that is an inline call is read through its own bindings") {
    val found = reading("transparent-argument")
    assertEquals(found.nestedName, Some(Right("seed.trim()")))
    assertEquals(found.argumentCallees, List(Some("app.Dsl.make")))
    assertEquals(reading("positional").argumentCallees, List(None, None, None))
  }

  test("an inline call is read through its bindings, which the call keeps") {
    val returning = reading("returning-binding")
    assert(returning.isDirectCall)
    assertEquals(returning.name, Right("alpha"))
    assertEquals(returning.boundNames, List("ignored$proxy1"))
    val reordered = reading("reordered-returning")
    assertEquals(reordered.name, Right("alpha"))
    assertEquals(reordered.boundNames, List("ignored$1"))
    assertEquals(reading("by-name-binding").boundNames, List("action$proxy1"))
    assertEquals(reading("imported").boundNames, Nil)
    assertEquals(reading("positional").boundNames, Nil)
  }

  test("a bare reference is a call without arguments") {
    val found = reading("bare")
    assertEquals(found.callee, "app.Dsl.Plain")
    assertEquals(found.arguments, Nil)
    assertEquals(found.receiverCallee, Some("app.Dsl"))
  }

  test("a parameter left to its default is Omitted, not a value") {
    assertEquals(reading("defaulted").count, Left(CallDecodeError.Omitted(make("count"))))
    assertEquals(reading("defaulted").namedLabel, Left(CallDecodeError.Omitted(make("label"))))
  }

  test("optionalArgument reads a defaulted parameter as None and a written one as its value") {
    assertEquals(reading("defaulted").optionalCount, Right(None))
    assertEquals(reading("positional").optionalCount, Right(Some("2")))
    assertEquals(reading("case").optionalCount, Left(CallDecodeError.NotDeclared(pickCount)))
  }

  test("enumCaseName names an enum case the term refers to, and nothing computed") {
    assertEquals(reading("case").modeCaseName, Some("Fast"))
    assertEquals(reading("computed-case").modeCaseName, None)
  }

  test("a parameter the callee does not declare is NotDeclared") {
    assertEquals(reading("positional").mode, Left(CallDecodeError.NotDeclared(make("mode"))))
  }

  test("a declared parameter in an argument list the call did not write is NotSupplied") {
    val second = FrameworkMethod("app.Dsl.curried").parameter("second")
    assertEquals(reading("curried").headSecond, Some(Left(CallDecodeError.NotSupplied(second))))
  }

  test("reading a parameter of another method is a programmer error") {
    assertEquals(reading("positional").inlineName, None)
    assertEquals(reading("inline").inlineName, Some(Right("alpha")))
  }

  test("argumentFor reads what a call writes for its callee's own parameter, by position or name") {
    assertEquals(
      reading("positional").ownArguments,
      Map("name" -> Some("\"alpha\""), "count" -> Some("2"), "label" -> Some("\"beta\""))
    )
    assertEquals(
      reading("reordered").ownArguments.removed("count"),
      Map("name" -> Some("\"alpha\""), "label" -> Some("\"beta\""))
    )
    assertEquals(
      reading("curried").ownArguments,
      Map("first" -> Some("\"a\""), "second" -> Some("\"b\""))
    )
  }

  test("argumentFor reads nothing for another method's parameter") {
    assertEquals(reading("positional").foreignArgument, None)
  }

  test("a positional argument is not a named one") {
    assertEquals(reading("positional").namedLabel, Left(CallDecodeError.Positional(make("label"))))
  }

  test("a computed string is not a literal, and a constant reference is only a constant") {
    assertEquals(reading("computed").name, Left(CallDecodeError.NotStringLiteral(make("name"))))
    assertEquals(reading("constant").name, Left(CallDecodeError.NotStringLiteral(make("name"))))
    assertEquals(reading("constant").constantName, Right(Some("constant")))
    assertEquals(reading("computed").constantName, Right(None))
  }

  test("an enum case argument is read as its resolved symbol") {
    assertEquals(reading("case").mode, Right(Some("app.Mode.Fast")))
  }

  test("enumCase decodes a known case and names an unknown or computed one") {
    assertEquals(reading("case").modeCase, Right("fast"))
    assertEquals(
      reading("unknown-case").modeCase,
      Left(CallDecodeError.UnknownCase(pickMode, "app.Mode.Slow"))
    )
    assertEquals(reading("computed-case").modeCase, Left(CallDecodeError.NotReference(pickMode)))
    assertEquals(reading("positional").modeCase, Left(CallDecodeError.NotDeclared(make("mode"))))
  }

  test("a nested call is read as a call of its own") {
    assertEquals(reading("nested").inner, Right(Some("app.Dsl.make")))
    assertEquals(reading("positional").inner, Left(CallDecodeError.NotDeclared(make("inner"))))
  }

  test("lambda reads a closure argument's definition, past author statements, and nothing else") {
    assertEquals(reading("lambda").lambdaParameters, Some(List("row")))
    assertEquals(reading("block-lambda").lambdaParameters, Some(List("row")))
    assertEquals(reading("positional").lambdaParameters, None)
  }

  test("a literal vararg list exposes its elements") {
    assertEquals(reading("varargs").elements, Some(2))
    assertEquals(reading("positional").elements, None)
  }

  test("varargElements reads a written vararg list through its ascription, and nothing else") {
    assertEquals(reading("varargs").writtenVarargs, Some(2))
    assertEquals(reading("positional").writtenVarargs, None)
  }

  test("resultReference reads past author statements, never through a local val") {
    assertEquals(reading("case").resultReferenced, Some("app.Mode.Fast"))
    assertEquals(reading("block-case").resultReferenced, Some("app.Mode.Fast"))
    assertNotEquals(reading("aliased-case").resultReferenced, Some("app.Mode.Fast"))
    assertEquals(reading("computed-case").resultReferenced, None)
  }

  test("type arguments and the receiver call are kept") {
    val found = reading("typed")
    assertEquals(found.typeArguments, List("Mode"))
    assertEquals(found.receiverCallee, Some("app.Dsl.builder"))
  }

  test("TreeSearch collects in visit order and reads string literals in source order") {
    assertEquals(reading("reordered").collected, List("alpha", "beta"))
    assertEquals(reading("positional").literals, List("alpha", "beta"))
    assertEquals(reading("reordered").literals, List("beta", "alpha"))
    assertEquals(reading("nested").literals, List("inner"))
  }

  test("CallOutcomes splits outcomes into values, app issues and faults, each in order") {
    val fault = InspectorFault(CallDecodeError.NotDeclared(make("mode")), faultSource)
    val outcomes: List[Either[CallFailure[Int], String]] = List(
      Right("first"),
      Left(CallFailure.AppIssue(3, "not literal")),
      Left(CallFailure.Fault(fault)),
      Right("second"),
      Left(CallFailure.AppIssue(9, "not named"))
    )
    assertEquals(
      CallOutcomes.of(outcomes)((position, message) => s"$position:$message"),
      CallOutcomes(List("first", "second"), List("3:not literal", "9:not named"), List(fault))
    )
  }

  test("TreeSearch finds a mentioned literal anywhere below the root") {
    assert(reading("positional").hasAlphaLiteral)
    assert(!reading("nested").hasAlphaLiteral)
  }

  test("TreeSearch finds a matching call at the root or nested below it") {
    assert(reading("positional").hasMakeCall)
    assert(reading("nested").hasMakeCall)
    assert(!reading("case").hasMakeCall)
  }

  private val dslSource =
    """package app

enum Mode:
  case Fast, Slow

final class Builder:
  def finish[A](value: String): Int = 0
  def pair(first: String, second: String): Int = 0

object Dsl:
  inline val Constant = "constant"
  val Plain: String = "plain"
  def make(name: String, count: Int = 3, label: String = "x"): Int = 0
  inline def inlineMake(name: String): Int = make(name, 1)
  transparent inline def transparentMake(name: String): Int = make(name, 1)
  transparent inline def transparentNest(name: String): Int = wrap(make(name))
  transparent inline def ignoring(@scala.annotation.unused ignored: Unit): Int = make("alpha")
  transparent inline def ignoringNamed(@scala.annotation.unused ignored: Unit, name: String): Int =
    make(name)
  transparent inline def deferring(action: => Unit): Int = select(row => { action; action; row })
  def pick(mode: Mode): Int = 0
  def wrap(inner: Int): Int = 0
  def many(values: String*): Int = 0
  def select(selector: String => String): Int = 0
  def builder(seed: Int): Builder = Builder()
  def curried(first: String)(second: String): Int = 0

object Probe:
  def record(label: String, value: Any): Unit = ()
"""

  private val probesSource =
    """package app

import scala.util.boundary

object Probes:
  def run(seed: String): Unit = boundary:
    Probe.record("positional", Dsl.make("alpha", 2, "beta"))
    Probe.record("named", Dsl.make(name = "alpha", label = "beta"))
    Probe.record("reordered", Dsl.make(label = "beta", name = "alpha"))
    Probe.record("lifted", Dsl.make(label = seed.trim, name = "alpha"))
    Probe.record("defaulted", Dsl.make("alpha"))
    Probe.record("computed", Dsl.make("al".concat("pha")))
    Probe.record("constant", Dsl.make(Dsl.Constant))
    Probe.record("inline", Dsl.inlineMake("alpha"))
    Probe.record("transparent", Dsl.transparentMake("alpha"))
    Probe.record("transparent-lifted", Dsl.transparentMake(seed.trim))
    Probe.record("case", Dsl.pick(Mode.Fast))
    Probe.record("unknown-case", Dsl.pick(Mode.Slow))
    Probe.record("computed-case", Dsl.pick(Mode.valueOf(seed)))
    Probe.record("block-case", Dsl.pick { require(seed.nonEmpty); Mode.Fast })
    Probe.record("aliased-case", Dsl.pick { val chosen = Mode.Fast; chosen })
    Probe.record("nested", Dsl.wrap(Dsl.make("inner")))
    Probe.record("varargs", Dsl.many("a", "b"))
    Probe.record("lambda", Dsl.select(row => row.trim))
    Probe.record("block-lambda", Dsl.select { val suffix = "!"; row => row.trim + suffix })
    Probe.record("typed", Dsl.builder(1).finish[Mode]("done"))
    Probe.record("lifted-receiver", Dsl.builder(1).pair(second = seed.trim, first = "one"))
    Probe.record("bare", Dsl.Plain)
    Probe.record("after-statements", { val local = seed.length; Dsl.wrap(local) })
    Probe.record("curried", Dsl.curried("a")("b"))
    Probe.record("transparent-nested", Dsl.transparentNest(seed.trim))
    Probe.record("imported", { import Mode.Fast; Dsl.pick(Fast) })
    Probe.record("transparent-argument", Dsl.wrap(Dsl.transparentMake(seed.trim)))
    Probe.record("returning-binding", Dsl.ignoring(if seed.isEmpty then boundary.break(()) else ()))
    Probe.record(
      "reordered-returning",
      Dsl.ignoringNamed(name = "alpha", ignored = if seed.isEmpty then boundary.break(()) else ())
    )
    Probe.record("by-name-binding", Dsl.deferring(if seed.isEmpty then boundary.break(()) else ()))
"""

  private final class ProbeReader extends Inspector:
    // Inspector.inspect returns Unit, so the readings can only be kept here.
    private var recorded: Map[String, Reading] = Map.empty

    def readings: Map[String, Reading] = recorded

    def inspect(using quotes: Quotes)(tastys: List[Tasty[quotes.type]]): Unit =
      import quotes.reflect.*

      def plain(symbol: Symbol): String = FrameworkMethod(symbol.fullName).fullName

      def stringLiterals(tree: Tree): List[String] = tree match
        case Literal(StringConstant(value)) => List(value)
        case _ => Nil

      def headCall(call: FrameworkCall[quotes.type]): Option[FrameworkCall[quotes.type]] =
        call.term match
          case Apply(function, _) => FrameworkCall.of(function)
          case _ => None

      def writtenVarargs(call: FrameworkCall[quotes.type]): Option[Int] =
        call.term match
          case Apply(_, firstArgument :: _) =>
            FrameworkCall.varargElements(firstArgument).map(_.size)
          case _ => None

      def read(written: Term, call: FrameworkCall[quotes.type], foreign: Symbol): Reading =
        def own(name: String): FrameworkParameter = call.method.parameter(name)
        Reading(
          callee = plain(call.callee),
          peeledCallee = plain(FrameworkCall.value(written).symbol),
          isDirectCall = FrameworkCall.of(written).isDefined,
          typeArguments = call.typeArguments.map(_.typeSymbol.name),
          isMake = call.isOneOf(Set("app.Dsl$.make")),
          isBuilderMember = call.isMemberOf(Set("app.Builder")),
          form = call.formIn(Map("app.Dsl$.make" -> "make")),
          arguments = call.arguments.map(_.show),
          receiver = call.receiver.map(_.show),
          positionStart = call.position.start,
          name = call.stringLiteral(own("name")),
          constantName = call.argument(own("name")).map(FrameworkCall.stringConstant(_)),
          namedLabel = call
            .namedArgument(own("label"))
            .flatMap(value =>
              FrameworkCall
                .stringLiteral(value)
                .toRight(CallDecodeError.NotStringLiteral(own("label")))
            ),
          inlineName = scala.util
            .Try(call.stringLiteral(FrameworkMethod("app.Dsl.inlineMake").parameter("name")))
            .toOption,
          count = call.argument(own("count")).map(_.show),
          optionalCount = call.optionalArgument(own("count")).map(_.map(_.show)),
          mode = call.argument(own("mode")).map(FrameworkCall.reference(_).map(plain)),
          modeCaseName = call.argument(own("mode")).toOption.flatMap(FrameworkCall.enumCaseName(_)),
          modeCase = call
            .enumCase(own("mode"), Map("app.Mode.Fast" -> "fast", "app.Mode$.Fast" -> "fast"))
            .left
            .map {
              case CallDecodeError.UnknownCase(parameter, symbol) =>
                CallDecodeError.UnknownCase(parameter, symbol.replace("$", ""))
              case other => other
            },
          inner =
            call.argument(own("inner")).map(FrameworkCall.of(_).map(found => plain(found.callee))),
          argumentCallees = call.argumentCalls.map(_.map(found => plain(found.callee))),
          nestedName = call
            .argumentCall(own("inner"))
            .toOption
            .flatten
            .map(nested => nested.argument(nested.method.parameter("name")).map(_.show)),
          boundNames = call.bindings.collect { case definition: Definition => definition.name },
          lambdaParameters = call.arguments.headOption
            .flatMap(FrameworkCall.lambda(_))
            .map(_.termParamss.flatMap(_.params.map(_.name))),
          elements = call.literalElements.map(_.size),
          writtenVarargs = writtenVarargs(call),
          resultReferenced =
            call.arguments.headOption.flatMap(FrameworkCall.resultReference(_)).map(plain),
          receiverCallee = call.receiverCall.map(found => plain(found.callee)),
          collected = TreeSearch.collect(call.term)(stringLiterals),
          literals = TreeSearch.inSourceOrder(call.term)(stringLiterals(_).headOption),
          hasAlphaLiteral = TreeSearch.hasMatch(call.term)(stringLiterals(_).contains("alpha")),
          hasMakeCall =
            TreeSearch.hasCall(call.term)(found => plain(found.callee) == "app.Dsl.make"),
          headSecond =
            headCall(call).map(head => head.stringLiteral(head.method.parameter("second"))),
          ownArguments = call.callee.paramSymss
            .filterNot(_.exists(_.isTypeParam))
            .flatten
            .map(parameter => parameter.name -> call.argumentFor(parameter).map(_.show))
            .toMap,
          foreignArgument = call.argumentFor(foreign).map(_.show)
        )

      val found = tastys.flatMap(tasty =>
        TreeSearch.collect(tasty.ast) {
          case Apply(function, List(label, value))
              if plain(function.symbol) == "app.Probe.record" =>
            FrameworkCall
              .stringLiteral(label)
              .zip(
                FrameworkCall
                  .resultOf(value)
                  .map(read(value, _, function.symbol.paramSymss.flatten.head))
              )
              .toList
          case _ => Nil
        }
      )
      recorded = recorded ++ found
