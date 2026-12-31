package marcel.cli.inspection.tasty

import marcel.cli.compile.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import marcel.cli.workspace.*
import munit.FunSuite

import scala.quoted.Quotes
import scala.tasty.inspector.TastyInspector

import java.nio.file.Path

/** Pins the definitions, applications and framework symbols a pass reads. */
class WorkspaceTastySpec extends FunSuite:

  private final case class Facts(
      definitions: List[(String, SourceRoot, Int)] = Nil,
      memberNames: List[String] = Nil,
      entities: List[String] = Nil,
      entityArguments: List[String] = Nil,
      effectHandlers: List[String] = Nil,
      markerTypes: List[String] = Nil,
      applicationOwners: List[String] = Nil,
      objectNames: List[(String, String)] = Nil,
      appMainMembers: List[String] = Nil,
      classKeys: List[(String, String)] = Nil,
      appMainObjects: List[String] = Nil,
      objectFlags: List[(String, Boolean)] = Nil,
      enumCaseNames: List[String] = Nil,
      namedTupleMembers: List[String] = Nil,
      namedTupleElements: Map[String, List[(String, String)]] = Map.empty,
      eventHandlers: List[String] = Nil,
      markerSymbolMembers: List[String] = Nil,
      conformingMembers: List[String] = Nil,
      missingMarkerMembers: List[String] = Nil,
      appOwnership: List[(String, Boolean)] = Nil,
      localOwners: List[String] = Nil,
      classRootOwners: List[String] = Nil,
      orderFields: List[ActualField] = Nil,
      orderParams: List[String] = Nil,
      ledgerParams: List[String] = Nil,
      prunedTotal: List[String] = Nil
  )

  private val noFacts = Facts()

  private final class FactsPass(sources: WorkspaceSources)
      extends TastyPass[Facts](sources, noFacts):
    protected def read(using quotes: Quotes)(tasty: WorkspaceTasty[quotes.type]): Facts =
      import quotes.reflect.*
      val framework = tasty.framework
      def isEntity(symbol: Symbol): Boolean =
        framework.isClassDerivedFromAny(symbol, Set(FrameworkMarker.Entity))
      Facts(
        definitions =
          tasty.classes.map(found => (found.definition.name, found.root, found.location.line)),
        memberNames = tasty.members.map(_.definition.name),
        entities = tasty.classes.map(_.definition.symbol).filter(isEntity).map(_.name),
        entityArguments = tasty.classes.flatMap(found =>
          framework.baseType(found.definition.symbol, FrameworkMarker.Entity).toList.flatMap {
            case AppliedType(_, arguments) => arguments.map(_.typeSymbol.name)
            case _ => Nil
          }
        ),
        effectHandlers = tasty.classes
          .map(_.definition.symbol)
          .filter(framework.isClassDerivedFromAny(_, Set(FrameworkMarker.EffectHandler)))
          .map(_.name),
        markerTypes = tasty.members.collect {
          case found
              if framework
                .isTypeOfAnyMarker(found.definition.tpt.tpe, Set(FrameworkMarker.Entity)) =>
            found.definition.name
        },
        applicationOwners = tasty.applications.collect {
          case application if application.apply.symbol.name == "touch" => application.owner.name
        },
        objectNames = tasty.classes
          .map(_.definition.symbol)
          .filter(_.name.endsWith("$"))
          .map(symbol => AppDefinitions.refOf(symbol) -> AppDefinitions.symbolKey(symbol)),
        appMainMembers = tasty.members
          .map(_.definition.symbol)
          .filter(symbol =>
            AppDefinitions.isAppMainMember(symbol) && !symbol.flags.is(Flags.Synthetic)
          )
          .map(_.name),
        classKeys = tasty.classes
          .map(_.definition.symbol)
          .filterNot(_.name.endsWith("$"))
          .map(symbol => AppDefinitions.refOf(symbol) -> AppDefinitions.symbolKey(symbol)),
        appMainObjects =
          tasty.appMain.toList.map(found => AppDefinitions.symbolKey(found.definition.symbol)),
        objectFlags = tasty.classes
          .map(_.definition.symbol)
          .filter(symbol => Set("Order", "Service$")(symbol.name))
          .map(symbol => symbol.name -> AppDefinitions.isObject(symbol)),
        enumCaseNames = tasty.members
          .map(_.definition.symbol)
          .filter(AppDefinitions.isEnumCase(_))
          .map(_.name),
        namedTupleElements = tasty.members
          .filter(found => Set("pair", "row", "plainPair", "chained")(found.definition.name))
          .map(found =>
            found.definition.name -> framework
              .namedTupleElements(found.definition.tpt.tpe)
              .map((label, element) => label -> element.dealias.typeSymbol.name)
          )
          .toMap,
        namedTupleMembers = tasty.members
          .filter(found => framework.isNamedTuple(found.definition.tpt.tpe.dealias.typeSymbol))
          .map(_.definition.name),
        eventHandlers = tasty.classes
          .map(_.definition.symbol)
          .filter(framework.isClassDerivedFromAny(_, Set(FrameworkMarker.EventHandler)))
          .map(_.name),
        markerSymbolMembers = tasty.members.collect {
          case found
              if framework.isAnyMarkerClass(
                found.definition.tpt.tpe.typeSymbol,
                Set(FrameworkMarker.Entity)
              ) =>
            found.definition.name
        },
        conformingMembers = tasty.members
          .collect {
            case found
                if framework
                  .isTypeConformingToAny(found.definition.tpt.tpe, Set(FrameworkMarker.Entity)) =>
              found.definition.name
          }
          .filter(Set("sample", "first", "touch", "total", "local")),
        missingMarkerMembers = tasty.members.collect {
          case found
              if framework.isTypeConformingToAny(
                found.definition.tpt.tpe,
                Set(FrameworkMarker.EffectHandler)
              ) =>
            found.definition.name
        },
        appOwnership = tasty.members
          .find(_.definition.name == "sample")
          .toList
          .flatMap(found => List(found.definition.symbol, found.definition.tpt.tpe.typeSymbol))
          .map(symbol => symbol.name -> AppDefinitions.isAppOwned(symbol)),
        localOwners = tasty.trees.flatMap(tree =>
          TreeSearch.collectWithOwner(tree, Symbol.spliceOwner) {
            case (value: ValDef, owner) if value.name == "local" => List(owner.name)
            case _ => Nil
          }
        ),
        classRootOwners = tasty.classes
          .find(_.definition.name == "Service$")
          .toList
          .flatMap(service =>
            TreeSearch.collectWithOwner(service.definition, service.definition.symbol.owner) {
              case (definition: ClassDef, owner) => List(definition.name -> owner.name)
              case (method: DefDef, owner) if method.name == "touch" =>
                List(method.name -> owner.name)
              case _ => Nil
            }
          )
          .map((name, owner) => s"$name in $owner"),
        orderFields = tasty.classes
          .filter(_.definition.name == "Order")
          .flatMap(order => AppDefinitions.fieldsOf(order.definition)),
        orderParams = tasty.classes
          .filter(_.definition.name == "Order")
          .flatMap(order => AppDefinitions.constructorParams(order.definition))
          .map(_.name),
        ledgerParams = tasty.classes
          .filter(_.definition.name == "Ledger")
          .flatMap(ledger => AppDefinitions.constructorParams(ledger.definition))
          .map(_.name),
        prunedTotal = tasty.classes
          .find(_.definition.name == "Service$")
          .toList
          .flatMap(service =>
            TreeSearch.collectPruned(service.definition) {
              case method: DefDef => method.name != "total"
              case _ => true
            } {
              case definition: Definition => List(definition.name)
              case _ => Nil
            }
          )
          .filter(Set("Service$", "touch", "sample", "total", "local"))
      )

  private lazy val facts: Facts =
    val root = AppWorkspace.fixture("workspace-tasty", Platform.Jvm)(
      "shared/marcel/core/Entity.scala" -> "package marcel.core\n\ntrait Entity[A]\n",
      "shared/marcel/events/EventHandler.scala" ->
        "package marcel.events\n\ntrait EventHandler[A, B, C]\n",
      "shared/Order.scala" -> orderSource,
      "jvm/Service.scala" -> serviceSource
    )
    ScalaCliCompiler
      .withCompiled(root, Platform.Jvm) { output =>
        val pass = FactsPass(WorkspaceSources(root))
        val inspected = TastyInspector.inspectAllTastyFiles(
          output.tastyFiles.map(_.toString),
          Nil,
          output.classpath.map(_.toString)
        )(pass)
        assert(inspected, "TASTy inspection of the workspace fixture failed")
        pass.result
      }
      .fold(failure => fail(s"the fixture did not compile: $failure"), identity)

  test("app definitions carry their source root and line; framework sources are not the app's") {
    List(
      ("Order", SourceRoot.Shared, 5),
      ("Plain", SourceRoot.Shared, 7),
      ("Service$", SourceRoot.Jvm, 3)
    ).foreach(expected => assert(facts.definitions.contains(expected), facts.definitions))
    assert(!facts.definitions.exists(_._1.startsWith("Entity")), facts.definitions)
  }

  test("members include nested and local definitions") {
    assert(facts.memberNames.contains("total"), facts.memberNames)
    assert(facts.memberNames.contains("local"), facts.memberNames)
  }

  test("a framework marker answers by symbol, with its type arguments") {
    assertEquals(facts.entities, List("Order"))
    assertEquals(facts.entityArguments, List("Order"))
    assertEquals(facts.markerTypes, List("sample"))
  }

  test("a marker missing from the classpath matches nothing and does not fail the read") {
    assertEquals(facts.effectHandlers, Nil)
  }

  test("a pass over no TASTy files is never invoked and reads as empty") {
    val pass = FactsPass(WorkspaceSources(WorkspaceLayout(Path.of("."))))
    assert(TastyInspector.inspectAllTastyFiles(Nil, Nil, Nil)(pass))
    assertEquals(pass.result, noFacts)
  }

  test("a marker in a nested package resolves like a root-package one") {
    assertEquals(facts.eventHandlers, List("OnOrder"))
  }

  test(
    "isAnyMarkerClass matches only the marker class; isTypeConformingToAny also its subtypes; " +
      "a missing marker matches none"
  ) {
    assertEquals(facts.markerSymbolMembers, List("sample"))
    assertEquals(facts.conformingMembers, List("sample", "first"))
    assertEquals(facts.missingMarkerMembers, Nil)
  }

  test("only symbols declared in package app are app-owned") {
    assertEquals(facts.appOwnership, List("sample" -> true, "Entity" -> false))
  }

  test("collectPruned picks the root and a node it does not enter, in order, and nothing below") {
    assertEquals(facts.prunedTotal, List("Service$", "touch", "sample", "total"))
  }

  test("applications carry their enclosing definition") {
    assertEquals(facts.applicationOwners, List("total"))
    assertEquals(facts.localOwners, List("total"))
  }

  test("keys drop only a module's `$`; a nested AppMain is not the app's AppMain") {
    assert(facts.objectNames.contains("Service" -> "app.Service"), facts.objectNames)
    assertEquals(facts.appMainMembers.filterNot(_ == "<init>"), List("handlers"))
    assert(facts.classKeys.contains("Order" -> "app.Order"), facts.classKeys)
    assertEquals(facts.appMainObjects, List("app.AppMain"))
  }

  test("namedTupleElements pairs labels with element types, in tuple and `*:` form, by symbol") {
    assertEquals(
      facts.namedTupleElements,
      Map(
        "pair" -> List("left" -> "Int", "right" -> "Int"),
        "plainPair" -> Nil,
        "chained" -> List("count" -> "Int", "title" -> "String"),
        "row" -> Nil
      )
    )
  }

  test("isObject, isEnumCase and isNamedTuple answer by symbol, not by an app type's name") {
    assertEquals(facts.objectFlags.sortBy(_._1), List("Order" -> false, "Service$" -> true))
    assertEquals(facts.enumCaseNames, List("Red", "Green"))
    assertEquals(facts.namedTupleMembers, List("pair", "chained"))
  }

  test("fieldsOf lists a class's constructor fields with their canonical types") {
    assertEquals(facts.orderFields, List(ActualField("id", "String", "String")))
  }

  test("constructorParams lists a class's constructor value parameters") {
    assertEquals(facts.orderParams, List("id"))
    assertEquals(facts.ledgerParams, List("title", "entries", "ordering"))
  }

  test("a definition root is enclosed by its owner, and its members by the definition") {
    assertEquals(facts.classRootOwners, List("Service$ in app", "touch in Service$"))
  }

  private val orderSource =
    """package app

import marcel.core.Entity

final case class Order(id: String) extends Entity[Order]

final case class Plain(value: Int)

final class Ledger[A](val title: String, val entries: List[A])(using val ordering: Ordering[A])

enum Color:
  case Red, Green

val pair: (left: Int, right: Int) = (left = 1, right = 2)

final case class TupleRow[A](value: A)

val row: TupleRow[Order] = TupleRow(Order("r"))

val plainPair: (Order, Int) = (Order("p"), 1)

val chained: scala.NamedTuple.NamedTuple[
  "count" *: "title" *: EmptyTuple,
  Int *: String *: EmptyTuple
] = (count = 1, title = "a")

final case class NamedTuple(value: Int)

val impostor: NamedTuple = NamedTuple(1)
"""

  private val serviceSource =
    """package app

object Service:
  def touch(value: Int): Int = value
  val sample: marcel.core.Entity[Order] = Order("o")
  val first: Order = Order("f")
  def total(): Int =
    val local = 1
    touch(local)

object AppMain:
  val handlers: Int = 0

object Outer:
  object AppMain:
    val nestedHandlers: Int = 0

final class OnOrder extends marcel.events.EventHandler[Int, Int, Int]
"""
