package marcel.cli.inspection.inventory

import marcel.cli.contract.ContractFixtures
import marcel.cli.contract.model.*
import marcel.cli.report.*
import munit.FunSuite

final class AppContractSnapshotSpec extends FunSuite:
  import ContractFixtures.DerivedNameShapes.*

  test("productsByRef indexes each product by its ref") {
    val source = SourceLocation("shared/Dtos.scala", 1)
    val line = ActualProduct("Line", List(ActualField("name", "String", "String")), source)
    val total = ActualProduct("Total", Nil, source)
    assertEquals(
      AppContractSnapshot(products = List(line, total)).productsByRef,
      Map("Line" -> line, "Total" -> total)
    )
    assertEquals(AppContractSnapshot().productsByRef, Map.empty[String, ActualProduct])
  }

  test("productsByRef keeps the shared/ or jvm/ product over a js/ one of the same ref") {
    def line(file: String): ActualProduct =
      ActualProduct("Line", List(ActualField("name", "String", "String")), SourceLocation(file, 1))
    val sharedThenJs =
      AppContractSnapshot(products = List(line("shared/Dtos.scala"), line("js/A.scala")))
    val jsThenJvm = AppContractSnapshot(products = List(line("js/A.scala"), line("jvm/Dtos.scala")))
    assertEquals(sharedThenJs.productsByRef, Map("Line" -> line("shared/Dtos.scala")))
    assertEquals(jsThenJvm.productsByRef, Map("Line" -> line("jvm/Dtos.scala")))
  }

  test("topLevelDeclarationsByRef keeps top-level ones only, shared/ or jvm/ over js/") {
    def summary(file: String, kind: DeclarationKind, isTopLevel: Boolean): ActualDeclaration =
      ActualDeclaration(
        "Summary",
        "app.Summary",
        kind,
        SourceLocation(file, 1),
        isTopLevel = isTopLevel
      )
    val sharedClass = summary("shared/Dtos.scala", DeclarationKind.CaseClass, isTopLevel = true)
    val snapshot = AppContractSnapshot(declarations =
      List(
        summary("js/A.scala", DeclarationKind.Object, isTopLevel = true),
        sharedClass,
        summary("jvm/Z.scala", DeclarationKind.Enum, isTopLevel = false)
      )
    )
    assertEquals(snapshot.topLevelDeclarationsByRef, Map("Summary" -> sharedClass))
  }

  test("nonProductsTakingDerivedNames keeps derived-name non-products, shared/ or jvm/ over js/") {
    val city = ValueShape.ObjectOf(List(field("city", ValueShape.Text())))
    val entity = Entity(
      "order",
      "Order",
      "Order",
      "An order.",
      List(field("address", city), field("note", city), field("slot", slot)),
      visibility = Visibility.Authenticated
    )
    def declaration(
        ref: String,
        file: String,
        kind: DeclarationKind,
        isTopLevel: Boolean = true
    ): ActualDeclaration =
      ActualDeclaration(ref, s"app.$ref", kind, SourceLocation(file, 1), isTopLevel = isTopLevel)
    val sharedAddress = declaration("OrderAddress", "shared/Dtos.scala", DeclarationKind.Object)
    val snapshot = AppContractSnapshot(
      products = List(ActualProduct("OrderSlot", Nil, SourceLocation("shared/Dtos.scala", 3))),
      declarations = List(
        declaration("OrderAddress", "js/A.scala", DeclarationKind.Enum),
        sharedAddress,
        declaration("OrderNote", "jvm/Z.scala", DeclarationKind.Class, isTopLevel = false),
        declaration("OrderSlot", "shared/Dtos.scala", DeclarationKind.CaseClass),
        declaration("Helpers", "shared/Helpers.scala", DeclarationKind.Object)
      )
    )
    val document = ContractDocument.Empty.copy(model = ContractModel(entities = List(entity)))
    assertEquals(
      snapshot.nonProductsTakingDerivedNames(document),
      Map("OrderAddress" -> sharedAddress)
    )
  }
