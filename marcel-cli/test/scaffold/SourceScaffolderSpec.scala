package marcel.cli.scaffold

import cats.data.NonEmptyList
import marcel.cli.compile.*
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.*
import marcel.cli.inspection.inventory.*
import marcel.cli.workspace.*
import munit.FunSuite

final class SourceScaffolderSpec extends FunSuite:

  test("pending lists each pending shell by file and line") {
    val snapshot = WorkspaceSourceSnapshot(
      List(
        WorkspaceSourceFile(
          SourceRoot.Test,
          "test/Spec.scala",
          "// marcel-pending: test:a\n// contract-ref: a\n  // marcel-pending: test:b\n"
        )
      )
    )
    assertEquals(
      SourceScaffolder.pending(snapshot),
      List("test/Spec.scala:1: marcel-pending: test:a", "test/Spec.scala:3: marcel-pending: test:b")
    )
  }

  private val frameworkStub =
    """package marcel

package core {
trait Entity[A]
}

package entity {
import scala.annotation.StaticAnnotation

final class unbounded extends StaticAnnotation
}
"""

  /** Covers declaration indexing for app products. */
  private val appSource =
    """package app

import java.time.Instant
import marcel.entity.*

@unbounded case class Lead(id: String, createdAt: Instant, updatedAt: Instant, name: String)
"""

  private val handlerSource =
    """package app

object CreateLeadHandler
"""

  private val document: ContractDocument =
    ContractFixtures.initializedDocument.copy(
      model = ContractModel(
        entities = List(
          Entity(
            "lead",
            "Lead",
            "Lead",
            "Um contato.",
            List(Field("name", "Nome", ValueShape.Text())),
            visibility = Visibility.Authenticated
          )
        )
      ),
      domains = List(
        Domain(
          "leads",
          Some("Leads"),
          Some("Captura de leads."),
          List(
            UseCase.Command(
              "create-lead",
              "Criar lead",
              "CreateLeadCommand",
              args = List(Field("name", "Nome", ValueShape.Text())),
              effects = NonEmptyList.one(Effect.EmitEvent("Happened"))
            )
          ),
          Nil,
          Nil
        )
      )
    )

  test("scaffold skips names the compiled app already declares") {
    AppWorkspace.inspectedJvm("marcel-declaration-inventory")(
      "shared/Marcel.scala" -> frameworkStub,
      "shared/App.scala" -> appSource,
      "jvm/Handlers.scala" -> handlerSource
    ) { (root, inspected) =>
      val actual = inspected.contract

      val scaffoldContext = ScaffoldContext(ContractFixtures.loadedContract(document), actual)
      assert(scaffoldContext.isDeclared("Lead"), actual.declarations.toString)
      assert(scaffoldContext.isDeclared("CreateLeadHandler"), actual.declarations.toString)
      assertEquals(
        scaffoldContext.declaration("Lead").map(_.values.toSet),
        Some(Set("id", "createdAt", "updatedAt", "name"))
      )

      val declarations =
        ScaffoldFixtures
          .cleanScaffold(
            SourceScaffolder.addMissing(root, ContractFixtures.loadedContract(document), actual)
          )
          .flatMap(_.declarations)
          .toSet
      // Occupied names stay declared; missing commands remain scaffoldable.
      assert(!declarations("Lead"), declarations.toString)
      assert(!declarations("CreateLeadHandler"), declarations.toString)
      assert(declarations("CreateLeadCommand"), declarations.toString)
    }
  }

  test("a navigation whose address is a static page gets no page shell") {
    val landing = UseCase.Navigation("landing", "Landing", "LandingPage", "/")
    val contract = ContractFixtures.loadedContract(
      ContractFixtures.initializedDocument.copy(domains =
        List(Domain("main", None, None, List(landing), Nil, Nil))
      )
    )
    def scaffolded(prefix: String, actual: AppContractSnapshot): Set[String] =
      val root = AppWorkspace.fixture(prefix, Platform.Jvm)()
      ScaffoldFixtures
        .cleanScaffold(SourceScaffolder.addMissing(root, contract, actual))
        .flatMap(_.declarations)
        .toSet
    assert(scaffolded("marcel-app-landing", AppContractSnapshot())("LandingPage"))
    assert(
      !scaffolded("marcel-static-landing", AppContractSnapshot(staticPageRoutes = List("/")))(
        "LandingPage"
      )
    )
  }

  test("scaffold decisions require the compiled declaration inventory") {
    val root = AppWorkspace.fixture("marcel-declaration-inventory-blind", Platform.Jvm)(
      "shared/Marcel.scala" -> frameworkStub,
      "shared/App.scala" -> appSource,
      "jvm/Handlers.scala" -> handlerSource
    )
    val declarations =
      ScaffoldFixtures
        .cleanScaffold(
          SourceScaffolder
            .addMissing(root, ContractFixtures.loadedContract(document), AppContractSnapshot())
        )
        .flatMap(_.declarations)
        .toSet
    // An empty TASTy inventory means no compiled declarations.
    assert(declarations("Lead"), declarations.toString)
  }
