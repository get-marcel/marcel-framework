package marcel.cli.inspection

import cats.data.NonEmptyList
import marcel.cli.compile.*
import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.readers.*
import marcel.cli.inspection.tasty.*

import scala.quoted.Quotes

/** The contract snapshot one platform's TASTy declares, surface by surface. */
private[cli] object ContractInventory:

  type Inventory = Either[NonEmptyList[InspectorFault], AppContractSnapshot]

  // Routes, page wiring and handle builds exist only in the Scala.js build.
  private[cli] final class Collector(sources: WorkspaceSources, platform: Platform)
      extends TastyPass[Inventory](sources, Right(AppContractSnapshot())):

    protected def read(using quotes: Quotes)(tasty: WorkspaceTasty[quotes.type]): Inventory =
      val declarationSurface = DeclarationReader.read(tasty)
      val operations = OperationReader.read(tasty, declarationSurface.products)
      val sets = RegisteredSetsReader.read(tasty)
      val pages = platform match
        case Platform.ScalaJs => PageReader.read(tasty)
        case Platform.Jvm => PageSurface.empty
      val lifecycleInspection = LifecycleReader.read(tasty)
      val lifecycles = lifecycleInspection.surface
      val access = AccessDeclarationReader.read(tasty)

      NonEmptyList
        .fromList(
          (sets.faults ++ lifecycleInspection.faults ++ access.faults).distinct
            .sortBy(fault => (fault.source.file, fault.source.line))
        )
        .toLeft(
          AppContractSnapshot(
            declarations = declarationSurface.declarations,
            handlers = operations.handlers,
            entities = declarationSurface.entities,
            enums = declarationSurface.enums,
            operations = operations.operations,
            navigations = pages.navigations,
            pageWirings = pages.pageWirings,
            builtCommandHandleRefs = pages.builtCommandHandleRefs,
            staticPageRoutes = pages.staticPageRoutes,
            registrations = operations.registrations,
            schemaEntities = declarationSurface.schemaLabels.map(_.entityRef),
            schemaLabels = declarationSurface.schemaLabels,
            products = declarationSurface.products,
            lifecycles = lifecycles.lifecycles,
            lifecycleIssues = lifecycles.issues,
            unreadableLifecycleDeclarations = lifecycles.unreadableDeclarations,
            temporalRuleSets = sets.temporalRuleSets,
            temporalRules = sets.temporalRules,
            temporalRuleIssues = sets.temporalRuleIssues,
            writeConstraintSets = sets.writeConstraintSets,
            writeConstraints = sets.writeConstraints,
            writeConstraintIssues = sets.writeConstraintIssues,
            access = access.declaration.toList
          )
        )
