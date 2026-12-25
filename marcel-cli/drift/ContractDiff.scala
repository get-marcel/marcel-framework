package marcel.cli.drift

import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*

object ContractDiff:
  def compare(contract: Contract, actual: AppContractSnapshot): List[Diagnostic] =
    ModelDrift.diagnostics(contract, actual) ++
      AccessDrift.diagnostics(contract, actual) ++
      LifecycleDrift.diagnostics(contract, actual) ++
      UseCaseDrift.diagnostics(contract, actual) ++
      WriteConstraintDrift.diagnostics(contract, actual) ++
      TemporalRuleDrift.diagnostics(contract, actual) ++
      derivedProductNames(contract, actual) ++
      patchShapeNames(contract, actual)

  private def patchShapeNames(contract: Contract, actual: AppContractSnapshot): List[Diagnostic] =
    val written = actual.operations.map(_.ref).toSet ++ actual.topLevelDeclarationsByRef.keySet
    for
      command <- contract.document.commands
      if !written(command.ref)
      (argument, index) <- command.patchArguments
      entityRef = contract.entity(argument.patch).ref
      declaration <- actual.declarationTakingPatchShape(argument.patch, entityRef)
    yield Diagnostic(
      ContractCode.PatchShapeNameCollision,
      s"${contract.document.useCasePath(command)}.args[$index].type.shape",
      s"patch shape '${argument.patch.shape}' is the app's ${declaration.kind.wireName} " +
        s"declaration, not a PatchShape[$entityRef] of " +
        argument.patch.fields.toList.mkString("(", ", ", ")"),
      hint = Some(
        "Rename the patch shape, or make that declaration the case class the patch describes."
      ),
      source = Some(declaration.source)
    )

  /** Detect occupied names required by generated object-shape products. */
  private def derivedProductNames(
      contract: Contract,
      actual: AppContractSnapshot
  ): List[Diagnostic] =
    val taken = actual.nonProductsTakingDerivedNames(contract.document)
    // Check derived names only when sync still owes the declaration.
    val alreadyWritten = actual.entities.map(_.ref).toSet ++ actual.operations.map(_.ref).toSet ++
      actual.topLevelDeclarationsByRef.keySet
    contract.document.derivedProducts
      .filterNot(site => alreadyWritten(site.ownerRef))
      .distinct
      .flatMap { site =>
        taken.get(site.product.name).map { declaration =>
          Diagnostic(
            ContractCode.DerivedDtoNameCollision,
            site.path,
            s"object shape names its Scala type '${site.product.name}', which the app already " +
              s"declares as a ${declaration.kind.wireName}",
            hint = Some(
              "Rename the contract field or declaration so the derived name is free, or make " +
                "that declaration the case class the shape describes."
            ),
            source = Some(declaration.source)
          )
        }
      }
