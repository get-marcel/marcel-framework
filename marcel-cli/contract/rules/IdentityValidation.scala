package marcel.cli.contract.rules

import marcel.cli.contract.model.*
import marcel.cli.report.*

private[cli] object IdentityValidation:
  import ContractCode.*

  def diagnostics(document: ContractDocument): List[Diagnostic] =
    document.header match
      case Some(header) if header.identity == IdentityMode.PublicOnly =>
        entryDiagnostics(document) ++
          roleDiagnostics(document) ++
          ownershipDiagnostics(document) ++
          visibilityDiagnostics(document) ++
          useCaseDiagnostics(document) ++
          transitionDoorDiagnostics(document)
      case _ => Nil

  private def entryDiagnostics(document: ContractDocument): List[Diagnostic] =
    document.accessPolicy.map(_.entry).toList.flatMap {
      case EntryPolicyDeclaration.InviteOnly => Nil
      case entry: (EntryPolicyDeclaration.OpenSignUp | EntryPolicyDeclaration.ApprovalRequired) =>
        List(
          Diagnostic(
            PublicOnlySignUpForbidden,
            "accessPolicy.entry",
            s"public-only app cannot use '${AccessPolicyDeclaration.wireName(entry.mode)}' entry",
            Some("Use invite-only entry or choose logged-in or mixed identity.")
          )
        )
    }

  private def ownershipDiagnostics(document: ContractDocument): List[Diagnostic] =
    document.positionedEntities.flatMap { (entity, path) =>
      entity.ownership.toList.map { _ =>
        Diagnostic(
          PublicOnlyOwnershipForbidden,
          s"$path.ownership",
          s"public-only app entity '${entity.id}' cannot use actor-derived ownership",
          Some("Remove ownership or choose logged-in or mixed identity.")
        )
      }
    }

  private def roleDiagnostics(document: ContractDocument): List[Diagnostic] =
    document.model.roles.zipWithIndex.map { (role, index) =>
      Diagnostic(
        PublicOnlyRoleForbidden,
        s"model.roles[$index]",
        s"public-only app cannot declare account role '${role.id}'",
        Some("Remove account roles or choose logged-in or mixed identity.")
      )
    }

  private def visibilityDiagnostics(document: ContractDocument): List[Diagnostic] =
    document.positionedEntities.flatMap { (entity, path) =>
      entity.visibility match
        case Visibility.Authenticated | Visibility.Owner =>
          List(
            Diagnostic(
              PublicOnlyVisibilityForbidden,
              s"$path.visibility",
              s"public-only app entity '${entity.id}' cannot use " +
                s"'${entity.visibility.kind.wireName}' visibility",
              Some(
                "Use public visibility, an anonymous-safe custom rule, or hidden for " +
                  "server-only data."
              )
            )
          )
        case Visibility.Public | Visibility.Hidden | _: Visibility.Custom => Nil
    }

  private def useCaseDiagnostics(document: ContractDocument): List[Diagnostic] =
    document.positionedCases.flatMap { (useCase, path) =>
      accessDiagnostic(useCase.id, useCase.access, s"$path.access", "use case")
    }

  private def transitionDoorDiagnostics(document: ContractDocument): List[Diagnostic] =
    document.positionedEntities.flatMap { (entity, entityPath) =>
      entity.lifecycle.toList.flatMap(_.transitions.zipWithIndex).flatMap { (transition, index) =>
        if document.isDriven(entity.id, transition.id) then Nil
        else
          accessDiagnostic(
            transition.id,
            transition.access,
            s"$entityPath.lifecycle.transitions[$index].access",
            "direct transition door"
          )
      }
    }

  private def accessDiagnostic(
      id: String,
      access: Access,
      path: String,
      subject: String
  ): List[Diagnostic] =
    access match
      case Access.Authenticated | _: Access.Scoped | _: Access.Owner =>
        List(
          Diagnostic(
            PublicOnlyAccessForbidden,
            path,
            s"public-only app $subject '$id' cannot use '${access.kind.wireName}' access",
            Some("Use public or anonymous-safe custom access, or choose logged-in or mixed.")
          )
        )
      case Access.Public | _: Access.Custom => Nil
