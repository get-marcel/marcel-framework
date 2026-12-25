package marcel.cli.contract.rules

import marcel.cli.contract.model.*
import marcel.cli.report.*

private[cli] object AccessPolicyValidation:
  import ContractCode.*

  def diagnostics(document: ContractDocument): List[Diagnostic] =
    val policyDiagnostics = document.accessPolicy match
      case Some(policy) => authorityDiagnostics(policy)
      case None => Option.when(document.isInitialized)(missingPolicy).toList
    policyDiagnostics ++ admissionGates(document)

  /** One custom rule on every signed-in operation, or visible entity, gates entry. */
  private def admissionGates(document: ContractDocument): List[Diagnostic] =
    val gates = Set(
      commonRule(document.operations)(_.access != Access.Public)(operation =>
        operation.access match
          case Access.Custom(rule) => Some(rule)
          case _ => None
      ),
      commonRule(document.model.entities)(entity =>
        entity.visibility != Visibility.Public && entity.visibility != Visibility.Hidden
      )(entity =>
        entity.visibility match
          case Visibility.Custom(rule) => Some(rule)
          case _ => None
      )
    ).flatten
    document.positionedRules.collect {
      case (rule, path) if gates(rule.id) =>
        Diagnostic(
          SecondAdmissionGate,
          path,
          s"rule '${rule.id}' guards every signed-in operation or every visible entity, like a " +
            "second gate on who may use the app",
          Some(
            "Who may use the app at all is the accessPolicy's to decide: declare its entry " +
              "mode and roles there and drop the rule. Keep the rule only if it decides what " +
              "signed-in people may do with particular data, such as their own group's rows."
          )
        )
    }

  private def commonRule[Item](items: List[Item])(isSignedIn: Item => Boolean)(
      customRule: Item => Option[String]
  ): Option[String] =
    items.filter(isSignedIn).map(customRule) match
      case Some(rule) :: others if others.nonEmpty && others.forall(_.contains(rule)) => Some(rule)
      case _ => None

  private val missingPolicy: Diagnostic =
    Diagnostic(
      AccessPolicyRequired,
      "accessPolicy",
      "initialized contract requires an access policy: its entry mode, the people authority " +
        "of each role and the builder's roles",
      Some(
        "Choose invite-only, open-sign-up or approval-required entry, give each role that " +
          "invites or manages people an authority, and list the roles the builder starts with."
      )
    )

  private def authorityDiagnostics(policy: AccessPolicyDeclaration): List[Diagnostic] =
    val positioned = policy.authorities.zipWithIndex.map((authority, index) =>
      authority -> s"accessPolicy.authorities[$index]"
    )
    val ineffective = positioned.collect {
      case (authority, path) if !authority.isEffective =>
        Diagnostic(
          IneffectivePeopleAuthority,
          path,
          s"role '${authority.role}' neither invites nor manages people, so its authority " +
            "grants nothing",
          Some("Let the role invite or manage people, or remove the entry.")
        )
    }
    val repeated = Repeats
      .of(positioned)((authority, _) => authority.role)
      .map((authority, path) =>
        Diagnostic(
          DuplicateAuthorityRole,
          s"$path.role",
          s"role '${authority.role}' already has a people authority",
          Some("Declare each role's authority once.")
        )
      )
    ineffective ++ repeated
