package marcel.cli.inspection.readers

import cats.data.NonEmptySet
import marcel.policy.PermissionScope
import marcel.appaccess.{
  AccessPolicy,
  AdmissionRoles,
  ApprovalAuthority,
  DeclaredAccess,
  EntryPolicy,
  ManagementReach,
  PeopleAuthority,
  PeopleGrants
}
import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.tasty.*
import marcel.cli.report.*

import scala.quoted.Quotes

/** The access declaration, if the app has an `AppMain`, and decoding faults. */
private[cli] final case class AccessSurface(
    declaration: Option[ActualAccessDeclaration],
    faults: List[InspectorFault]
)

/** The access `AppMain` is given, read back from the declaration it names. */
private[cli] object AccessDeclarationReader:

  // The given names ContractAccess.declared; one more hop is slack.
  private val ReferenceHops = 3

  private enum Failure:
    case Unreadable(reason: UnreadableAccess)
    case Fault(error: MissingArgument)

  def read(using quotes: Quotes)(tasty: WorkspaceTasty[quotes.type]): AccessSurface =
    import quotes.reflect.*

    type Decoded[A] = Either[Failure, A]

    def unreadable(reason: UnreadableAccess): Failure = Failure.Unreadable(reason)

    val membersByKey: Map[String, AppDefinition[ValOrDefDef]] =
      tasty.members
        .map(member => AppDefinitions.symbolKey(member.definition.symbol) -> member)
        .toMap

    def referenced(term: Term): Option[FrameworkMethod] =
      FrameworkCall.reference(term).map(symbol => FrameworkMethod(symbol.fullName))

    def argument(call: FrameworkCall[quotes.type], parameter: FrameworkParameter): Decoded[Term] =
      call.argument(parameter).left.map(Failure.Fault(_))

    def callOf(term: Term): Decoded[FrameworkCall[quotes.type]] =
      FrameworkCall.of(term).toRight(unreadable(UnreadableAccess.NotFrameworkCall))

    def isCallTo(call: FrameworkCall[quotes.type], method: FrameworkMethod): Decoded[Unit] =
      Either.cond(call.method == method, (), unreadable(UnreadableAccess.NotFrameworkCall))

    def elements(term: Term): Decoded[List[Term]] =
      FrameworkCall.varargElements(term).toRight(unreadable(UnreadableAccess.RolesNotLiteral))

    def traverse[A](terms: List[Term])(decode: Term => Decoded[A]): Decoded[List[A]] =
      terms.foldRight[Decoded[List[A]]](Right(Nil))((term, rest) =>
        for
          head <- decode(term)
          tail <- rest
        yield head :: tail
      )

    def scopeCase(term: Term): Decoded[PermissionScope] =
      FrameworkCall
        .enumCaseName(FrameworkCall.value(term))
        .map(PermissionScope(_))
        .toRight(unreadable(UnreadableAccess.RoleNotAppScopeCase))

    def permission(term: Term): Decoded[PermissionScope] =
      FrameworkCall.of(term) match
        case Some(call) if call.method == FrameworkTypes.MarcelScopePermission =>
          call.receiver
            .toRight(unreadable(UnreadableAccess.RoleNotAppScopeCase))
            .flatMap(scopeCase)
        case _ => Left(unreadable(UnreadableAccess.RoleNotAppScopeCase))

    def permissionSet(term: Term): Decoded[Set[PermissionScope]] =
      FrameworkCall.of(term) match
        case Some(call) if call.isOneOf(FrameworkTypes.SetEmptyForms) => Right(Set.empty)
        case Some(call) if call.isOneOf(FrameworkTypes.SetApplyForms) =>
          call.literalElements
            .toRight(unreadable(UnreadableAccess.RolesNotLiteral))
            .flatMap(traverse(_)(permission))
            .map(_.toSet)
        case _ => Left(unreadable(UnreadableAccess.RolesNotLiteral))

    def admissionRoles(term: Term): Decoded[AdmissionRoles] =
      FrameworkCall.of(term) match
        case Some(call) if call.method == FrameworkTypes.AdmissionRolesNone =>
          Right(AdmissionRoles.none)
        case Some(call) if call.method == FrameworkTypes.AdmissionRolesApply =>
          for
            roles <- argument(call, FrameworkTypes.AdmissionRolesRoles)
            cases <- elements(roles)
            scopes <- traverse(cases)(scopeCase)
            admitted <- AdmissionRoles
              .of(scopes.toSet)
              .left
              .map(_ => unreadable(UnreadableAccess.AdmissionGrantsFrameworkScope))
          yield admitted
        case _ => Left(unreadable(UnreadableAccess.AdmissionRolesNotLiteral))

    def entry(term: Term): Decoded[EntryPolicy] =
      FrameworkCall.of(term) match
        case Some(call) if call.method == FrameworkTypes.EntryInviteOnly =>
          Right(EntryPolicy.InviteOnly)
        case Some(call) if call.method == FrameworkTypes.EntryOpenSignUp =>
          argument(call, FrameworkTypes.EntryOpenSignUpRoles)
            .flatMap(admissionRoles)
            .map(EntryPolicy.OpenSignUp(_))
        case Some(call) if call.method == FrameworkTypes.EntryApprovalRequired =>
          argument(call, FrameworkTypes.EntryApprovalRequiredRoles)
            .flatMap(admissionRoles)
            .map(EntryPolicy.ApprovalRequired(_))
        case _ => Left(unreadable(UnreadableAccess.EntryNotCase))

    def approval(term: Term): Decoded[ApprovalAuthority] =
      FrameworkCall.of(term) match
        case Some(call) if call.method == FrameworkTypes.ApprovalUndeclared =>
          Right(ApprovalAuthority.Undeclared)
        case Some(call) if call.method == FrameworkTypes.ApprovalDeclaredFor =>
          for
            first <- argument(call, FrameworkTypes.ApprovalDeclaredForRole).flatMap(scopeCase)
            others <- argument(call, FrameworkTypes.ApprovalDeclaredForRoles)
              .flatMap(elements)
              .flatMap(traverse(_)(scopeCase))
          yield ApprovalAuthority.DeclaredFor(NonEmptySet.of(first, others*))
        case _ => Left(unreadable(UnreadableAccess.ApprovalNotCase))

    def management(term: Term): Decoded[ManagementReach] =
      referenced(term)
        .flatMap(FrameworkTypes.ManagementReachCases.get)
        .toRight(unreadable(UnreadableAccess.ManagementNotCase))

    def canInvite(term: Term): Decoded[Boolean] =
      FrameworkCall.value(term) match
        case Literal(BooleanConstant(value)) => Right(value)
        case _ => Left(unreadable(UnreadableAccess.CanInviteNotLiteral))

    def grants(term: Term): Decoded[PeopleGrants] =
      for
        call <- callOf(term)
        _ <- isCallTo(call, FrameworkTypes.PeopleGrantsApply)
        invites <- argument(call, FrameworkTypes.PeopleGrantsCanInvite).flatMap(canInvite)
        assignable <- argument(call, FrameworkTypes.PeopleGrantsAssignableRoles)
          .flatMap(admissionRoles)
        reach <- argument(call, FrameworkTypes.PeopleGrantsManagement).flatMap(management)
      yield PeopleGrants(invites, assignable, reach)

    def authority(term: Term): Decoded[PeopleAuthority] =
      for
        call <- callOf(term)
        _ <- isCallTo(call, FrameworkTypes.PeopleAuthorityApply)
        role <- argument(call, FrameworkTypes.PeopleAuthorityRole).flatMap(permission)
        granted <- argument(call, FrameworkTypes.PeopleAuthorityGrants).flatMap(grants)
      yield PeopleAuthority(role, granted)

    def authorities(term: Term): Decoded[List[PeopleAuthority]] =
      FrameworkCall.of(term) match
        case Some(call) if call.isOneOf(FrameworkTypes.NilForms) => Right(Nil)
        case Some(call) if call.isOneOf(FrameworkTypes.ListApplyForms) =>
          call.literalElements
            .toRight(unreadable(UnreadableAccess.AuthoritiesNotLiteral))
            .flatMap(traverse(_)(authority))
        case _ => Left(unreadable(UnreadableAccess.AuthoritiesNotLiteral))

    def policy(term: Term): Decoded[AccessPolicy] =
      for
        call <- callOf(term)
        _ <- isCallTo(call, FrameworkTypes.AccessPolicyApply)
        declaredEntry <- argument(call, FrameworkTypes.AccessPolicyEntry).flatMap(entry)
        declaredApproval <- argument(call, FrameworkTypes.AccessPolicyApproval).flatMap(approval)
        declaredAuthorities <- argument(call, FrameworkTypes.AccessPolicyAuthorities)
          .flatMap(authorities)
      yield AccessPolicy(declaredEntry, declaredApproval, declaredAuthorities)

    def declared(call: FrameworkCall[quotes.type]): Decoded[DeclaredAccess] =
      for
        declaredPolicy <- argument(call, FrameworkTypes.DeclaredAccessPolicy).flatMap(policy)
        builderRoles <- argument(call, FrameworkTypes.DeclaredAccessBuilderRoles)
          .flatMap(permissionSet)
      yield DeclaredAccess(declaredPolicy, builderRoles)

    /** Follows given and val references to the `DeclaredAccess(...)` they hold. */
    def resolve(
        term: Term,
        source: SourceLocation,
        hops: Int
    ): Either[InspectorFault, ActualAccessDeclaration] =
      def unreadableAt(reason: UnreadableAccess): Either[InspectorFault, ActualAccessDeclaration] =
        Right(ActualAccessDeclaration.Unreadable(reason, source))
      FrameworkCall.of(term) match
        case Some(call) if call.method == FrameworkTypes.DeclaredAccessApply =>
          declared(call) match
            case Right(access) => Right(ActualAccessDeclaration.Read(access, source))
            case Left(Failure.Unreadable(reason)) => unreadableAt(reason)
            case Left(Failure.Fault(error)) => Left(InspectorFault(error, source))
        case _ =>
          FrameworkCall
            .reference(term)
            .flatMap(symbol => membersByKey.get(AppDefinitions.symbolKey(symbol)))
            .flatMap(member => member.definition.rhs.map(member -> _))
            .filter(_ => hops > 0)
            .fold(unreadableAt(UnreadableAccess.NotDeclaredAccess))((member, rhs) =>
              resolve(rhs, member.location, hops - 1)
            )

    val declaration = tasty.appMain.map { appMain =>
      appMain.definition.parents
        .collect { case parent: Term => parent }
        .flatMap(FrameworkCall.of(_))
        .find(_.method == FrameworkTypes.MarcelAppConstructor) match
        case None =>
          Right(
            ActualAccessDeclaration
              .Unreadable(UnreadableAccess.AppMainConstructorNotFound, appMain.location)
          )
        case Some(constructor) =>
          constructor.argument(FrameworkTypes.MarcelAppAccess) match
            case Right(access) => resolve(access, appMain.location, ReferenceHops)
            case Left(error) => Left(InspectorFault(error, appMain.location))
    }
    AccessSurface(declaration.flatMap(_.toOption), declaration.flatMap(_.left.toOption).toList)
