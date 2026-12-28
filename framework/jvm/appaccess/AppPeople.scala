package marcel.appaccess

import marcel.auth.UserCredentials
import marcel.core.{EventDraft, OperationError, RefTo, ScopeGrantProof}
import marcel.entity.{NewUser, User, UserKey, Users, update}
import marcel.policy.{PermissionScope, PermissionScopes}
import marcel.read.TypedDb
import marcel.values.Email

import java.time.Instant

/** A directory row: the person plus the delivery of any pending invitation. */
final case class ListedPerson(access: PersonAccess, delivery: Option[InvitationDelivery]):

  def shownRoles: List[PermissionScope] =
    val roles = access.membershipStatus match
      case Some(MembershipStatus.Invited(invitedRoles, _, _)) => invitedRoles.values
      case Some(MembershipStatus.Removed(_)) => access.restorableRoles
      case Some(MembershipStatus.Active) => access.userScopes
      case _ => Set.empty
    AdmissionRoles.appRolesIn(roles).values.toList.sortBy(_.value)

/** The User bound to this admission, including one created by the batch. */
final case class AccessDrafts(drafts: List[EventDraft], userId: Option[RefTo[User]])

/** Clients never see system rows, so people reads and writes are JVM-only. */
object AppPeople:
  def access(email: Email)(using db: TypedDb[?]): PersonAccess =
    Users
      .findByEmail(email)
      .fold(
        PersonAccess(
          email,
          AppMembership.invitedEmail(email),
          inAttemptOrder(
            db.view[AccessApplication].where(row => row.userId.isEmpty && row.email == email)
          ),
          Set.empty
        )
      )(forUser)

  /** Resolves admission and history by identity, independently of the current address. */
  def forUser(user: User)(using db: TypedDb[?]): PersonAccess =
    PersonAccess(
      user.email,
      AppMembership.of(user.id),
      inAttemptOrder(db.view[AccessApplication].referencing(_.userId, user.id)),
      user.scopes.values,
      Some(user.id)
    )

  /** An invitation token identifies its membership, including after an address change. */
  def forMembership(
      membershipId: RefTo[AppMembership]
  )(using db: TypedDb[?]): Option[PersonAccess] =
    db.view[AppMembership].find(membershipId).flatMap { membership =>
      membership.userId match
        case Some(userId) => Users.find(userId).map(forUser)
        case None =>
          membership.email.map(email =>
            PersonAccess(
              email,
              Some(membership),
              inAttemptOrder(
                db.view[AccessApplication].where(row => row.userId.isEmpty && row.email == email)
              ),
              Set.empty
            )
          )
    }

  /** A linked identity proves User.email: linking requires the emails to match. */
  def entryRequestOf(user: User)(using TypedDb[?]): EntryRequest =
    if UserCredentials.externalIdentitiesOf(user.id).isEmpty then EntryRequest.UnprovenSignUp
    else EntryRequest.SignUp

  def entryDecision(user: User, settings: AppAccessSettings, at: Instant)(using
      TypedDb[?]
  ): Either[AccessRefusal, AccessChange] =
    Admission.enter(
      forUser(user),
      entryRequestOf(user),
      settings.policy.entry,
      settings.registry,
      at
    )

  def everyone(using db: TypedDb[?]): List[PersonAccess] =
    val memberships = db.view[AppMembership].all
    val membershipsByUser = memberships.flatMap(row => row.userId.map(_ -> row)).toMap
    val membershipsByEmail = memberships.flatMap(row => row.email.map(_ -> row)).toMap
    val (linked, unlinkedApplications) =
      db.view[AccessApplication].all.partitionMap(row => row.userId.map(_ -> row).toLeft(row))
    val applicationsByUser = linked.groupMap(_._1)(_._2)
    val applicationsByEmail = unlinkedApplications.groupBy(_.email)
    val users = db
      .view[User]
      .all
      .map(user =>
        PersonAccess(
          user.email,
          membershipsByUser.get(user.id),
          inAttemptOrder(applicationsByUser.getOrElse(user.id, Nil)),
          user.scopes.values,
          Some(user.id)
        )
      )
    val unlinked = (membershipsByEmail.keySet ++ applicationsByEmail.keySet).toList.map(email =>
      PersonAccess(
        email,
        membershipsByEmail.get(email),
        inAttemptOrder(applicationsByEmail.getOrElse(email, Nil)),
        Set.empty
      )
    )
    (users ++ unlinked).sortBy(_.email)

  /** Roles grant people authority only while the membership is Active. */
  private[marcel] def actor(user: User, policy: AccessPolicy)(using TypedDb[?]): AccessActor =
    AccessActor.of(forUser(user), policy, ManagerRoster.of(possibleManagers(policy), policy))

  private def possibleManagers(policy: AccessPolicy)(using db: TypedDb[?]): List[PersonAccess] =
    ManagerRoster
      .managingRoles(policy)
      .toList
      .flatMap(role => db.view[User].foundBy(UserKey.lookup, UserKey.Holding(role)))
      .distinctBy(_.id)
      .map(forUser)

  def awaitingApproval(using db: TypedDb[?]): List[PersonAccess] =
    db.view[AppMembership]
      .iterator
      .filter(_.status match
        case _: MembershipStatus.AwaitingApproval => true
        case _ => false)
      .flatMap(membership => forMembership(membership.id))
      .toList
      .sortBy(_.email)

  def directory(actor: AccessActor)(using TypedDb[?]): Either[AccessRefusal, List[ListedPerson]] =
    actor.authority.authorizeListing.left
      .map(AccessRefusal.Unauthorized(_))
      .map(_ => everyoneWithInvitationDelivery)

  private[appaccess] def everyoneWithInvitationDelivery(using TypedDb[?]): List[ListedPerson] =
    val people = everyone
    val deliveries = IssuedDeliveries.scanFor(people.flatMap(_.membership))
    people.map(person => ListedPerson(person, person.membership.flatMap(deliveries.forMembership)))

  def draftsOf(
      admission: Either[AccessRefusal, AccessChange]
  )(using TypedDb[?]): Either[OperationError, List[EventDraft]] =
    admission.map(drafts(_, Set.empty).drafts).left.map(_.toOperationError)

  def draftsForApplicant(
      admission: Either[AccessRefusal, AccessChange]
  )(using TypedDb[?]): Either[OperationError, List[EventDraft]] =
    admission.map(drafts(_, Set.empty).drafts).left.map(_.toApplicantError)

  /** Framework paths pass `reservedScopes`; admission never touches them. */
  def drafts(change: AccessChange, reservedScopes: Set[PermissionScope])(using
      TypedDb[?]
  ): AccessDrafts =
    val roleWrites = change.roleChange.map(userDrafts(change.person, _, reservedScopes))
    val userId = roleWrites.map(_._1).orElse(change.person.userId)
    val boundChange = userId.fold(change)(change.withUser)
    val reactivated = userId
      .flatMap(Users.find)
      .filter(user => change.isRestoration && !user.isActive)
    AccessDrafts(
      drafts = roleWrites.fold(Nil)(_._2) ++ boundChange.admissionDrafts ++
        reactivated.map(_.update(_.copy(isActive = true)).draft),
      userId = userId
    )

  /** `drafts` for a person whose User this batch creates. */
  def draftsWithNewUser(
      change: AccessChange,
      reservedScopes: Set[PermissionScope] = Set.empty
  ): (RefTo[User], List[EventDraft]) =
    val granted = change.roleChange.fold(Set.empty[PermissionScope])(_.granted.values)
    val (userId, userDraft) = newUser(change.person.email, granted, reservedScopes)
    (userId, userDraft :: change.withUser(userId).admissionDrafts)

  private def newUser(
      email: Email,
      grantedRoles: Set[PermissionScope],
      reservedScopes: Set[PermissionScope]
  ): (RefTo[User], EventDraft) =
    val created =
      User.create(NewUser(email, isActive = true, PermissionScopes(grantedRoles ++ reservedScopes)))
    (created.entity.id, created.draft)

  private def userDrafts(
      person: PersonAccess,
      roleChange: RoleChange,
      reservedScopes: Set[PermissionScope]
  )(using TypedDb[?]): (RefTo[User], List[EventDraft]) =
    person.userId.flatMap(Users.find) match
      case None =>
        val (userId, userDraft) = newUser(person.email, roleChange.granted.values, reservedScopes)
        (userId, List(userDraft))
      case Some(user) =>
        val granted = roleChange.granted.values ++ reservedScopes.diff(user.scopes.values)
        val drafts = List(
          Option.when(roleChange.revoked.values.nonEmpty)(
            EventDraft.ScopesRevoked(user.id, roleChange.revoked.values, ScopeGrantProof())
          ),
          Option.when(granted.nonEmpty)(
            EventDraft.ScopesGranted(user.id, granted, ScopeGrantProof())
          )
        )
        (user.id, drafts.flatten)

  private def inAttemptOrder(applications: List[AccessApplication]): List[AccessApplication] =
    applications.sorted(using AccessApplication.attemptOrder)
