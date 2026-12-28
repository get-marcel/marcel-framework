package marcel.test

import io.circe.{Encoder, Json}
import io.circe.parser.parse
import io.circe.syntax.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.runtime.*
import marcel.schema.*
import marcel.values.*
import marcel.write.*
import marcel.appaccess.*
import munit.FunSuite

import java.time.Instant

class MembershipIdentitySpec extends FunSuite:

  private val userDefinition = MarcelEntity.of[User]
  private val membershipDefinition = MarcelEntity.of[AppMembership]
  private val applicationDefinition = MarcelEntity.of[AccessApplication]
  private val definitions: Map[EntityName, EntityDef[?]] = Map(
    userDefinition.name -> userDefinition,
    membershipDefinition.name -> membershipDefinition,
    applicationDefinition.name -> applicationDefinition
  )
  private val firstUser = RefTo[User]("user-first")
  private val secondUser = RefTo[User]("user-second")
  private val originalEmail = Email.unsafe("original@example.com")
  private val changedEmail = Email.unsafe("changed@example.com")
  private val otherEmail = Email.unsafe("other@example.com")
  private val appliedAt = Instant.parse("2026-10-01T12:00:00Z")
  private val invitation = MembershipStatus.Invited(
    AdmissionRoles.none,
    LinkCounter.first,
    appliedAt
  )
  private val removedInvitation = MembershipStatus.Removed(
    RemovedFrom.Invitation(AdmissionRoles.none, LinkCounter.first)
  )

  private def envelope(id: String): EventEnvelope =
    EventEnvelope(EventId(id), appliedAt, TxnId("identity-test"), None)

  private def fields[A: Encoder](value: A): EntityInstance =
    value.asJson.asObject.getOrElse(fail("expected object payload")).toMap

  private def created(entity: EntityName, id: String, data: EntityInstance): Event =
    Event.EntityCreated(envelope(s"create-$id"), entity, Ref(id), data, Version(1))

  private def updated(entity: EntityName, id: String, data: EntityInstance): Event =
    Event.FieldUpdated(envelope(s"update-$id"), entity, Ref(id), data, Version(1))

  private def userCreated(id: RefTo[User], email: Email): Event =
    created(userDefinition.name, id.value, fields(NewUser(email, isActive = true)))

  private def membershipCreated(
      id: String,
      email: Option[Email],
      userId: Option[RefTo[User]],
      status: MembershipStatus = invitation
  ): Event =
    created(membershipDefinition.name, id, fields(NewAppMembership(email, status, userId)))

  private def applicationCreated(id: String, userId: Option[RefTo[User]]): Event =
    created(
      applicationDefinition.name,
      id,
      fields(
        NewAccessApplication(
          originalEmail,
          appliedAt,
          ApplicationOutcome.Declined(Decision(DecidedBy.Person(otherEmail), appliedAt)),
          userId
        )
      )
    )

  private def project(events: List[Event], initial: RawDb = Map.empty): RawDb =
    events.foldLeft(initial)(Projection.applyEvent(_, _, definitions))

  private def validate(state: RawDb, events: Event*): Either[List[OperationError], Unit] =
    WriteValidation.validateAll(
      definitions,
      InvariantSet.empty,
      WriteConstraintSet.empty,
      TypedDb.detached(state),
      events.toList,
      WriteRowGate.system,
      allowSystemEntities = true
    )

  private def assertRejected(
      result: Either[List[OperationError], Unit],
      expectedCode: String
  ): Unit =
    result match
      case Left(errors) =>
        assertEquals(errors.map(OperationError.code).distinct, List(expectedCode))
      case Right(()) => fail(s"expected $expectedCode")

  private val users = List(
    userCreated(firstUser, originalEmail),
    userCreated(secondUser, otherEmail)
  )
  private val userState = project(users)

  test(
    "email lookup finds only an unlinked invitation while User lookup finds the linked membership"
  ):
    val linked = membershipCreated("linked", None, Some(firstUser), MembershipStatus.Active)
    val unlinked = membershipCreated("unlinked", Some(changedEmail), None)
    given TypedDb[Any] = TypedDb.detached[Any](project(List(linked, unlinked), userState))
    assertEquals(
      AppMembership.invitedEmail(changedEmail).map(_.id),
      Some(RefTo[AppMembership]("unlinked"))
    )
    assertEquals(AppMembership.invitedEmail(originalEmail), None)
    assertEquals(AppMembership.of(firstUser).map(_.id), Some(RefTo[AppMembership]("linked")))
    assertEquals(
      AppPeople.forMembership(RefTo[AppMembership]("unlinked")).map(_.email),
      Some(changedEmail)
    )

  test("the writer requires exactly one membership identity"):
    assertRejected(
      validate(userState, membershipCreated("neither", None, None)),
      "INVALID_FORM"
    )
    assertRejected(
      validate(userState, membershipCreated("both", Some(changedEmail), Some(firstUser))),
      "INVALID_FORM"
    )

  test("invitations and removed invitations permit either exclusive identity"):
    List(invitation, removedInvitation).foreach { status =>
      assertEquals(
        validate(userState, membershipCreated("email-only", Some(changedEmail), None, status)),
        Right(())
      )
      assertEquals(
        validate(userState, membershipCreated("linked", None, Some(firstUser), status)),
        Right(())
      )
    }

  test("active, awaiting and formerly active memberships require a linked User"):
    List(
      MembershipStatus.Active,
      MembershipStatus.AwaitingApproval(appliedAt),
      MembershipStatus.Removed(RemovedFrom.Active)
    ).foreach { status =>
      assertRejected(
        validate(userState, membershipCreated("email-only", Some(changedEmail), None, status)),
        "INVALID_FORM"
      )
      assertEquals(
        validate(userState, membershipCreated("linked", None, Some(firstUser), status)),
        Right(())
      )
    }

  test("optional membership and application references reject a missing User"):
    val missingUser = RefTo[User]("missing-user")
    assertRejected(
      validate(userState, membershipCreated("missing-member", None, Some(missingUser))),
      "REF_NOT_FOUND"
    )
    assertRejected(
      validate(userState, applicationCreated("missing-applicant", Some(missingUser))),
      "REF_NOT_FOUND"
    )
    assertRejected(
      validate(userState, applicationCreated("unlinked-applicant", None)),
      "INVALID_FORM"
    )
    assertEquals(
      validate(userState, applicationCreated("linked-applicant", Some(firstUser))),
      Right(())
    )

  test("a User created earlier in the same batch satisfies the optional reference"):
    val membership = membershipCreated("member", None, Some(firstUser), MembershipStatus.Active)
    assertEquals(validate(Map.empty, users.head, membership), Right(()))
    assertRejected(validate(Map.empty, membership, users.head), "REF_NOT_FOUND")

  test(
    "identity validation refuses dangling references and invitations that require explicit linking"
  ):
    val missingUser = RefTo[User]("missing-user")
    val dangling = project(
      List(
        membershipCreated("dangling-member", None, Some(missingUser)),
        applicationCreated("dangling-application", Some(missingUser))
      )
    )
    AccessIdentity.validateState(TypedDb.detached(dangling)) match
      case Left(message) =>
        assert(message.contains("dangling-member"), message)
        assert(message.contains("dangling-application"), message)
      case Right(()) => fail("a missing referenced User must stop boot")
    val knownEmailInvitation = project(
      List(membershipCreated("known-email", Some(originalEmail), None)),
      userState
    )
    assert(AccessIdentity.validateState(TypedDb.detached(knownEmailInvitation)).isLeft)
    val linkedInvitation = project(
      List(membershipCreated("linked", None, Some(firstUser))),
      userState
    )
    assertEquals(AccessIdentity.validateState(TypedDb.detached(linkedInvitation)), Right(()))

  test("an invitation for an existing account must link its User instead of retaining email"):
    assertRejected(
      validate(userState, membershipCreated("known-account-email", Some(originalEmail), None)),
      "INVALID_FORM"
    )
    assertEquals(
      validate(userState, membershipCreated("known-account-user", None, Some(firstUser))),
      Right(())
    )

  test("User writes cannot collide with an unlinked invitation's email"):
    val pending = project(List(membershipCreated("pending", Some(changedEmail), None)), userState)
    val rename = updated(userDefinition.name, firstUser.value, Map("email" -> changedEmail.asJson))
    assertRejected(validate(pending, rename), "INVALID_FORM")
    assertRejected(
      validate(pending, userCreated(RefTo[User]("new-user"), changedEmail)),
      "INVALID_FORM"
    )
    assertEquals(
      Runtime
        .validateBootState(definitions, InvariantSet.empty, TypedDb.detached(pending)),
      Right(())
    )
    given TypedDb[Any] = TypedDb.detached[Any](pending)
    assertEquals(AppMembership.invitedEmail(changedEmail).flatMap(_.userId), None)
    assertEquals(Users.find(firstUser).map(_.email), Some(originalEmail))

  test("account creation and explicit invitation linking validate the completed batch"):
    val pending = project(List(membershipCreated("pending", Some(changedEmail), None)))
    val create = userCreated(firstUser, changedEmail)
    val link = updated(
      membershipDefinition.name,
      "pending",
      Map("email" -> Json.Null, "userId" -> firstUser.asJson)
    )
    assertEquals(validate(pending, create, link), Right(()))
    val linked = project(List(create, link), pending)
    assertEquals(
      Runtime
        .validateBootState(definitions, InvariantSet.empty, TypedDb.detached(linked)),
      Right(())
    )
    given TypedDb[Any] = TypedDb.detached[Any](linked)
    assertEquals(AppMembership.of(firstUser).map(_.id), Some(RefTo[AppMembership]("pending")))
    assertEquals(AppMembership.invitedEmail(changedEmail), None)

  test("linked membership identities are unique while absent emails do not collide"):
    assertEquals(
      validate(
        userState,
        membershipCreated("first", None, Some(firstUser)),
        membershipCreated("second", None, Some(secondUser))
      ),
      Right(())
    )
    assertRejected(
      validate(
        userState,
        membershipCreated("first", None, Some(firstUser)),
        membershipCreated("duplicate", None, Some(firstUser))
      ),
      "UNIQUENESS_VIOLATION"
    )

  test("unlinked invitation emails are unique while absent User references do not collide"):
    assertEquals(
      validate(
        Map.empty,
        membershipCreated("first", Some(originalEmail), None),
        membershipCreated("second", Some(otherEmail), None)
      ),
      Right(())
    )
    assertRejected(
      validate(
        Map.empty,
        membershipCreated("first", Some(originalEmail), None),
        membershipCreated("duplicate", Some(originalEmail), None)
      ),
      "UNIQUENESS_VIOLATION"
    )

  test(
    "an unlinked invitation can bind once but a linked membership cannot change or lose its User"
  ):
    val unlinked = project(List(membershipCreated("member", Some(changedEmail), None)), userState)
    val bind = updated(
      membershipDefinition.name,
      "member",
      Map("email" -> Json.Null, "userId" -> firstUser.asJson)
    )
    assertEquals(validate(unlinked, bind), Right(()))
    val linked = project(List(bind), unlinked)
    assertEquals(
      validate(
        linked,
        updated(membershipDefinition.name, "member", Map("userId" -> firstUser.asJson))
      ),
      Right(())
    )
    assertRejected(
      validate(
        linked,
        updated(membershipDefinition.name, "member", Map("userId" -> secondUser.asJson))
      ),
      "INVALID_FORM"
    )
    assertRejected(
      validate(
        linked,
        updated(
          membershipDefinition.name,
          "member",
          Map("email" -> changedEmail.asJson, "userId" -> Json.Null)
        )
      ),
      "INVALID_FORM"
    )

  test("a decided application cannot change or lose its linked User"):
    val state = project(List(applicationCreated("application", Some(firstUser))), userState)
    assertEquals(
      validate(
        state,
        updated(applicationDefinition.name, "application", Map("userId" -> firstUser.asJson))
      ),
      Right(())
    )
    assertRejected(
      validate(
        state,
        updated(applicationDefinition.name, "application", Map("userId" -> secondUser.asJson))
      ),
      "INVALID_FORM"
    )
    assertRejected(
      validate(
        state,
        updated(applicationDefinition.name, "application", Map("userId" -> Json.Null))
      ),
      "INVALID_FORM"
    )

  test(
    "old membership and application payloads replay but require explicit identity linking before boot"
  ):
    val frozenMembership = parse("""{
      "email": "original@example.com",
      "status": {"Active": {}}
    }""").fold(error => fail(error.message), identity)
    val frozenApplication = parse("""{
      "email": "original@example.com",
      "appliedAt": 1790856000000,
      "outcome": {"Declined": {"decision": {
        "by": {"Person": {"email": "other@example.com"}},
        "at": 1790856000000
      }}}
    }""").fold(error => fail(error.message), identity)
    val oldEvents = users ++ List(
      created(membershipDefinition.name, "legacy-member", fields(frozenMembership)),
      created(applicationDefinition.name, "legacy-application", fields(frozenApplication))
    )
    val legacy = project(oldEvents)
    assertEquals(StateDecoding.validateState(definitions, legacy), Right(()))
    given TypedDb[Any] = TypedDb.detached[Any](legacy)
    assertEquals(AppMembership.of(firstUser), None)
    assertEquals(AdmittedUsers.find(firstUser), None)
    assert(AccessIdentity.validateState(TypedDb.detached(legacy)).isLeft)
    Runtime.validateBootState(
      definitions,
      InvariantSet.empty,
      TypedDb.detached(legacy)
    ) match
      case Left(message) =>
        assert(message.contains("identity conversion required"), message)
        assert(message.contains("legacy-member"), message)
        assert(message.contains("legacy-application"), message)
        assert(message.contains("Link existing records to their User IDs explicitly"), message)
      case Right(()) => fail("legacy rows must stop boot before access is served")

    val linking = List(
      updated(
        membershipDefinition.name,
        "legacy-member",
        Map("email" -> Json.Null, "userId" -> firstUser.asJson)
      ),
      updated(applicationDefinition.name, "legacy-application", Map("userId" -> firstUser.asJson))
    )
    assertEquals(validate(legacy, linking*), Right(()))
    val linked = project(linking, legacy)
    assertEquals(AccessIdentity.validateState(TypedDb.detached(linked)), Right(()))
    assertEquals(
      Runtime
        .validateBootState(definitions, InvariantSet.empty, TypedDb.detached(linked)),
      Right(())
    )
    assertEquals(project(oldEvents ++ linking), linked)
    val linkedDb = TypedDb.detached[Any](linked)
    assertEquals(AdmittedUsers.find(firstUser)(using linkedDb).map(_.id), Some(firstUser))
    assertEquals(
      AppPeople
        .forUser(Users.find(firstUser)(using linkedDb).get)(using linkedDb)
        .applications
        .map(_.id),
      List(RefTo[AccessApplication]("legacy-application"))
    )

  test("a blocked account keeps its restriction when another User takes its old email"):
    val history = applicationCreated("blocked-attempt", Some(firstUser))
    val outcome: ApplicationOutcome =
      ApplicationOutcome.Blocked(Decision(DecidedBy.Person(otherEmail), appliedAt), None)
    val blocked = updated(
      applicationDefinition.name,
      "blocked-attempt",
      Map(
        "outcome" -> outcome.asJson
      )
    )
    val rename = updated(userDefinition.name, firstUser.value, Map("email" -> changedEmail.asJson))
    val reuse = userCreated(secondUser, originalEmail)
    val state = project(List(users.head, history, blocked, rename, reuse))
    given TypedDb[Any] = TypedDb.detached[Any](state)
    assertEquals(
      Runtime
        .validateBootState(definitions, InvariantSet.empty, TypedDb.detached(state)),
      Right(())
    )
    val original = AppPeople.access(changedEmail)
    val successor = AppPeople.access(originalEmail)
    assertEquals(original.userId, Some(firstUser))
    assertEquals(original.standing, AccessStanding.Blocked)
    assertEquals(
      original.blocked.map(_.application.id),
      Some(RefTo[AccessApplication]("blocked-attempt"))
    )
    assertEquals(successor.userId, Some(secondUser))
    assertEquals(successor.standing, AccessStanding.NeverAdmitted)
    assertEquals(successor.applications, Nil)
    assertEquals(
      Admission.enter(
        original,
        EntryRequest.SignUp,
        EntryPolicy.OpenSignUp(AdmissionRoles.none),
        ScopeRegistry.empty,
        appliedAt
      ),
      Left(AccessRefusal.Conflict(AccessStanding.Blocked))
    )

  test("changing and reusing User.email preserves admission and history by User ID"):
    val membership = membershipCreated("member", None, Some(firstUser), MembershipStatus.Active)
    val history = applicationCreated("application", Some(firstUser))
    val initial = project(List(users.head, membership, history))
    val rename = updated(userDefinition.name, firstUser.value, Map("email" -> changedEmail.asJson))
    val reuse = userCreated(secondUser, originalEmail)
    assertEquals(validate(initial, rename, reuse), Right(()))
    val changed = project(List(rename, reuse), initial)
    assertEquals(
      Runtime
        .validateBootState(definitions, InvariantSet.empty, TypedDb.detached(changed)),
      Right(())
    )
    given TypedDb[Any] = TypedDb.detached[Any](changed)
    assertEquals(AdmittedUsers.find(firstUser).map(_.email), Some(changedEmail))
    assertEquals(AdmittedUsers.find(secondUser), None)
    assert(AdmittedUsers.isAdmitted(firstUser))
    assert(!AdmittedUsers.isAdmitted(secondUser))
    assertEquals(AppPeople.access(originalEmail).membership, None)
    assertEquals(AppPeople.access(originalEmail).applications, Nil)
    assertEquals(
      AppPeople.access(changedEmail).applications.map(_.id),
      List(RefTo[AccessApplication]("application"))
    )
    assertEquals(AppPeople.access(changedEmail).applications.map(_.email), List(originalEmail))
    val first = Users.find(firstUser).getOrElse(fail("first User is missing"))
    val second = Users.find(secondUser).getOrElse(fail("second User is missing"))
    val firstAccess = AppPeople.forUser(first)
    assertEquals(firstAccess.userId, Some(firstUser))
    assertEquals(firstAccess.membership.map(_.id), Some(RefTo[AppMembership]("member")))
    assertEquals(firstAccess.applications.map(_.id), List(RefTo[AccessApplication]("application")))
    assertEquals(AppPeople.forUser(second).applications, Nil)
    assertEquals(AppPeople.forMembership(RefTo[AppMembership]("member")), Some(firstAccess))
    assertEquals(AppPeople.forMembership(RefTo[AppMembership]("missing")), None)
    assertEquals(firstAccess.membership.flatMap(_.user).map(_.id), Some(firstUser))
    assertEquals(firstAccess.applications.flatMap(_.user).map(_.id), List(firstUser))
    assertEquals(
      AppPeople.everyone.map(person => person.email -> person.userId).toMap,
      Map(changedEmail -> Some(firstUser), originalEmail -> Some(secondUser))
    )

  private val blockDecision = Decision(DecidedBy.Person(otherEmail), appliedAt)
  private val blockOutcome: ApplicationOutcome = ApplicationOutcome.Blocked(blockDecision, None)

  private def blockedApplication(id: String): Event =
    created(
      applicationDefinition.name,
      id,
      fields(
        NewAccessApplication(
          originalEmail,
          appliedAt,
          blockOutcome,
          Some(firstUser)
        )
      )
    )

  private def deleted(entity: EntityName, id: String): Event =
    Event.EntityDeleted(envelope(s"delete-$id"), entity, Ref(id), Version(1))

  test("membership determines standing while preserving earlier unlifted block history"):
    val blocked = project(List(blockedApplication("blocked")), userState)
    assertEquals(
      Runtime
        .validateBootState(definitions, InvariantSet.empty, TypedDb.detached(blocked)),
      Right(())
    )
    val statuses = List(
      invitation -> AccessStanding.Invited,
      removedInvitation -> AccessStanding.Removed,
      MembershipStatus.Active -> AccessStanding.Active,
      MembershipStatus.AwaitingApproval(appliedAt) -> AccessStanding.AwaitingApproval,
      MembershipStatus.Removed(RemovedFrom.Active) -> AccessStanding.Removed
    )
    statuses.foreach { case (status, standing) =>
      val member = membershipCreated("member", None, Some(firstUser), status)
      assertEquals(validate(blocked, member), Right(()))
      val admitted = project(List(member), blocked)
      assertEquals(
        Runtime.validateBootState(
          definitions,
          InvariantSet.empty,
          TypedDb.detached(admitted)
        ),
        Right(())
      )
      val person = AppPeople.access(originalEmail)(using TypedDb.detached[Any](admitted))
      assertEquals(person.standing, standing)
      assertEquals(person.applications.map(_.outcome), List(blockOutcome))
      val remove = deleted(membershipDefinition.name, "member")
      assertEquals(validate(admitted, remove), Right(()))
      val unadmitted = project(List(remove), admitted)
      assertEquals(
        AppPeople.access(originalEmail)(using TypedDb.detached[Any](unadmitted)).standing,
        AccessStanding.Blocked
      )
    }

  test("deletion and recreation of the same record ID cannot reassign a linked identity"):
    val member = membershipCreated("member", None, Some(firstUser), MembershipStatus.Active)
    val application = applicationCreated("application", Some(firstUser))
    val state = project(List(member, application), userState)
    val reassignments = List(
      List(
        deleted(membershipDefinition.name, "member"),
        membershipCreated("member", None, Some(secondUser), MembershipStatus.Active)
      ),
      List(
        deleted(applicationDefinition.name, "application"),
        applicationCreated("application", Some(secondUser))
      )
    )
    reassignments.foreach { events =>
      assertRejected(validate(state, events*), "INVALID_FORM")
      assertEquals(
        AccessIdentity
          .batchReassignmentErrors(
            TypedDb.detached(state),
            TypedDb.detached(project(events, state)),
            events.flatMap(Projection.changedRows)
          )
          .map(_.code.value),
        List("INVALID_FORM")
      )
    }
    val deletes = List(
      deleted(membershipDefinition.name, "member"),
      deleted(applicationDefinition.name, "application")
    )
    assertEquals(validate(state, deletes*), Right(()))
    assertEquals(
      AccessIdentity.batchReassignmentErrors(
        TypedDb.detached(state),
        TypedDb.detached(project(deletes, state)),
        deletes.flatMap(Projection.changedRows)
      ),
      Nil
    )
    assertEquals(validate(state, (deletes ++ List(member, application))*), Right(()))
