package marcel.cli.apicard

import cats.data.NonEmptySet
import io.circe.syntax.*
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
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.inspection.readers.*
import marcel.cli.inspection.tasty.*
import marcel.cli.report.*
import munit.FunSuite

/** Covers API card assembly and rendering. */
class ApiCardSpec extends FunSuite:

  private val somewhere = SourceLocation("shared/App.scala", 1)

  private def operation(
      ref: String,
      kind: OperationKind,
      argumentRef: String,
      resultType: Option[String] = None
  ): ActualOperation =
    ActualOperation(
      ref = ref,
      kind = kind,
      arguments = List(ActualField("serviceId", "RefTo[Service]", "RefTo[Service]")),
      resultType = resultType.map(spelled => ActualResultType(spelled, spelled)),
      access = SpecAccess.Declared(ActualAccess.Public),
      handler = None,
      specSource = somewhere,
      argumentSource = somewhere,
      argumentRef = Some(argumentRef)
    )

  private def handler(ref: String, operationRef: String, registered: Boolean): ActualHandler =
    ActualHandler(ref, s"app.$ref", List(operationRef), somewhere, registered)

  private val snapshot = AppContractSnapshot(
    entities = List(
      ActualEntity(
        "Booking",
        List(ActualField("startAt", "Instant", "Instant")),
        somewhere,
        unique = List(ActualUnique(List("professionalId", "startAt"), normalized = false)),
        ownership = Some("customerId"),
        visibility = ActualVisibility.Owner
      ),
      ActualEntity("Draft", List(ActualField("note", "String", "String")), somewhere)
    ),
    operations = List(
      operation("CreateBookingCommand", OperationKind.Command, "CreateBookingCommand"),
      // Spec object and argument type have different names.
      operation(
        "LookupAppointmentQuery",
        OperationKind.ExternalQuery,
        "LookupAppointmentArgs",
        Some("List[Booking]")
      ),
      operation("OpenSlotCountQuery", OperationKind.LiveQuery, "OpenSlotCountArgs", Some("Long"))
    ),
    handlers = List(
      handler("CreateBookingHandler", "CreateBookingCommand", registered = true),
      handler("LookupAppointmentHandler", "LookupAppointmentQuery", registered = false)
    ),
    schemaLabels = List(ActualSchemaLabel("Booking", "bookings")),
    products = List(
      ActualProduct(
        "LookupAppointmentArgs",
        List(ActualField("serviceId", "RefTo[Service]", "RefTo[Service]")),
        somewhere
      ),
      // Entities are products and must not be listed twice.
      ActualProduct("Booking", List(ActualField("startAt", "Instant", "Instant")), somewhere)
    )
  )

  private val facts = ApiCardFacts(
    effects = List(
      ExtractedEffect(
        "BookingEmailRequested",
        List(ActualField("to", "Email", "Email")),
        EffectDeliveryDeclaration.Captured(EffectDelivery.ProviderIdempotent),
        somewhere
      )
    ),
    errorCodes = List(
      ExtractedErrorCode(
        "SLOT_TAKEN",
        OperationErrorVariant.Conflict,
        Some("CreateBookingCommand"),
        somewhere
      ),
      ExtractedErrorCode(
        "SLOT_IN_PAST",
        OperationErrorVariant.Field,
        Some("CreateBookingHandler"),
        somewhere
      ),
      ExtractedErrorCode(
        "BOOKING_NOT_FOUND",
        OperationErrorVariant.Reference,
        Some("Errors"),
        somewhere
      ),
      ExtractedErrorCode("ORPHAN", OperationErrorVariant.Form, None, somewhere)
    )
  )

  private val card = ApiCard.from(snapshot, facts)

  test("a query's wire name is the spec object, never the args type") {
    val query = card.queries.find(_.specRef == "LookupAppointmentQuery").getOrElse(fail("missing"))
    assertEquals(
      query.wireName,
      SpecWireName.Known("LookupAppointmentQuery", WireNameOrigin.Derived)
    )
    // Build the args type; send the request under the wire name.
    assertEquals(query.argumentsRef, "LookupAppointmentArgs")
  }

  test("commands and queries are split by their snapshot kind") {
    assertEquals(card.commands.map(_.specRef), List("CreateBookingCommand"))
    assertEquals(card.queries.map(_.specRef), List("LookupAppointmentQuery"))
    assertEquals(card.liveQueries.map(_.specRef), List("OpenSlotCountQuery"))
  }

  test("a spec that overrides `name` carries the override, not the derivation") {
    val overridden = ApiCard.from(
      snapshot,
      facts.copy(specNameDeclarations =
        List(SpecNameDeclaration.Literal("CreateBookingCommand", "place-booking"))
      )
    )
    assertEquals(
      overridden.commands.map(_.wireName),
      List(SpecWireName.Known("place-booking", WireNameOrigin.Declared))
    )
  }

  test("error codes are attributed to the spec object and its handler, and to nothing else") {
    val command = card.commands.head
    // Only errors declared by this spec or handler are attributed.
    assertEquals(command.errorCodes.map(_.code), List("SLOT_IN_PAST", "SLOT_TAKEN"))
    // Shared catalog errors have no operation owner.
    assert(!command.errorCodes.exists(_.code == "BOOKING_NOT_FOUND"))
    // Keep un-attributed errors in the full catalog.
    assertEquals(
      card.errorCatalog.map(_.code),
      List("BOOKING_NOT_FOUND", "ORPHAN", "SLOT_IN_PAST", "SLOT_TAKEN")
    )
  }

  test("handler registration travels with the operation") {
    assert(card.commands.head.isHandlerRegistered)
    // An unregistered handler cannot dispatch and answers 404.
    assert(!card.queries.head.isHandlerRegistered)
  }

  test("schema membership and entity metadata reach the card") {
    val booking = card.entities.find(_.ref == "Booking").getOrElse(fail("Booking missing"))
    assert(booking.isInSchema)
    assertEquals(booking.ownership, Some("customerId"))
    assertEquals(booking.readVisibility, ActualVisibility.Owner)
    assertEquals(booking.unique.map(_.fields), List(List("professionalId", "startAt")))
    // Entities outside Schema have no projection.
    assert(!card.entities.find(_.ref == "Draft").exists(_.isInSchema))
  }

  test("entities are not repeated in the payload-type section") {
    assertEquals(card.products.map(_.ref), List("LookupAppointmentArgs"))
  }

  test("the card names what it does not cover") {
    assert(card.outOfScope.exists(_.surface.contains("Model/Msg")))
    assert(card.outOfScope.exists(_.surface == "routes"))
  }

  test("the whole card round-trips through JSON") {
    assertEquals(card.asJson.as[ApiCard], Right(card))
  }

  test("every effect delivery declaration round-trips") {
    val values = List(
      EffectDeliveryDeclaration.Captured(EffectDelivery.ProviderIdempotent),
      EffectDeliveryDeclaration.Captured(EffectDelivery.AtMostOnce),
      EffectDeliveryDeclaration.Materialized(EffectDelivery.ProviderIdempotent),
      EffectDeliveryDeclaration.Undeclared
    )
    values.foreach(value => assertEquals(value.asJson.as[EffectDeliveryDeclaration], Right(value)))
  }

  test("the human rendering states the wire-name rule and shows both names") {
    val text = card.renderHuman
    assert(text.contains("POST /__marcel/commands/<wire name>"), text)
    assert(text.contains("POST /__marcel/queries/<wire name>"), text)
    assert(text.contains("LIVE QUERIES — watched by a page over sync, no HTTP route"), text)
    assert(
      text.linesIterator.contains("2 entities, 1 command, 1 query, 1 live query, 1 effect."),
      text
    )
    assert(text.contains("LookupAppointmentQuery"), text)
    assert(text.contains("args type: LookupAppointmentArgs"), text)
    assert(text.contains("SLOT_TAKEN"), text)
    assert(text.contains("BookingEmailRequested"), text)
    assert(text.contains("NOT registered"), text)
    assert(text.contains("NOT IN THIS CARD"), text)
  }

  test("an uninspectable wire name is rendered as unknown, not as the derived name") {
    val text = ApiCard
      .from(
        snapshot,
        facts.copy(specNameDeclarations =
          List(SpecNameDeclaration.Uninspectable("CreateBookingCommand"))
        )
      )
      .renderHuman
    assert(text.contains("<uninspectable>"), text)
  }

  test("an access line names the kind, the sorted scopes, or why the access is unknown") {
    def accessLines(access: SpecAccess): List[String] =
      val command = operation("CreateBookingCommand", OperationKind.Command, "CreateBookingCommand")
      ApiCard
        .from(snapshot.copy(operations = List(command.copy(access = access))), ApiCardFacts())
        .renderHuman
        .linesIterator
        .map(_.trim)
        .filter(_.startsWith("access:"))
        .toList
    val outOfOrder = ActualAccess.Scoped(NonEmptySet.of("staff", "admin"), ScopeMode.Any)
    assertEquals(
      accessLines(SpecAccess.Declared(outOfOrder)),
      List("access: scoped any-of [admin, staff]")
    )
    assertEquals(
      accessLines(
        SpecAccess.Declared(ActualAccess.Scoped(NonEmptySet.of("staff", "admin"), ScopeMode.All))
      ),
      List("access: scoped all-of [admin, staff]")
    )
    assertEquals(
      accessLines(SpecAccess.Declared(ActualAccess.Scoped(NonEmptySet.of("admin"), ScopeMode.All))),
      List("access: scoped [admin]")
    )
    assertEquals(
      accessLines(SpecAccess.Uninspectable),
      List("access: uninspectable (the spec declares no `access` member)")
    )
    assertEquals(accessLines(SpecAccess.Declared(ActualAccess.Custom)), List("access: custom"))
    assertEquals(
      accessLines(SpecAccess.Declared(ActualAccess.UnreadableScope)),
      List("access: scoped (scope unreadable)")
    )
  }

  test("the access section names the entry, approvers, builder roles and authorities") {
    val manager = PermissionScope("Manager")
    val member = PermissionScope("Member")
    val admitted = AdmissionRoles.of(Set(member)).fold(reserved => fail(s"$reserved"), identity)
    val access = DeclaredAccess(
      AccessPolicy(
        EntryPolicy.ApprovalRequired(admitted),
        ApprovalAuthority.DeclaredFor(NonEmptySet.one(manager)),
        List(
          PeopleAuthority(
            manager,
            PeopleGrants(canInvite = true, admitted, ManagementReach.WithinAssignableRoles)
          )
        )
      ),
      builderRoles = Set(manager)
    )
    val source = SourceLocation("shared/ContractAccess.scala", 9)
    val read = ApiCard.from(
      AppContractSnapshot(access = List(ActualAccessDeclaration.Read(access, source))),
      ApiCardFacts()
    )
    assertEquals(read.asJson.as[ApiCard], Right(read))
    assertEquals(
      read.renderHuman.linesIterator
        .dropWhile(_ != "ACCESS  shared/ContractAccess.scala:9")
        .take(6)
        .toList,
      List(
        "ACCESS  shared/ContractAccess.scala:9",
        "  entry: approval required, granting member",
        "  applications decided by: manager",
        "  builder roles: manager, marcel:admin",
        "  people authority:",
        "    manager: invites, assigns member, manages within-assignable-roles"
      )
    )
    val unreadable = ApiCard.from(
      AppContractSnapshot(
        access =
          List(ActualAccessDeclaration.Unreadable(UnreadableAccess.NotDeclaredAccess, source))
      ),
      ApiCardFacts()
    )
    assert(
      unreadable.renderHuman.contains(
        "ACCESS  shared/ContractAccess.scala:9\n" +
          "  unreadable: the access is not a DeclaredAccess(...) the app declares"
      )
    )
    val withoutBuilderRoles = ApiCard.from(
      AppContractSnapshot(
        access = List(ActualAccessDeclaration.Read(access.copy(builderRoles = Set.empty), source))
      ),
      ApiCardFacts()
    )
    assert(withoutBuilderRoles.renderHuman.contains("  builder roles: marcel:admin\n"))
  }

  test("an empty workspace renders a card with no invented sections") {
    val text = ApiCard.from(AppContractSnapshot(), ApiCardFacts()).renderHuman
    assert(!text.contains("ENTITIES"), text)
    assert(!text.contains("COMMANDS"), text)
    // Exclusions distinguish an empty card from uncovered surfaces.
    assert(text.contains("NOT IN THIS CARD"), text)
  }

  test("temporal offsets render as the direction the rule reads") {
    assertEquals(ApiCardRendering.offsetOf(0), "at the anchor")
    assertEquals(ApiCardRendering.offsetOf(-86400000L), "-24h")
    assertEquals(ApiCardRendering.offsetOf(900000L), "+15m")
    assertEquals(ApiCardRendering.offsetOf(-5400000L), "-1h30m")
    assertEquals(ApiCardRendering.offsetOf(30000L), "+30s")
  }
