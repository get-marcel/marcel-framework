package marcel.test

import io.circe.Json
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.contracts.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.policy.*
import marcel.schema.*
import marcel.server.OperationRejectedBody
import marcel.values.*
import marcel.appaccess.*
import marcel.auth.*
import marcel.contracts.{AppServedContract, InvalidRequestBodyResponse}
import marcel.i18n.{Arg, DateFormat, Messages, TestMessages}
import munit.FunSuite
import sttp.tapir.{auth as endpointAuth, endpoint, header, path, paths, query}
import sttp.tapir.Schema.SName
import sttp.tapir.SchemaType.SCoproduct

import java.nio.file.Path
import java.time.{Instant, LocalDate, YearMonth}
import IntervalTestSupport.built

class AppServedContractConformanceSpec extends FunSuite:

  private val contract =
    OpenApiDocument(Path.of("contracts/openapi/framework-app-served.openapi.json"))

  private val bootstrapPath = "/__marcel/auth/bootstrap"
  private val administratorLinkPath = "/__marcel/auth/administrator-link"
  private val bootstrapStatusPath = "/__marcel/auth/bootstrap-status"
  private val schemaPath = "/__marcel/schema"
  private val nextWakePath = "/__marcel/admin/next-wake"
  private val nextJobPath = "/__marcel/next-job"
  private val jobsWakeResetPath = "/__marcel/admin/jobs/wake-reset"
  private val presenceWakeResetPath = "/__marcel/admin/presence/wake-reset"
  private val promotionPath = "/__marcel/admin/promotion"
  private val promotePath = "/__marcel/admin/promote"
  private val accessPath = "/__marcel/admin/access"

  private val owner = User(
    id = RefTo[User]("0190a7c2-0000-7000-8000-000000000001"),
    createdAt = Instant.ofEpochMilli(1791240381042L),
    updatedAt = Instant.ofEpochMilli(1791240381042L),
    email = Email.unsafe("owner@example.com"),
    isActive = true,
    scopes = PermissionScopes(Set(PermissionScope.MarcelAdmin))
  )

  private val everyArg: Map[String, Arg] = Map(
    "text" -> Arg.Text("Ana"),
    "translated" -> Arg.Translated("owner"),
    "count" -> Arg.Count(3L),
    "number" -> Arg.Number(BigDecimal("2.5")),
    "instant" -> Arg.Instant(Instant.ofEpochMilli(1791240381042L)),
    "date" -> Arg.Date(LocalDate.of(2026, 10, 5)),
    "month" -> Arg.Month(YearMonth.of(2026, 11), DateFormat.ShortMonthYear),
    "money" -> Arg.Money(1250L, "BRL")
  )

  private val everyOperationError: List[OperationError] = List(
    OperationError.Field("email", "TAKEN", TestMessages.text("{text} is taken", everyArg.toSeq*)),
    OperationError.Form(
      "FULL",
      TestMessages.inContext("booking", TestMessages.plural(2L, "{n} seat", "{n} seats"))
    ),
    OperationError.Reference(
      EntityName("Booking"),
      Ref("b-1"),
      "MISSING",
      TestMessages.inContext("booking", TestMessages.text("gone"))
    ),
    OperationError.Permission("FORBIDDEN", TestMessages.text("not yours")),
    OperationError.Conflict(Some("email"), "TAKEN", TestMessages.text("taken")),
    OperationError.Conflict(None, FrameworkErrors.AlreadyBootstrapped, TestMessages.text("done")),
    OperationError.defect(DefectCode.MissingSecret, "STRIPE_KEY is not bound")
  )

  private val bootstrapExamplesByStatus: Map[String, List[Json]] = Map(
    "200" -> List[BootstrapResponse](
      BootstrapResponse.SignedIn(owner, "jwt-1"),
      BootstrapResponse.Claimed(owner)
    ).map(_.asJson),
    "400" -> List(
      InvalidRequestBodyResponse("Invalid message body: Could not decode JSON: {\n  \n}").asJson
    ),
    "403" -> BootstrapForbiddenCode.values.toList.map(BootstrapForbiddenResponse(_).asJson),
    "422" -> (
      OperationRejectedBody.of(everyOperationError, Messages.source).asJson ::
        BootstrapCredentialsRejectedCode.values.toList
          .map(BootstrapCredentialsRejectedResponse(_, "sentence").asJson)
    ),
    "500" -> InternalErrorCode.values.toList.map(InternalErrorResponse(_, "failed").asJson)
  )

  private val administratorLinkExamplesByStatus: Map[String, List[Json]] =
    bootstrapExamplesByStatus.updated(
      "200",
      List(
        AdministratorLinkResponse.NotNeeded,
        AdministratorLinkResponse.Added,
        AdministratorLinkResponse.AwaitingPassword(
          "https://app.example.com/auth/reset-password#token=t"
        )
      ).map(_.asJson)
    )

  private val bootstrapStatusExamplesByStatus: Map[String, List[Json]] = Map(
    "200" -> List(
      BootstrapStatusResponse(
        needsFirstAdmin = true,
        claimMode = true,
        socialMethods = List(LoginMethod.GitHub, LoginMethod.Google),
        emailEnabled = false
      ).asJson
    )
  )

  private val everyFieldDef: Map[String, FieldDef] = Map(
    "title" -> FieldDef.Str(required = true),
    "seats" -> FieldDef.Num(required = true, kind = NumberKind.Integer, default = Some(2)),
    "rating" -> FieldDef.Num(required = false, kind = NumberKind.Decimal, default = Some(2.5)),
    "paid" -> FieldDef.Bool(required = false, default = Some(false)),
    "day" -> FieldDef.DateOnly(required = true),
    "startsAt" -> FieldDef.DateTime(required = false, default = Some(1791240381042L)),
    "price" -> FieldDef.Money(required = true, currency = "BRL", default = Some(1500L)),
    "length" -> FieldDef.Duration(required = true, default = Some(5_400_000L)),
    "slot" -> FieldDef.DateTimeInterval(
      required = true,
      default = Some(
        built(
          DateTimeInterval.exclusive(
            Instant.ofEpochMilli(1791240381042L),
            Instant.ofEpochMilli(1791243981042L)
          )
        )
      )
    ),
    "stay" -> FieldDef.DateInterval(
      required = false,
      IntervalEnd.Inclusive,
      default = Some(
        built(DateInterval.Inclusive.of(LocalDate.of(2026, 11, 1), LocalDate.of(2026, 11, 3)))
      )
    ),
    "season" -> FieldDef.MonthInterval(
      required = true,
      IntervalEnd.Inclusive,
      default = Some(
        built(MonthInterval.Inclusive.of(YearMonth.of(2026, 1), YearMonth.of(2026, 3)))
      )
    ),
    "hours" -> FieldDef.TimeOfDayInterval(required = false),
    "status" -> FieldDef.Enum(required = true, EnumName("Status"), List("Open", "Done")),
    "guest" -> FieldDef.Ref(required = true, entity = EntityName("Guest")),
    "room" -> FieldDef.Ref(false, EntityName("Room"), onDelete = OnDeleteRule.Cascade),
    "attachment" -> FieldDef.File(required = false),
    "details" -> FieldDef.Json(required = false)
  )

  private val everyFieldConstraint: List[FieldConstraint] = List(
    FieldConstraint.NonBlank,
    FieldConstraint.MinLength(2),
    FieldConstraint.MaxLength(80),
    FieldConstraint.Positive,
    FieldConstraint.NonNegative,
    FieldConstraint.Between(1, 10),
    FieldConstraint.Email,
    FieldConstraint.Url,
    FieldConstraint.Slug,
    FieldConstraint.Phone,
    FieldConstraint.HexColor,
    FieldConstraint.LocalTime,
    FieldConstraint.YearMonth,
    FieldConstraint.YearWeek
  )

  private val everyShapeSchemaDoc = SchemaDoc(
    entities = List(
      SchemaEntityDoc(
        EntityName("Booking"),
        Version(2),
        everyFieldDef,
        uniqueness = List(UniqueKey(List("guest", "day")), UniqueKey(List("title"), true)),
        fieldConstraints = Map("title" -> everyFieldConstraint),
        visibility = Some("owner: guest")
      ),
      SchemaEntityDoc(EntityName("Guest"), Version(1), Map("name" -> FieldDef.Str(true)))
    ),
    commands = List(SchemaCommandDoc("create_booking")),
    secrets = List(SchemaSecretDoc("SENDER", "Sender address", present = false, masked = false)),
    crons = List(
      SchemaCronDoc("nightly", "daily at 03:00 UTC", List("JobRequested(Cleanup)"), 0, None),
      SchemaCronDoc("reminder", "every 60000ms", List("JobRequested(Remind)"), 5, Some(3))
    ),
    queries = List(SchemaQueryDoc("bookings_by_day")),
    webhooks = SchemaWebhookHandshake.values.toList.map(handshake =>
      SchemaWebhookDoc(handshake.toString, s"/webhooks/$handshake", handshake)
    ),
    presenceTimeoutMs = 45000L
  )

  private val schemaExamplesByStatus: Map[String, List[Json]] = Map(
    "200" -> List(everyShapeSchemaDoc, SchemaDoc(Nil, Nil, Nil)).map(_.asJson)
  )

  private val adminAccessErrorExamplesByStatus: Map[String, List[Json]] = Map(
    "401" -> List(RequiresLoginResponse.Value.asJson),
    "403" -> List(MissingScopeResponse(PermissionScope.MarcelAdmin).asJson)
  )

  private val nextWakeExamplesByStatus: Map[String, List[Json]] =
    adminAccessErrorExamplesByStatus + (
      "200" -> List(
        NextWakeResponse(None, 0),
        NextWakeResponse(Some(Instant.ofEpochMilli(1791240381042L)), 2)
      )
        .map(_.asJson)
    )

  private val nextJobExamplesByStatus: Map[String, List[Json]] = Map(
    "200" -> List(NextJobResponse(None), NextJobResponse(Some(1200L))).map(_.asJson)
  )

  private val promotionExamplesByStatus: Map[String, List[Json]] =
    adminAccessErrorExamplesByStatus + (
      "200" -> PromotionStatus.values.toList.map(PromotionResponse(_).asJson)
    )

  private val promoteExamplesByStatus: Map[String, List[Json]] =
    adminAccessErrorExamplesByStatus ++ Map(
      "200" -> List(PromotionResponse(PromotionStatus.Promoted).asJson),
      "503" -> PromotionFailureCode.values.toList.map(PromotionFailedResponse(_).asJson)
    )

  private val everyStanding: List[InspectedStanding] =
    List(
      InspectedStanding.Active,
      InspectedStanding.AwaitingApproval,
      InspectedStanding.Removed,
      InspectedStanding.Declined,
      InspectedStanding.Blocked,
      InspectedStanding.NeverAdmitted
    ) ++ InvitationDelivery.values.toList.map(InspectedStanding.Invited(_))

  private val everyStandingPerson: List[InspectedPerson] =
    everyStanding.zipWithIndex.map((standing, index) =>
      InspectedPerson(
        email = Email.unsafe(s"person-$index@example.com"),
        standing = standing,
        roles = List(PermissionScope("Manager")),
        heldScopes = List(PermissionScope.MarcelAdmin, PermissionScope("Manager")),
        signInMethods = LoginMethod.values.toList.map(SignInMethod.Recognized(_)) :+
          SignInMethod.Unrecognized("okta")
      )
    )

  private val accessExamplesByStatus: Map[String, List[Json]] = Map(
    "200" -> List(
      AppAccessOverview(
        people = everyStandingPerson,
        scopes = List(
          RegisteredScope(PermissionScope("Manager"), ScopeOrigin.App),
          RegisteredScope(PermissionScope.MarcelAdmin, ScopeOrigin.Framework)
        ),
        policy = AccessPolicyOverview(
          entry = EntryOverview.ApprovalRequired(
            roles = List(PermissionScope("Waiter")),
            deciderRoles = List(PermissionScope("Manager"))
          ),
          authorities = ManagementReach.values.toList.map(reach =>
            PeopleAuthority(
              PermissionScope("Manager"),
              PeopleGrants(
                canInvite = reach != ManagementReach.Nobody,
                assignableRoles = AdmissionRoles.none,
                management = reach
              )
            )
          ),
          builderScopes = List(PermissionScope("Manager"), PermissionScope.MarcelAdmin)
        )
      ).asJson,
      AppAccessOverview(
        Nil,
        List(RegisteredScope(PermissionScope.MarcelAdmin, ScopeOrigin.Framework)),
        AccessPolicyOverview(EntryOverview.InviteOnly, Nil, List(PermissionScope.MarcelAdmin))
      ).asJson,
      AppAccessOverview(
        Nil,
        Nil,
        AccessPolicyOverview(EntryOverview.OpenSignUp(Nil), Nil, Nil)
      ).asJson
    ),
    "401" -> List(RequiresLoginResponse.Value.asJson),
    "403" -> List(SupervisorOnlyResponse.Value.asJson)
  )

  private val examplesByOperation = List(
    (bootstrapPath, "post", bootstrapExamplesByStatus),
    (administratorLinkPath, "post", administratorLinkExamplesByStatus),
    (bootstrapStatusPath, "get", bootstrapStatusExamplesByStatus),
    (schemaPath, "get", schemaExamplesByStatus),
    (nextWakePath, "get", nextWakeExamplesByStatus),
    (nextJobPath, "get", nextJobExamplesByStatus),
    (jobsWakeResetPath, "post", adminAccessErrorExamplesByStatus),
    (presenceWakeResetPath, "post", adminAccessErrorExamplesByStatus),
    (promotionPath, "get", promotionExamplesByStatus),
    (promotePath, "post", promoteExamplesByStatus),
    (accessPath, "get", accessExamplesByStatus)
  )

  private val bodilessStatusesByOperation = Map(
    (jobsWakeResetPath, "post") -> Set("204"),
    (presenceWakeResetPath, "post") -> Set("204")
  )

  private lazy val floor: FrameworkFloor = FrameworkFloor.committed

  private def assertConforms(schema: Json, payload: Json, location: String): Unit =
    assertEquals(contract.violations(schema, payload), Nil, s"$location: ${payload.noSpaces}")

  test("every documented JSON response status has examples") {
    examplesByOperation.foreach { (path, method, examplesByStatus) =>
      assertEquals(contract.jsonStatusesOf(path, method), examplesByStatus.keySet, s"$method $path")
    }
  }

  test("every example encoded by the production codecs conforms to its response schema") {
    examplesByOperation.foreach { (path, method, examplesByStatus) =>
      examplesByStatus.foreach { (status, examples) =>
        val schema = contract.responseSchema(path, method, status)
        examples.foreach(assertConforms(schema, _, s"$method $path $status"))
      }
    }
  }

  test("every variant documented at a status has an example of its own") {
    examplesByOperation.foreach { (path, method, examplesByStatus) =>
      examplesByStatus.foreach { (status, examples) =>
        contract
          .variantSchemas(contract.responseSchema(path, method, status))
          .foreach(variantSchema =>
            assert(
              examples.exists(contract.violations(variantSchema, _).isEmpty),
              s"$method $path $status has no example of ${variantSchema.noSpaces}"
            )
          )
      }
    }
  }

  test("each field definition selects the schema variant its wire kind names") {
    import SchemaWireCodecs.given
    val coproduct = SchemaContract.fieldDefSchema.schemaType match
      case union: SCoproduct[FieldDef] => union
      case other => fail(s"expected a coproduct, got $other")
    val variantByKind = coproduct.discriminator.toList
      .flatMap(_.mapping)
      .map((kind, variant) => kind -> variant.name)
      .toMap
    def variantOf(fieldDef: FieldDef): Option[SName] =
      coproduct.subtypeSchema(fieldDef).flatMap(_.schema.name)

    assertEquals(
      variantOf(FieldDef.Num(required = true, kind = NumberKind.Integer)),
      Some(SName("marcel.FieldDefinitionInteger"))
    )
    assertEquals(
      variantOf(FieldDef.Num(required = true, kind = NumberKind.Decimal)),
      Some(SName("marcel.FieldDefinitionNumber"))
    )
    everyFieldDef.values.foreach { fieldDef =>
      val kind = fieldDef.asJson.hcursor.get[String]("kind").fold(throw _, identity)
      assertEquals(variantOf(fieldDef), Some(variantByKind(kind)), fieldDef.toString)
    }
  }

  test("the untagged bootstrap response tells its shapes apart by their keys") {
    val responseSchema = contract.responseSchema(bootstrapPath, "post", "200")
    List(
      Json.obj("user" -> owner.asJson),
      Json.obj("ok" -> false.asJson, "user" -> owner.asJson),
      Json.obj("ok" -> true.asJson, "user" -> owner.asJson, "token" -> "jwt-1".asJson)
    ).foreach(payload =>
      assert(contract.violations(responseSchema, payload).nonEmpty, payload.noSpaces)
    )
    assert(decode[BootstrapResponse]("""{"ok":false,"user":{}}""").isLeft)
  }

  test("a passwordless request is documented and read with the password absent or null") {
    val requestBodySchema = contract.requestSchema(bootstrapPath, "post")
    List(
      Json.obj("token" -> "t".asJson, "email" -> "owner@example.com".asJson),
      Json.obj(
        "token" -> "t".asJson,
        "email" -> "owner@example.com".asJson,
        "password" -> Json.Null
      )
    ).foreach { passwordlessRequest =>
      assertConforms(requestBodySchema, passwordlessRequest, "passwordless request")
      assertEquals(
        decode[BootstrapRequest](passwordlessRequest.noSpaces),
        Right(BootstrapRequest("t", owner.email, password = None))
      )
    }
  }

  test("the document describes exactly the endpoints the framework declares") {
    val declaredOperations = AppServedContract.documentedEndpoints.map(declared =>
      (declared.info.name, declared.showPathTemplate())
    )
    val documentedOperations =
      examplesByOperation.map((path, method, _) => (contract.operationId(path, method), path))
    assertEquals(declaredOperations, documentedOperations)
    assertEquals(contract.paths, examplesByOperation.map(_._1).toSet)
  }

  test("only an endpoint with a decodable input documents the decode-failure 400") {
    val decodeFailureOutputs = AppServedContract.documentedEndpoints.map(documented =>
      documented.info.name -> AppServedContract
        .decodeFailureOutput(documented.securityInput.and(documented.input))
        .isDefined
    )
    assertEquals(
      decodeFailureOutputs.filter(_._2).map(_._1),
      List(Some("bootstrapFirstAdmin"), Some("createAdministratorLink"))
    )
    assert(
      AppServedContract.decodeFailureOutput(endpoint.get.in(query[Int]("limit")).input).isDefined
    )
    assert(
      AppServedContract.decodeFailureOutput(endpoint.get.in(header[String]("X-Id")).input).isDefined
    )
    assert(
      AppServedContract.decodeFailureOutput(endpoint.get.in(path[Int]("id")).input).isDefined
    )
    assert(AppServedContract.decodeFailureOutput(endpoint.get.in(paths).input).isDefined)
    assert(
      AppServedContract
        .decodeFailureOutput(endpoint.get.securityIn(endpointAuth.bearer[String]()).securityInput)
        .isDefined
    )
    assert(AppServedContract.decodeFailureOutput(endpoint.get.input).isEmpty)
  }

  test("the wake-reset endpoints document their success as a bodiless 204") {
    examplesByOperation.foreach { (path, method, examplesByStatus) =>
      assertEquals(
        contract.statusesOf(path, method) -- examplesByStatus.keySet,
        bodilessStatusesByOperation.getOrElse((path, method), Set.empty),
        s"$method $path"
      )
    }
  }

  test("every field definition and constraint variant has an example of its own") {
    val bookingJson = everyShapeSchemaDoc.asJson.hcursor.downField("entities").downN(0)
    def valuesAt(cursor: io.circe.ACursor): List[Json] =
      cursor.focus.toList.flatMap(json =>
        json.asObject.map(_.values.toList).orElse(json.asArray.map(_.toList)).toList.flatten
      )
    val fieldDefExamples = valuesAt(bookingJson.downField("fields"))
    val constraintExamples = valuesAt(bookingJson.downField("fieldConstraints").downField("title"))
    List("FieldDefinition" -> fieldDefExamples, "FieldConstraint" -> constraintExamples).foreach {
      (component, examples) =>
        contract
          .variantSchemas(Json.obj("$ref" -> s"#/components/schemas/$component".asJson))
          .foreach(variantSchema =>
            assert(
              examples.exists(contract.violations(variantSchema, _).isEmpty),
              s"$component has no example of ${variantSchema.noSpaces}"
            )
          )
    }
  }

  test("a schema reads back exactly what HEAD writes") {
    assertEquals(everyShapeSchemaDoc.asJson.as[SchemaDoc], Right(everyShapeSchemaDoc))
  }

  test("every floor payload conforms to the response schema of its status") {
    floor.payloads.foreach { payload =>
      val (path, method) = contract.operationWithId(payload.operationId)
      val status = payload.status.toString
      if payload.body.isNull then
        assert(
          bodilessStatusesByOperation.get((path, method)).exists(_.contains(status)),
          s"floor ${payload.name}"
        )
      else assertConforms(contract.responseSchema(path, method, status), payload.body, payload.name)
    }
  }
