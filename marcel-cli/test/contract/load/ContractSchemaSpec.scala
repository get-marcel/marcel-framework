package marcel.cli.contract.load

import io.circe.{ACursor, Json}
import io.circe.parser.parse
import io.circe.syntax.*
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

/** The structural guarantees the validator leaves to the JSON Schema. */
final class ContractSchemaSpec extends FunSuite:
  private val schemaPath = Path.of("framework/contract/app-contract.schema.json")

  private def previousContract: String =
    ContractUpgrade.current(
      Files.readString(
        Path.of("marcel-cli/test/contract/load/fixtures/app-contract-v10-before-hex-color.json")
      )
    )

  test("week is a temporal shape and the previous contract remains readable"):
    val previous = io.circe.parser
      .decode[ContractDocument](previousContract)
      .fold(error => fail(error.getMessage), identity)
    assertEquals(violationLocations(set(document, typePath(0), json("""{"kind":"week"}"""))), Nil)
    assertEquals(io.circe.parser.decode[ValueShape]("""{"kind":"week"}"""), Right(ValueShape.Week))
    assertEquals(
      io.circe.parser.decode[ContractDocument](previous.asJson.noSpaces),
      Right(previous)
    )

  test("file is a shape the schema accepts and the model decodes"):
    assertEquals(violationLocations(set(document, typePath(0), json("""{"kind":"file"}"""))), Nil)
    assertEquals(io.circe.parser.decode[ValueShape]("""{"kind":"file"}"""), Right(ValueShape.File))

  test("file-content is a shape the schema accepts and the model decodes"):
    val shape = """{"kind":"file-content"}"""
    assertEquals(violationLocations(set(document, typePath(0), json(shape))), Nil)
    assertEquals(io.circe.parser.decode[ValueShape](shape), Right(ValueShape.FileContent))

  test("transition titles accept nonblank source text and retain previous contracts") {
    val previous = json(previousContract)
    assertEquals(violationLocations(previous), Nil)
    val bookingIndex = previous.hcursor
      .downField("model")
      .get[List[Json]]("entities")
      .toOption
      .toList
      .flatten
      .indexWhere(_.hcursor.get[String]("id") == Right("booking"))
    assert(bookingIndex >= 0)
    val path = s"model.entities.$bookingIndex.lifecycle.transitions.0.title"
    assertEquals(violationLocations(set(previous, path, "Cancel booking".asJson)), Nil)
    assertEquals(violationLocations(set(previous, path, Json.Null)), Nil)
    assert(violationLocations(set(previous, path, " \u200b ".asJson)).nonEmpty)
  }

  test("hex-color is explicit while all previous text formats retain their meanings") {
    val previousRaw = previousContract
    assertEquals(violationLocations(json(previousRaw)), Nil)
    val previous = io.circe.parser
      .decode[ContractDocument](previousRaw)
      .fold(error => fail(error.getMessage), identity)
    val previousTextTypes = previous.model.entities.flatMap(_.fields).map(_.`type`).collect {
      case shape: ValueShape.Text => shape
    }
    assertEquals(
      previousTextTypes.map(_.format).toSet,
      Set(TextFormatKind.Plain, TextFormatKind.Email)
    )
    List(
      ("plain", TextFormatKind.Plain),
      ("email", TextFormatKind.Email),
      ("url", TextFormatKind.Url),
      ("slug", TextFormatKind.Slug),
      ("phone", TextFormatKind.Phone)
    ).foreach { (wire, format) =>
      assertEquals(
        io.circe.parser.decode[ValueShape](s"""{"kind":"text","format":"$wire"}"""),
        Right(ValueShape.Text(format = format))
      )
    }
    val explicit = set(document, "model.entities.0.fields.0.type.format", "hex-color".asJson)
    assertEquals(violationLocations(explicit), Nil)
    assertEquals(
      io.circe.parser.decode[ValueShape]("""{"kind":"text","format":"hex-color"}"""),
      Right(ValueShape.Text(format = TextFormatKind.HexColor))
    )
  }

  private def json(raw: String): Json = parse(raw).getOrElse(fail(s"invalid fixture: $raw"))

  private def violationLocations(document: Json): List[String] =
    JsonSchemaCheck.run(schemaPath, document.noSpaces) match
      case JsonSchemaCheck.Outcome.Checked(violations) => violations.map(_.instanceLocation)
      case JsonSchemaCheck.Outcome.ToolFailed(message) => fail(message)

  private def cursorAt(document: Json, steps: List[String]): ACursor =
    steps.foldLeft(document.hcursor: ACursor)((cursor, step) =>
      step.toIntOption.fold(cursor.downField(step))(cursor.downN)
    )

  private def edited(document: Json, path: String)(edit: Json => Json): Json =
    val steps = path.split('.').toList
    cursorAt(document, steps.init).withFocus(edit).top.getOrElse(fail(s"no parent for $path"))

  private def set(document: Json, path: String, value: Json): Json =
    edited(document, path)(_.mapObject(_.add(path.split('.').last, value)))

  private def removed(document: Json, path: String): Json =
    edited(document, path)(_.mapObject(_.remove(path.split('.').last)))

  private val order = json(
    """{"id": "order", "title": "Order", "ref": "Order", "description": "An order.",
      |"recordKind": "current-state", "durability": "durable", "visibility": {"kind": "authenticated"},
      |"unique": [{"fields": ["note"]}],
      |"fields": [
      |  {"name": "note", "label": "Note", "type": {"kind": "text", "format": "plain"}},
      |  {"name": "length", "label": "Length", "type": {"kind": "duration", "unit": "minutes"}},
      |  {"name": "price", "label": "Price", "type": {"kind": "money", "currency": "BRL"}},
      |  {"name": "weight", "label": "Weight", "type": {"kind": "decimal", "scale": 2}},
      |  {"name": "seats", "label": "Seats", "type": {"kind": "integer", "allowedValues": [2, 4]}},
      |  {"name": "ticketId", "label": "Ticket", "type": {"kind": "reference", "entity": "ticket"},
      |   "referenceSemantics": {"kind": "identity", "onDelete": "restrict", "capturedFields": []}},
      |  {"name": "startAt", "label": "Start", "type": {"kind": "datetime"}}
      |]}""".stripMargin
  )

  private val ticket = json(
    """{"id": "ticket", "title": "Ticket", "ref": "Ticket", "description": "A ticket.",
      |"recordKind": "lifecycle-record", "durability": "durable", "visibility": {"kind": "authenticated"},
      |"fields": [{"name": "status", "label": "Status", "type": {"kind": "enum", "enum": "ticket-status"}}],
      |"lifecycle": {"field": "status", "enum": "ticket-status", "initial": "open", "transitions": [
      |  {"id": "close", "from": ["open"], "to": "closed", "ref": "TicketCloseCommand",
      |   "facts": [{"entity": "order", "subjectField": "ticketId", "fromField": "note", "toField": "note"}]}
      |]}}""".stripMargin
  )

  private val ticketStatus = json(
    """{"id": "ticket-status", "title": "Status", "ref": "TicketStatus", "description": "Where it is.",
      |"values": [{"id": "open", "title": "Open", "ref": "Open", "description": "Open."}]}""".stripMargin
  )

  private val role = json(
    """{"id": "admin", "title": "Admin", "scope": "admin", "description": "A."}"""
  )

  private val command = json(
    """{"id": "book", "title": "Book", "type": "command", "ref": "BookCommand",
      |"access": {"kind": "scoped", "roles": ["admin"], "mode": "any"},
      |"effects": [{"kind": "emit-event", "ref": "Booked"}], "schedule": "none",
      |"result": null, "route": null, "shows": [], "triggers": [], "uses": []}""".stripMargin
  )

  private val query = json(
    """{"id": "orders", "title": "Orders", "type": "external-query", "ref": "OrdersQuery",
      |"access": {"kind": "owner", "argument": "orderId", "entity": "order"},
      |"args": [{"name": "orderId", "label": "Order", "type": {"kind": "reference", "entity": "order"}}],
      |"result": {"kind": "boolean"}, "effects": [], "route": null, "shows": []}""".stripMargin
  )

  private val page = json(
    """{"id": "home", "title": "Home", "type": "navigation", "ref": "HomePage", "route": "/",
      |"shows": ["order"], "triggers": ["book"], "uses": ["orders"],
      |"args": [], "result": null, "effects": []}""".stripMargin
  )

  private val rule = json(
    """{"id": "window", "title": "Window", "appliesTo": ["book"], "severity": "blocking",
      |"enforcement": [
      |  {"kind": "write-constraint", "code": "FROZEN", "entity": "order", "verbs": ["update"]},
      |  {"kind": "min-time-before", "code": "TOO_LATE", "entity": "order", "anchor": {"field": "startAt"},
      |   "atLeast": {"amount": 3, "unit": "hours"}}
      |]}""".stripMargin
  )

  private val reminder = json(
    """{"id": "remind", "title": "Remind", "description": "Reminds.", "appliesTo": ["book"],
      |"entity": "order", "key": "remind/soon", "anchor": {"field": "startAt"}, "whenAlreadyPast": "skip",
      |"action": {"kind": "escalate", "steps": [
      |  {"key": "first", "title": "First", "offset": {"kind": "at"}, "emits": [{"ref": "Reminded"}]}
      |]}}""".stripMargin
  )

  private val accessPolicy = json(
    """{"entry": {"kind": "approval-required", "initialRoles": [], "approvers": ["admin"]},
      |"authorities": [
      |  {"role": "admin", "canInvite": true, "assignableRoles": [], "management": "everyone"}
      |], "builderRoles": ["admin"]}""".stripMargin
  )

  private val document: Json = Json.obj(
    "schemaVersion" -> ContractDocument.CurrentSchemaVersion.asJson,
    "app" -> "Orders".asJson,
    "description" -> "Takes orders.".asJson,
    "identity" -> "logged-in".asJson,
    "accessPolicy" -> accessPolicy,
    "model" -> Json.obj(
      "entities" -> Json.arr(order, ticket),
      "enums" -> Json.arr(ticketStatus),
      "roles" -> Json.arr(role)
    ),
    "domains" -> Json.arr(
      Json.obj(
        "id" -> "main".asJson,
        "cases" -> Json.arr(command, query, page),
        "rules" -> Json.arr(rule),
        "diagrams" -> Json.arr()
      )
    ),
    "temporalRules" -> Json.arr(reminder)
  )

  private val commandPath = "domains.0.cases.0"
  private val queryPath = "domains.0.cases.1"
  private val pagePath = "domains.0.cases.2"
  private val orderPath = "model.entities.0"
  private val ticketPath = "model.entities.1"
  private val lifecyclePath = s"$ticketPath.lifecycle"
  private val transitionPath = s"$lifecyclePath.transitions.0"
  private val ticketIdPath = s"$orderPath.fields.5.referenceSemantics"
  private val enforcementPath = "domains.0.rules.0.enforcement"
  private val actionPath = "temporalRules.0.action"
  private val stepPath = s"$actionPath.steps.0"

  private def typePath(fieldIndex: Int): String = s"$orderPath.fields.$fieldIndex.type"

  private final case class Rejection(description: String, invalid: Json, location: String):
    def reportedAt(ancestor: String): Rejection = copy(location = ancestor)

  private def setting(description: String, path: String, value: Json): Rejection =
    Rejection(description, set(document, path, value), path)

  private def omitting(description: String, path: String, ancestor: String): Rejection =
    Rejection(description, removed(document, path), ancestor)

  private def strings(values: String*): Json = Json.arr(values.map(_.asJson)*)

  private val emptyList = Json.arr()
  private val emitSeen = Json.arr(json("""{"kind": "emit-event", "ref": "Seen"}"""))
  private val orderArgument = Json.arr(
    json("""{"name": "orderId", "label": "Order", "type": {"kind": "boolean"}}""")
  )
  private val orderOwner = json("""{"kind": "owner", "argument": "orderId", "entity": "order"}""")
  private def patchArgument(extra: String = ""): Json = json(
    s"""{"name": "order", "label": "Order", "type": {"kind": "patch", "entity": "order",
       |"shape": "OrderNote", "fields": ["note"]}$extra}""".stripMargin
  )
  private val ticketLifecycle = ticket.hcursor.downField("lifecycle").focus.getOrElse(Json.Null)
  private val emitNothing = json("""{"kind": "emit", "emits": []}""")
  private val negativeCardinality = json("""{"min": -1}""")

  private def listOf(negativeBound: String): Json =
    json(s"""{"kind": "list", "items": {"kind": "boolean"}, "$negativeBound": -1}""")
  private val statusCapture = Json.arr(json("""{"source": "status", "target": "note"}"""))

  private val entryPath = "accessPolicy.entry"
  private val authorityPath = "accessPolicy.authorities.0"
  private val marcelAdminRole =
    setting("the framework's marcel:admin as a role", "model.roles.0.scope", "marcel:admin".asJson)

  private val blankAppTitle = setting("a blank app title", "app", " ".asJson)
  private val blankAppDescription = setting("a blank app description", "description", "\t".asJson)

  private val rejections: List[Rejection] = List(
    setting("an older schema version", "schemaVersion", 7.asJson),
    blankAppTitle,
    blankAppDescription,
    setting("a command ref without the Command suffix", s"$commandPath.ref", "Book".asJson),
    setting("a command with a result", s"$commandPath.result", json("""{"kind": "boolean"}""")),
    setting("a command without effects", s"$commandPath.effects", emptyList),
    omitting("a command that omits effects", s"$commandPath.effects", commandPath),
    setting("a command with a route", s"$commandPath.route", "/book".asJson),
    setting("a command that shows an entity", s"$commandPath.shows", strings("order")),
    setting("a command that triggers a command", s"$commandPath.triggers", strings("book")),
    setting("a command that uses a query", s"$commandPath.uses", strings("orders")),
    omitting("a query without a result", s"$queryPath.result", queryPath),
    setting("a query with a null result", s"$queryPath.result", Json.Null),
    setting("a query with effects", s"$queryPath.effects", emitSeen),
    setting("a query with a schedule", s"$queryPath.schedule", "none".asJson),
    setting("a query with a route", s"$queryPath.route", "/orders".asJson),
    setting("a query that shows an entity", s"$queryPath.shows", strings("order")),
    setting("a query that triggers a command", s"$queryPath.triggers", strings("book")),
    setting("a query that uses a query", s"$queryPath.uses", strings("orders")),
    setting("a page with arguments", s"$pagePath.args", orderArgument),
    setting("a patch argument on a query", s"$queryPath.args", Json.arr(patchArgument())),
    setting(
      "an optional patch argument",
      s"$commandPath.args",
      Json.arr(patchArgument(""", "required": false"""))
    ),
    setting(
      "a patch argument with a default",
      s"$commandPath.args",
      Json.arr(patchArgument(""", "default": {}"""))
    ),
    setting(
      "a patch of no fields",
      s"$commandPath.args",
      Json.arr(set(patchArgument(), "type.fields", emptyList))
    ),
    setting(
      "a patch entity field",
      typePath(0),
      patchArgument().hcursor.downField("type").focus.get
    ),
    setting("a page with a result", s"$pagePath.result", json("""{"kind": "boolean"}""")),
    setting("a page with effects", s"$pagePath.effects", emitSeen),
    setting("a page with a schedule", s"$pagePath.schedule", "cron".asJson),
    omitting("a page without a route", s"$pagePath.route", pagePath),
    setting("a page with a blank route", s"$pagePath.route", " ".asJson),
    setting("a page with owner access", s"$pagePath.access", orderOwner),
    setting("an id that is not kebab-case", s"$orderPath.id", "Order".asJson),
    setting("a ref that is not PascalCase", s"$orderPath.ref", "order".asJson),
    setting("a field name that is not camelCase", s"$orderPath.fields.0.name", "Note".asJson),
    setting("an argument name that is not camelCase", s"$queryPath.args.0.name", "id-".asJson),
    setting("a role scope with a space", "model.roles.0.scope", "an admin".asJson),
    marcelAdminRole,
    setting("invite-only entry with roles", s"$entryPath.kind", "invite-only".asJson)
      .reportedAt(entryPath),
    omitting("approval-required entry without approvers", s"$entryPath.approvers", entryPath),
    setting("an unknown management reach", s"$authorityPath.management", "admins".asJson),
    setting("a builder role named twice", "accessPolicy.builderRoles", strings("admin", "admin")),
    omitting("an access policy without builder roles", "accessPolicy.builderRoles", "accessPolicy"),
    setting("an enum without values", "model.enums.0.values", emptyList),
    setting("a unique key without fields", s"$orderPath.unique.0.fields", emptyList),
    setting("a lifecycle on a current-state entity", s"$orderPath.lifecycle", ticketLifecycle),
    omitting("a lifecycle record without a lifecycle", s"$ticketPath.lifecycle", ticketPath),
    setting("a transition from no state", s"$transitionPath.from", emptyList)
      .reportedAt(lifecyclePath),
    omitting("a fact with one edge field", s"$transitionPath.facts.0.toField", lifecyclePath),
    setting("an unknown text format", s"${typePath(0)}.format", "rich".asJson)
      .reportedAt(typePath(0)),
    setting("a duration in weeks", s"${typePath(1)}.unit", "weeks".asJson)
      .reportedAt(typePath(1)),
    setting("a negative duration minimum", s"${typePath(1)}.min", (-1).asJson)
      .reportedAt(typePath(1)),
    setting("a lowercase currency", s"${typePath(2)}.currency", "brl".asJson)
      .reportedAt(typePath(2)),
    setting("a negative decimal scale", s"${typePath(3)}.scale", (-1).asJson)
      .reportedAt(typePath(3)),
    setting("a negative text minimum length", s"${typePath(0)}.minLength", (-1).asJson)
      .reportedAt(typePath(0)),
    setting("a negative text maximum length", s"${typePath(0)}.maxLength", (-1).asJson)
      .reportedAt(typePath(0)),
    setting("a list with a negative minimum size", typePath(0), listOf("minItems")),
    setting("a list with a negative maximum size", typePath(0), listOf("maxItems")),
    setting(
      "an effect with a negative cardinality",
      s"$commandPath.effects.0.cardinality",
      negativeCardinality
    )
      .reportedAt(s"$commandPath.effects.0"),
    setting(
      "an allowed-value set of one value",
      s"${typePath(4)}.allowedValues",
      Json.arr(2.asJson)
    )
      .reportedAt(typePath(4)),
    setting(
      "an allowed-value set that repeats",
      s"${typePath(4)}.allowedValues",
      Json.arr(2.asJson, 2.asJson)
    )
      .reportedAt(typePath(4)),
    setting("an identity reference with captures", s"$ticketIdPath.capturedFields", statusCapture)
      .reportedAt(ticketIdPath),
    setting("a capture reference without captures", s"$ticketIdPath.kind", "capture".asJson)
      .reportedAt(ticketIdPath),
    setting("scoped access without roles", s"$commandPath.access.roles", emptyList)
      .reportedAt(s"$commandPath.access"),
    setting("scoped access with an unknown mode", s"$commandPath.access.mode", "some".asJson)
      .reportedAt(s"$commandPath.access"),
    setting("owner access without an argument", s"$queryPath.access.argument", "".asJson)
      .reportedAt(s"$queryPath.access"),
    setting("owner access without an entity", s"$queryPath.access.entity", "".asJson)
      .reportedAt(s"$queryPath.access"),
    setting("a rule without enforcement", enforcementPath, emptyList),
    setting("a write constraint without verbs", s"$enforcementPath.0.verbs", emptyList)
      .reportedAt(enforcementPath),
    setting(
      "a write constraint with an unknown verb",
      s"$enforcementPath.0.verbs",
      strings("patch")
    )
      .reportedAt(enforcementPath),
    setting("a notice window of no time", s"$enforcementPath.1.atLeast.amount", 0.asJson)
      .reportedAt(enforcementPath),
    setting("the v10 time kind", s"${typePath(0)}.kind", "time".asJson).reportedAt(typePath(0)),
    setting(
      "an anchor endpoint other than start or end",
      "temporalRules.0.anchor",
      json("""{"field": "startAt", "endpoint": "middle"}""")
    ),
    setting(
      "an anchor that names no field",
      "temporalRules.0.anchor",
      json("""{"endpoint": "start"}""")
    ),
    setting("a temporal key that is not a slash path", "temporalRules.0.key", "Soon".asJson),
    setting("a temporal rule without targets", "temporalRules.0.appliesTo", emptyList),
    setting("an escalation without steps", s"$actionPath.steps", emptyList).reportedAt(actionPath),
    setting("an emit action that emits nothing", actionPath, emitNothing),
    setting("a temporal step that emits nothing", s"$stepPath.emits", emptyList)
      .reportedAt(actionPath),
    setting("an emission ref that is not PascalCase", s"$stepPath.emits.0.ref", "soon".asJson)
      .reportedAt(actionPath)
  )

  test("the base document passes the schema") {
    assertEquals(violationLocations(document), Nil)
  }

  test("a command patch argument passes the schema") {
    assertEquals(
      violationLocations(set(document, s"$commandPath.args", Json.arr(patchArgument()))),
      Nil
    )
  }

  test("a month value shape passes the schema") {
    assertEquals(
      violationLocations(set(document, typePath(0), json("""{"kind": "month"}"""))),
      Nil
    )
  }

  test("each interval and the time-of-day shape pass the schema") {
    List("timeofday", "datetime-interval", "timeofday-interval").foreach { kind =>
      val shaped = set(document, typePath(0), Json.obj("kind" -> kind.asJson))
      assertEquals(violationLocations(shaped), Nil, kind)
    }
    for
      kind <- List("date-interval", "month-interval")
      end <- List("inclusive", "exclusive")
    do
      val shaped = set(document, typePath(0), Json.obj("kind" -> kind.asJson, "end" -> end.asJson))
      assertEquals(violationLocations(shaped), Nil, s"$kind $end")
  }

  test("a day or month interval must say which end a person names") {
    List("date-interval", "month-interval").foreach { kind =>
      val shaped = set(document, typePath(0), Json.obj("kind" -> kind.asJson))
      assert(violationLocations(shaped).nonEmpty, kind)
    }
  }

  test("an anchor may name the endpoint of an interval field") {
    val anchor = json("""{"field": "startAt", "endpoint": "end"}""")
    assertEquals(violationLocations(set(document, "temporalRules.0.anchor", anchor)), Nil)
  }

  test("the header is null without an identity or named with one") {
    val freshHeader = set(set(document, "app", Json.Null), "description", Json.Null)
    assertEquals(violationLocations(removed(freshHeader, "identity")), Nil)
    assert(violationLocations(freshHeader).nonEmpty, "a null header with an identity passed")
    assert(violationLocations(removed(document, "identity")).nonEmpty, "a header lacked identity")
  }

  test("each use case decodes into its variant beside other types' null and empty fields") {
    val cases = document.as[ContractDocument].map(_.allCases).getOrElse(fail("base did not decode"))
    cases match
      case List(_: UseCase.Command, _: UseCase.ExternalQuery, _: UseCase.Navigation) => ()
      case other => fail(s"unexpected variants: $other")
  }

  private val liveQueryDocument = set(document, s"$queryPath.type", "live-query".asJson)

  test("a live-query takes the fields of an external-query and decodes into its variant") {
    assertEquals(violationLocations(liveQueryDocument), Nil)
    val cases = liveQueryDocument.as[ContractDocument].map(_.allCases)
    cases match
      case Right(List(_: UseCase.Command, _: UseCase.LiveQuery, _: UseCase.Navigation)) => ()
      case other => fail(s"unexpected variants: $other")
  }

  test("the schema explains a live-query with a schedule by the live-query branch") {
    val found = violations(set(liveQueryDocument, s"$queryPath.schedule", "none".asJson))
    assert(found.nonEmpty, "a live-query with a schedule passed the schema")
    assert(found.forall(_.hint.exists(_.startsWith("A live-query is a read of app data"))), found)
  }

  rejections.foreach { rejection =>
    test(s"the schema rejects ${rejection.description} at the node that declares it") {
      val locations = violationLocations(rejection.invalid)
      assert(locations.nonEmpty, s"${rejection.description} passed the schema")
      val location = rejection.location.replace('.', '/')
      assert(locations.forall(_.startsWith(location)), locations)
    }
  }

  private def violations(document: Json): List[JsonSchemaCheck.Violation] =
    JsonSchemaCheck.run(schemaPath, document.noSpaces) match
      case JsonSchemaCheck.Outcome.Checked(found) => found
      case JsonSchemaCheck.Outcome.ToolFailed(message) => fail(message)

  private val schemaDocument: Json =
    json(Files.readString(schemaPath, StandardCharsets.UTF_8))

  private def propertyDescription(key: String): String =
    schemaDocument.hcursor
      .downField("properties")
      .downField(key)
      .get[String]("description")
      .getOrElse(fail(s"the schema does not describe '$key'"))

  private val describedRejectionHints: List[(Rejection, String)] = List(
    setting("a query with a schedule", s"$queryPath.schedule", "none".asJson) ->
      "An external-query is a read that needs the server",
    setting("a command with a result", s"$commandPath.result", json("""{"kind": "boolean"}""")) ->
      "A command changes data",
    setting("a page with arguments", s"$pagePath.args", orderArgument) -> "A navigation is a page",
    setting("a patch argument on a query", s"$queryPath.args", Json.arr(patchArgument())) ->
      "An external-query is a read that needs the server",
    setting("a page with owner access", s"$pagePath.access", orderOwner) ->
      "A navigation is a page",
    marcelAdminRole -> "The role's permission in kebab-case",
    blankAppTitle -> propertyDescription("app"),
    blankAppDescription -> propertyDescription("description")
  )

  describedRejectionHints.foreach { (rejection, hint) =>
    test(s"the schema explains ${rejection.description} by its described subschema") {
      val found = violations(rejection.invalid)
      assert(found.nonEmpty, s"${rejection.description} passed the schema")
      assert(found.forall(_.hint.exists(_.startsWith(hint))), found)
    }
  }

  test("a violation outside any described schema carries no hint") {
    val found = violations(set(document, s"$orderPath.ref", "order".asJson))
    assert(found.nonEmpty, "a lowercase ref passed the schema")
    assertEquals(found.map(_.hint), found.map(_ => None))
  }

  test("a violation under a oneOf carries no branch's hint") {
    val blankAnswer =
      json("""{"kind": "resolution", "id": "open", "question": "Which day?", "answer": " "}""")
    val found = violations(document.mapObject(_.add("decisions", Json.arr(blankAnswer))))
    assert(found.nonEmpty, "a blank resolution answer passed the schema")
    assertEquals(found.map(_.hint), found.map(_ => None))
  }

  private val requirementsSchemaPath =
    Path.of("framework/contract/structured-requirements.schema.json")

  private def isAcceptedBySchema(schema: Path, candidate: Json): Boolean =
    JsonSchemaCheck.run(schema, candidate.noSpaces) match
      case JsonSchemaCheck.Outcome.Checked(found) => found.isEmpty
      case JsonSchemaCheck.Outcome.ToolFailed(message) => fail(message)

  private def documentWithDecision(decision: Json): Json =
    document.mapObject(_.add("decisions", Json.arr(decision)))

  private def documentWithResolution(question: String, answer: String): Json =
    documentWithDecision(
      Json.obj(
        "kind" -> "resolution".asJson,
        "id" -> "open".asJson,
        "question" -> question.asJson,
        "answer" -> answer.asJson
      )
    )

  private def documentWithDeviationReason(reason: String): Json =
    documentWithDecision(
      Json.obj(
        "kind" -> "deviation".asJson,
        "id" -> "dropped".asJson,
        "satisfies" -> strings("R-1"),
        "chosen" -> json("""{"kind": "dropped"}"""),
        "reason" -> reason.asJson
      )
    )

  private def requirementsWith(quote: String, subject: String): Json =
    val requirement = Json.obj(
      "id" -> "R-1".asJson,
      "quote" -> quote.asJson,
      "subject" -> subject.asJson,
      "value" -> json("""{"kind": "qualitative", "topic": "invariant"}""")
    )
    Json.obj("schemaVersion" -> 1.asJson, "requirements" -> Json.arr(requirement))

  test("each non-blank prose pattern draws the decoder's line between blank and non-blank") {
    val placements: List[(String, Path, String => Json)] = List(
      ("app", schemaPath, text => set(document, "app", text.asJson)),
      ("description", schemaPath, text => set(document, "description", text.asJson)),
      ("a page route", schemaPath, text => set(document, s"$pagePath.route", text.asJson)),
      ("a deviation reason", schemaPath, documentWithDeviationReason),
      ("a resolution question", schemaPath, text => documentWithResolution(text, "Monday.")),
      ("a resolution answer", schemaPath, text => documentWithResolution("Which day?", text)),
      ("a requirement quote", requirementsSchemaPath, text => requirementsWith(text, "slots")),
      ("a requirement subject", requirementsSchemaPath, text => requirementsWith("q", text))
    )
    placements.foreach { (placement, schema, placeProse) =>
      (ContractFixtures.blankProse ++ ContractFixtures.nonBlankProse).foreach { text =>
        assertEquals(
          isAcceptedBySchema(schema, placeProse(text)),
          NonBlankText.parse(text).isRight,
          s"$placement: ${text.map(_.toInt)}"
        )
      }
    }
  }

  test("schema diagnostics carry the caller's code, location and hint") {
    val invalid = set(document, s"$queryPath.schedule", "none".asJson).noSpaces
    val atNode = JsonSchemaCheck.diagnostics(
      schemaPath,
      invalid,
      ContractCode.ContractSchemaError,
      JsonSchemaCheck.ReportedAt.ViolatingNode
    )
    assertEquals(
      atNode.map(issue => issue.code -> issue.path),
      List(ContractCode.ContractSchemaError -> s"${queryPath.replace('.', '/')}/schedule")
    )
    assert(
      atNode.forall(
        _.hint.exists(_.startsWith("An external-query is a read that needs the server"))
      ),
      atNode
    )
    val atFile = JsonSchemaCheck.diagnostics(
      schemaPath,
      invalid,
      I18nCode.I18nFileInvalid,
      JsonSchemaCheck.ReportedAt.File(".studio/app-contract.json")
    )
    assertEquals(atFile.map(_.path), List(".studio/app-contract.json"))
    assert(atFile.forall(_.message.startsWith(queryPath.replace('.', '/'))), atFile)
  }

  test("a violation of a referenced definition is explained by its referrer's description") {
    val found = violations(set(document, s"$orderPath.satisfies", Json.arr("R-0".asJson)))
    assert(found.nonEmpty, "a malformed requirement id passed the schema")
    assert(found.forall(_.hint.exists(_.startsWith("Structured requirements"))), found)
  }

  test("each distinct hint is attached to its first diagnostic only") {
    val invalid = List(
      s"$queryPath.schedule" -> "none".asJson,
      s"$queryPath.route" -> "/orders".asJson,
      s"$queryPath.shows" -> Json.arr("order".asJson)
    ).foldLeft(document)((edited, change) => set(edited, change._1, change._2))
    val issues = JsonSchemaCheck.diagnostics(
      schemaPath,
      invalid.noSpaces,
      ContractCode.ContractSchemaError,
      JsonSchemaCheck.ReportedAt.ViolatingNode
    )
    assertEquals(issues.size, 3, issues)
    assert(
      issues.head.hint.exists(_.startsWith("An external-query is a read that needs the server")),
      issues
    )
    assertEquals(issues.tail.map(_.hint), List(None, None))
  }

  private def schemaDiagnostics(schemaFile: String, raw: String): List[Diagnostic] =
    JsonSchemaCheck.diagnostics(
      Path.of(s"framework/contract/$schemaFile"),
      raw,
      ContractCode.ContractSchemaError,
      JsonSchemaCheck.ReportedAt.ViolatingNode
    )

  test("a structured-requirements violation is not explained by the schema's overview") {
    val issues = schemaDiagnostics(
      "structured-requirements.schema.json",
      """{"schemaVersion": 1, "requirements": [{"id": "R-0", "quote": "q", "subject": "s",
        |"value": {"kind": "qualitative", "topic": "invariant"}, "extra": true}]}""".stripMargin
    )
    assertEquals(issues.map(_.path).sorted, List("requirements/0", "requirements/0/id"))
    assertEquals(issues.map(_.hint), List(None, None))
  }

  test("a translation violation is not explained by the schema's overview") {
    val issues = schemaDiagnostics(
      "app-contract-translation.schema.json",
      """{"schemaVersion": 1, "locale": "PT", "app": 3}"""
    )
    assertEquals(issues.map(_.path).sorted, List("app", "locale"))
    assertEquals(issues.map(_.hint), List(None, None))
  }

  test("a schema that cannot be read is a tool error, not a violation") {
    val missing = Path.of("framework/contract/no-such.schema.json")
    val issues = JsonSchemaCheck.diagnostics(
      missing,
      document.noSpaces,
      ContractCode.ContractSchemaError,
      JsonSchemaCheck.ReportedAt.ViolatingNode
    )
    assertEquals(
      issues.map(issue => issue.code -> issue.path),
      List(ToolCode.ContractSchemaToolError -> missing.toString)
    )
  }

  test("the loader hands a violation's hint to the coder as the diagnostic hint") {
    val invalid = set(document, s"$queryPath.schedule", "none".asJson)
    ContractLoader.load(ContractFixtures.workspaceWith(Some(invalid.spaces2))) match
      case Left(ContractRejected.Unreadable(issues)) =>
        assertEquals(issues.map(_.path).toList, List(s"${queryPath.replace('.', '/')}/schedule"))
        assert(
          issues.head.hint
            .exists(_.startsWith("An external-query is a read that needs the server")),
          issues
        )
      case other => fail(s"expected an unreadable contract, got $other")
  }
