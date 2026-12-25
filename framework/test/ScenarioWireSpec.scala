package marcel.simulator

import io.circe.Json
import io.circe.syntax.EncoderOps
import marcel.auth.JwtCodec
import marcel.i18n.TestMessages
import marcel.codec.MarcelCodec
import marcel.core.{EntityInstance, EntityName, OperationError, QueryName, RawDb, Ref, RefTo}
import marcel.entity.User
import marcel.read.{DbBasis, TypedDb}
import munit.FunSuite
import org.http4s.headers.Authorization
import org.http4s.{AuthScheme, Credentials, Method, Status, Uri}

import java.time.Instant

/** Unit tests for every pure function behind `world.viewedBy(...)`. Nothing here boots an app or
  * issues a request; the end-to-end proof that these compose into a real read is
  * [[ScenarioViewedBySpec]].
  */
object ViewedByFixtures:
  val anaRef: Ref = Ref("0198b0b0-0000-7000-8000-000000000001")
  val biaRef: Ref = Ref("0198b0b0-0000-7000-8000-000000000002")
  val userRef: Ref = Ref("0198b0b0-0000-7000-8000-0000000000ff")

  val professionalEntity: EntityName = EntityName("professional")
  val serviceEntity: EntityName = EntityName("service")

  def professionalRow(entityRef: Ref, name: String): EntityInstance =
    summon[MarcelCodec[Professional]]
      .encodeObject(
        Professional(RefTo[Professional](entityRef.value), Instant.EPOCH, Instant.EPOCH, name)
      )
      .toMap

  /** `bia` first in insertion order, `ana` first in REF order — so a test that reads the rows back
    * in ref order is actually proving the sort rather than the map's happenstance layout.
    */
  val professionalRows: Map[Ref, EntityInstance] =
    Map(biaRef -> professionalRow(biaRef, "Bia"), anaRef -> professionalRow(anaRef, "Ana"))

  val visibleRows: RawDb = Map(professionalEntity -> professionalRows)

  /** One `OperationError` as the shared rejection body carries it, including the `text` the route
    * renders for a non-browser caller and the decoder ignores.
    */
  val requiresLogin: Json = Json.obj(
    "kind" -> "permission".asJson,
    "code" -> "REQUIRES_LOGIN".asJson,
    "message" -> TestMessages.text("Sign in first.").asJson,
    "text" -> "Sign in first.".asJson
  )

  val boundWorld: WorldView = WorldView(
    Map(
      "ana" -> ScenarioValue.CreatedRef(anaRef),
      "todas" -> ScenarioValue.CreatedRefs(List(anaRef))
    )
  )

class ScenarioWireSpec extends FunSuite:

  import ViewedByFixtures.*

  // --- ScenarioWire: response bodies ----------------------------------------

  test("snapshotRowsIn reads the rows out of the GET /__marcel/db envelope"):
    val body = Json.obj(
      "db" -> visibleRows.asJson,
      "cursor" -> "0198b0b0-0000-7000-8000-000000000009".asJson,
      "isSnapshot" -> Json.True
    )
    assertEquals(ScenarioWire.snapshotRowsIn(body), Right(visibleRows))

  test("snapshotRowsIn reports an envelope with no db field"):
    ScenarioWire.snapshotRowsIn(Json.obj("cursor" -> "x".asJson)) match
      case Left(unreadable: ScenarioWireDecodeError.SnapshotEnvelopeUnreadable) =>
        assert(clue(unreadable.render).contains("no readable `db` field"))
      case other => fail(s"expected a SnapshotEnvelopeUnreadable, got $other")

  test("snapshotRowsIn reports a db field that is not a row map"):
    val failure = ScenarioWire.snapshotRowsIn(Json.obj("db" -> Json.fromInt(7)))
    assert(failure.isLeft)

  test("entityRowsIn reads the row map GET /__marcel/db/<entity> answers"):
    assertEquals(
      ScenarioWire.entityRowsIn(professionalRows.asJson),
      Right(professionalRows)
    )

  test("entityRowsIn reports a body that is not a row map"):
    ScenarioWire.entityRowsIn(Json.arr(Json.fromInt(1))) match
      case Left(unreadable: ScenarioWireDecodeError.EntityBodyUnreadable) =>
        assert(clue(unreadable.render).contains("not a row map"))
      case other => fail(s"expected an EntityBodyUnreadable, got $other")

  // --- ScenarioWire: merging the unbounded re-read --------------------------

  test("withEntityRows adds the rows of an entity the snapshot did not carry"):
    assertEquals(
      ScenarioWire.withEntityRows(Map.empty, professionalEntity, professionalRows),
      visibleRows
    )

  test("withEntityRows replaces the rows an entity already had"):
    val single = Map(anaRef -> professionalRow(anaRef, "Ana"))
    assertEquals(
      ScenarioWire.withEntityRows(visibleRows, professionalEntity, single),
      Map(professionalEntity -> single)
    )

  test("withEntityRows spells 'this viewer sees none' as an absent key, never an empty map"):
    assertEquals(
      ScenarioWire.withEntityRows(visibleRows, professionalEntity, Map.empty),
      Map.empty[EntityName, Map[Ref, EntityInstance]]
    )
    assertEquals(
      ScenarioWire.withEntityRows(Map.empty, professionalEntity, Map.empty),
      Map.empty[EntityName, Map[Ref, EntityInstance]]
    )

  // --- ScenarioWire: request shape ------------------------------------------

  test("entityUri addresses the per-entity read route"):
    assertEquals(
      ScenarioWire.entityUri(professionalEntity).renderString,
      "/__marcel/db/professional"
    )

  test("the anonymous viewer's request carries no credentials at all"):
    val request = ScenarioWire.request(ScenarioWire.snapshotUri, None)
    assertEquals(request.headers.get[Authorization], None)
    assertEquals(request.cookies, Nil)

  test("a registered viewer's request carries a bearer token this app's secret verifies"):
    val viewer = RefTo[User](userRef.value)
    val request = ScenarioWire.request(ScenarioWire.snapshotUri, Some(viewer))
    val token = request.headers
      .get[Authorization]
      .map(_.credentials)
      .collect { case Credentials.Token(scheme, value) => (scheme, value) }
    assertEquals(token.map(_._1), Some(AuthScheme.Bearer))
    assertEquals(
      token.map(_._2).map(JwtCodec.verify(ScenarioWire.sessionSecret, _).map(_.userId)),
      Some(Right(viewer))
    )

  test("the session token is stamped from host time, so a scenario set in the past still verifies"):
    val viewer = RefTo[User](userRef.value)
    val scenarioMillis = Instant.parse("1999-01-01T00:00:00Z").toEpochMilli
    val stampedAtScenarioTime =
      ScenarioWire.sessionToken(viewer, Instant.ofEpochMilli(scenarioMillis))
    assertEquals(
      JwtCodec.verify(ScenarioWire.sessionSecret, stampedAtScenarioTime),
      Left(JwtCodec.Error.Expired)
    )
    assertEquals(
      JwtCodec
        .verify(
          ScenarioWire.sessionSecret,
          ScenarioWire.sessionToken(viewer, Instant.now())
        )
        .map(_.userId),
      Right(viewer)
    )

  // --- ScenarioWire: the query call -----------------------------------------

  test("queryUri addresses the app's own query route, by wire name"):
    assertEquals(
      ScenarioWire.queryUri(QueryName("OpenSlotsQuery")).renderString,
      "/__marcel/queries/OpenSlotsQuery"
    )

  test("queryUri encodes a wire name that is not URL-safe"):
    assertEquals(ScenarioWire.queryUri(QueryName("a b")).renderString, "/__marcel/queries/a%20b")

  test("the query body is the route's own `{ args: ... }` envelope"):
    val args = Json.obj("professionalId" -> "p-1".asJson)
    assertEquals(ScenarioWire.queryBody(args), Json.obj("args" -> args))

  test("a query request is a POST, and the anonymous one carries no credentials"):
    val request = ScenarioWire.queryRequest(
      ScenarioWire.queryUri(QueryName("OpenSlotsQuery")),
      None,
      Json.obj()
    )
    assertEquals(request.method, Method.POST)
    assertEquals(request.headers.get[Authorization], None)
    assertEquals(request.cookies, Nil)

  test("a registered viewer's query request carries the same bearer token a read does"):
    val viewer = RefTo[User](userRef.value)
    val request = ScenarioWire.queryRequest(
      ScenarioWire.queryUri(QueryName("OpenSlotsQuery")),
      Some(viewer),
      Json.obj()
    )
    val token = request.headers
      .get[Authorization]
      .map(_.credentials)
      .collect { case Credentials.Token(scheme, value) => (scheme, value) }
    assertEquals(token.map(_._1), Some(AuthScheme.Bearer))
    assertEquals(
      token.map(_._2).map(JwtCodec.verify(ScenarioWire.sessionSecret, _).map(_.userId)),
      Some(Right(viewer))
    )

  test("a 200 is the answer the query served, unwrapped from its `result` envelope"):
    val result = Json.arr(Json.obj("slotId" -> "s-1".asJson))
    assertEquals(
      ScenarioWire.queryOutcomeIn(Status.Ok, Json.obj("result" -> result), None),
      Right(QueryWireOutcome.Answered(result, Right(None)))
    )

  test("a typed query answer is decoded at the HTTP boundary"):
    val result = Json.fromInt(3)
    assertEquals(
      ScenarioWire.queryOutcomeIn(
        Status.Ok,
        Json.obj("result" -> result),
        Some(ResultBinding.of[Int]("count", QueryName("OpenSlotsQuery")))
      ),
      Right(
        QueryWireOutcome.Answered(result, Right(Some(3)))
      )
    )

  test("a typed query answer decode failure stays a wire outcome for the workflow"):
    val result = Json.arr(Json.fromInt(3))
    ScenarioWire.queryOutcomeIn(
      Status.Ok,
      Json.obj("result" -> result),
      Some(ResultBinding.of[Int]("count", QueryName("OpenSlotsQuery")))
    ) match
      case Right(
            QueryWireOutcome.Answered(
              `result`,
              Left(detail)
            )
          ) =>
        assert(clue(detail).contains("bound to 'count', did not decode"))
      case other => fail(s"expected an undecodable binding outcome, got $other")

  test("a 200 with no result field is a simulator bug, not an outcome"):
    ScenarioWire.queryOutcomeIn(Status.Ok, Json.obj("other" -> Json.True), None) match
      case Left(unreadable: ScenarioWireDecodeError.QueryEnvelopeUnreadable) =>
        assert(clue(unreadable.render).contains("no readable `result` field"))
      case other => fail(s"expected a QueryEnvelopeUnreadable, got $other")

  test("a 404 means the app registers no such query — neither an answer nor a refusal"):
    assertEquals(
      ScenarioWire.queryOutcomeIn(Status.NotFound, Json.obj(), None),
      Right(QueryWireOutcome.QueryNotRegistered)
    )

  test("each refusal status carries the shared rejection body, errors and all"):
    val body = Json.obj("errors" -> Json.arr(requiresLogin))
    val refused = Right(
      QueryWireOutcome.Refused(
        List(OperationError.Permission("REQUIRES_LOGIN", TestMessages.text("Sign in first.")))
      )
    )
    assertEquals(ScenarioWire.queryOutcomeIn(Status.Unauthorized, body, None), refused)
    assertEquals(ScenarioWire.queryOutcomeIn(Status.Forbidden, body, None), refused)
    assertEquals(ScenarioWire.queryOutcomeIn(Status.UnprocessableContent, body, None), refused)

  test("a refusal with an unreadable errors list is a simulator bug"):
    ScenarioWire.queryOutcomeIn(Status.Forbidden, Json.obj("errors" -> Json.fromInt(7)), None) match
      case Left(unreadable: ScenarioWireDecodeError.QueryRejectionUnreadable) =>
        assert(clue(unreadable.render).contains("no readable `errors` list"))
      case other => fail(s"expected a QueryRejectionUnreadable, got $other")

  test("a refusal carrying an empty errors list is refused, not treated as a rejection"):
    ScenarioWire.queryOutcomeIn(Status.Forbidden, Json.obj("errors" -> Json.arr()), None) match
      case Left(unreadable: ScenarioWireDecodeError.QueryRejectionUnreadable) =>
        assert(clue(unreadable.render).contains("empty"))
      case other => fail(s"expected a QueryRejectionUnreadable, got $other")

  test("any other status is reported with the body the route sent"):
    val body = Json.obj("error" -> "INTERNAL_ERROR".asJson)
    ScenarioWire.queryOutcomeIn(Status.InternalServerError, body, None) match
      case Left(unexpected: ScenarioWireDecodeError.UnexpectedQueryStatus) =>
        assertEquals(unexpected.statusCode, 500)
        assertEquals(unexpected.body, body.noSpaces)
        assert(clue(unexpected.render).contains("INTERNAL_ERROR"))
        assert(clue(unexpected.render).contains("no query outcome for"))
      case other => fail(s"expected an UnexpectedQueryStatus, got $other")

  test("a very long unexpected body is truncated, and says how long it really was"):
    val long = Json.obj("stack" -> Json.fromString("x" * 2000))
    val truncated = ScenarioWire.truncatedBody(long)
    assert(truncated.length < long.noSpaces.length, truncated.length)
    assert(clue(truncated).endsWith(s"(${long.noSpaces.length} chars)"))

  test("a body within the budget is carried whole"):
    val short = Json.obj("error" -> "BOOM".asJson)
    assertEquals(ScenarioWire.truncatedBody(short), short.noSpaces)

  test("unexpectedStatus names the route and the code it answered"):
    val message = ScenarioWire.unexpectedStatus(
      Uri.unsafeFromString("/__marcel/db/slot"),
      Status.NotFound
    )
    assert(clue(message).contains("/__marcel/db/slot"))
    assert(clue(message).contains("404"))

  // --- ViewerWorld: pure helpers --------------------------------------------

  test("describe names the anonymous viewer and a registered one differently"):
    assertEquals(ViewerWorld.describe(Anonymous), "the anonymous viewer")
    assertEquals(ViewerWorld.describe(ActingAs("cliente")), """the viewer "cliente"""")

  // --- WorldView value lookups ----------------------------------------------

  test("valueOf answers the ref a created binding holds"):
    assertEquals(boundWorld.valueOf("ana"), RefTo[Professional](anaRef.value))

  test("valueOf answers every ref a collective binding holds"):
    assertEquals(boundWorld.valueOf("todas"), List(RefTo[Professional](anaRef.value)))

  test("valueOf refuses a name that was never bound"):
    val failure = intercept[ScenarioObservationFailure](boundWorld.valueOf("ninguem"))
    assert(clue(failure.getMessage).contains("never bound"))

  // --- query-result bindings --------------------------------------------------

  private val answeredWorld: WorldView = WorldView(
    Map(
      "ana" -> ScenarioValue.CreatedRef(anaRef),
      "grid" -> ScenarioValue.Answered(QueryName("OpenSlotsQuery"), List(1))
    )
  )

  test("value hands back what the query answered, at the result type its QuerySpec names"):
    val world = new World[SalonSchema, Any, Any, EmptyTuple, "grid" Bound List[Int]](
      ScenarioObservation.omniscientOnly(
        answeredWorld,
        TypedDb.detached(Map.empty),
        ScenarioPortRegistries((), (), ())
      )
    )
    assertEquals(world.value("grid"), List(1))

  test("a query result decoded at bind time is never re-decoded on a read"):
    val binding = ResultBinding.of[List[Int]]("grid", QueryName("OpenSlotsQuery"))
    assertEquals(binding.decode(Json.arr(Json.fromInt(1))), Right(List(1)))

  test("a result the query's own codec cannot read back names the query and the binding"):
    val binding = ResultBinding.of[List[Int]]("grid", QueryName("OpenSlotsQuery"))
    binding.decode(Json.fromString("nope")) match
      case Left(message) =>
        assert(clue(message).contains("OpenSlotsQuery"))
        assert(clue(message).contains("'grid'"))
      case Right(other) => fail(s"expected a decode failure, got $other")

  test("ResultBinding.raw binds the body as it came, for a step built outside the typed surface"):
    assertEquals(ResultBinding.raw("grid").decode(Json.True), Right(Json.True))

  test("a query-result binding is never substitutable into a `ref(...)` sentinel"):
    val answered = ScenarioValue.Answered(QueryName("OpenSlotsQuery"), List(1))
    assertEquals(answered.substitutableRef, None)

  // --- ViewerWorld reads over hand-built rows -------------------------------

  private type OneProfessional = "ana" Bound RefTo[Professional]

  private def viewerOf(rows: RawDb): ViewerWorld[SalonSchema, OneProfessional] =
    new ViewerWorld[SalonSchema, OneProfessional](ActingAs("cliente"), boundWorld, rows)

  test("db decodes every row the viewer was served, in the app's own Db order"):
    assertEquals(
      viewerOf(visibleRows).db.professionals.all.map(_.name),
      List("Ana", "Bia")
    )

  test("db sits at no log position, since its rows come from several reads"):
    assertEquals(viewerOf(visibleRows).db.basis, DbBasis.Detached)

  test("db is empty when the app served this viewer no row of that entity"):
    assertEquals(viewerOf(Map.empty).db.professionals.all, Nil)

  test("db answers an entity the viewer sees no row of with an empty list"):
    assertEquals(viewerOf(visibleRows).db.services.all, Nil)

  test("entityFor answers Some for a bound row the app served the viewer"):
    assertEquals(viewerOf(visibleRows).entityFor("ana").map(_.name), Some("Ana"))

  test("entityFor answers None for a bound row the app kept from the viewer"):
    val withoutAna = Map(professionalEntity -> Map(biaRef -> professionalRow(biaRef, "Bia")))
    assertEquals(viewerOf(withoutAna).entityFor("ana"), None)

  test("canSee follows entityFor in both directions"):
    assert(viewerOf(visibleRows).canSee("ana"))
    assert(!viewerOf(Map.empty).canSee("ana"))

  test("a viewer read still refuses a name the scenario never bound"):
    val failure = intercept[ScenarioObservationFailure](
      new ViewerWorld[SalonSchema, "ninguem" Bound RefTo[Professional]](
        ActingAs("cliente"),
        boundWorld,
        visibleRows
      )
        .canSee("ninguem")
    )
    assert(clue(failure.getMessage).contains("never bound"))

  test("a bound row that no longer decodes names the viewer it was served to"):
    val broken = Map(professionalEntity -> Map(anaRef -> Map("name" -> Json.fromInt(7))))
    val failure =
      intercept[ScenarioObservationFailure](viewerOf(broken).entityFor("ana"))
    assert(clue(failure.getMessage).contains("""the viewer "cliente""""))

  /** The counterpart of the test above: the typed view is the app's own `Db` and drops the row,
    * while a name the scenario bound is simulator-owned and still refuses loudly.
    */
  test("db drops a row that no longer decodes, exactly as a handler's Db would"):
    val broken = Map(professionalEntity -> Map(anaRef -> Map("name" -> Json.fromInt(7))))
    assertEquals(viewerOf(broken).db.professionals.all, Nil)

  // --- ViewerReads lookups ---------------------------------------------------

  test("rowsFor answers the rows recorded for exactly that viewer"):
    val viewerReads = ViewerReads(Map(ActingAs("cliente") -> visibleRows))
    assertEquals(viewerReads.rowsFor(ActingAs("cliente")), Some(visibleRows))
    assertEquals(viewerReads.rowsFor(ActingAs("outro")), None)
    assertEquals(viewerReads.rowsFor(Anonymous), None)

  test("ViewerReads.none has rows for no viewer at all"):
    assertEquals(ViewerReads.none.rowsFor(Anonymous), None)
    assertEquals(ViewerReads.none.rowsFor(ActingAs("cliente")), None)

  // --- World.viewedBy over an observation with no wire reads ----------------

  test("viewedBy refuses when no wire read was taken for that viewer, naming them"):
    val world =
      new World[SalonSchema, Any, Any, EmptyTuple, OneProfessional](
        ScenarioObservation.omniscientOnly(
          boundWorld,
          TypedDb.detached(visibleRows),
          ScenarioPortRegistries((), (), ())
        )
      )
    val failure = intercept[ScenarioObservationFailure](world.viewedBy(Anonymous))
    assert(clue(failure.getMessage).contains("the anonymous viewer"))

  test("viewedBy hands back the rows recorded for exactly that viewer"):
    val observation = ScenarioObservation(
      boundWorld,
      TypedDb.detached(visibleRows),
      ViewerReads(Map(Anonymous -> Map.empty, ActingAs("cliente") -> visibleRows)),
      ScenarioPortRegistries((), (), ())
    )
    val world =
      new World[SalonSchema, Any, Any, EmptyTuple, OneProfessional & Acts["cliente"]](
        observation
      )
    assertEquals(world.viewedBy(Anonymous).db.professionals.all, Nil)
    assertEquals(
      world.viewedBy("cliente").db.professionals.all.map(_.name),
      List("Ana", "Bia")
    )

  // --- World.db: the omniscient projection, typed ---------------------------

  test("World.db reads the whole projection, including rows no name is bound to"):
    val observation = ScenarioObservation(
      boundWorld,
      TypedDb.detached(visibleRows),
      ViewerReads.none,
      ScenarioPortRegistries((), (), ())
    )
    val world = new World[SalonSchema, Any, Any, EmptyTuple, OneProfessional](observation)
    assertEquals(world.db.professionals.all.map(_.name), List("Ana", "Bia"))
    assertEquals(world.db.professionals.count, 2)

  test("World.db and the viewer's db read different rows of the same observation"):
    val observation = ScenarioObservation(
      boundWorld,
      TypedDb.detached(visibleRows),
      ViewerReads(Map(Anonymous -> Map.empty)),
      ScenarioPortRegistries((), (), ())
    )
    val world = new World[SalonSchema, Any, Any, EmptyTuple, OneProfessional](observation)
    assertEquals(world.db.professionals.all.size, 2)
    assertEquals(world.viewedBy(Anonymous).db.professionals.all, Nil)

  // --- which viewers the simulator reads for --------------------------------

  test("viewersOf always includes the anonymous viewer, even with no registration at all"):
    assertEquals(MarcelSimulator.viewersOf(Map.empty), List((Anonymous, None)))

  test("viewersOf covers every name `.register` bound, sorted, and nothing else"):
    val bindings = Map(
      "cliente" -> ScenarioValue.RegisteredUser(userRef),
      "ana" -> ScenarioValue.CreatedRef(anaRef),
      "owner" -> ScenarioValue.RegisteredUser(biaRef),
      "todas" -> ScenarioValue.CreatedRefs(List(anaRef))
    )
    assertEquals(
      MarcelSimulator.viewersOf(bindings),
      List(
        (Anonymous, None),
        (ActingAs("cliente"), Some(RefTo[User](userRef.value))),
        (ActingAs("owner"), Some(RefTo[User](biaRef.value)))
      )
    )
