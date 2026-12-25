package marcel.simulator

import io.circe.Json
import io.circe.syntax.EncoderOps
import marcel.auth.JwtCodec
import marcel.codec.MarcelCodec
import marcel.core.{EventId, QueryName, RefTo}
import marcel.entity.User
import marcel.handlers.{LiveQueryHandler, PublicLiveQueryHandler}
import marcel.policy.AccessRule
import marcel.read.{
  CoverState,
  LiveQueryFailure,
  LiveQueryOutcome,
  LiveQueryResults,
  LiveQuerySpec,
  TypedDb
}
import marcel.sync.{
  AuthorizedSnapshot,
  AuthorizedViewer,
  PublishedPosition,
  PublishedRevision,
  SyncBootstrap,
  SyncBootstrapRequest
}
import org.http4s.circe.CirceEntityDecoder.circeEntityDecoder
import org.http4s.headers.Authorization
import org.http4s.{AuthScheme, Credentials, Method}

object SimulatorWatchFixture:
  final case class SlotCountArgs(professionalId: RefTo[Professional]) derives MarcelCodec

  private def slotsOf(args: SlotCountArgs)(using db: TypedDb[Any]): List[Slot] =
    db.view[Slot].where(_.professionalId == args.professionalId)

  object OpenSlotCount extends LiveQuerySpec[Any, Any, SlotCountArgs, Unit, Int]:
    val access = AccessRule.public[Any, SlotCountArgs]

  object OpenSlotCountHandler extends PublicLiveQueryHandler(OpenSlotCount):
    def run(args: SlotCountArgs)(using db: TypedDb[Any]): Int =
      slotsOf(args).count(_.bookedById.isEmpty)

  object OwnBookingCount extends LiveQuerySpec[Any, Any, SlotCountArgs, User, Int]:
    val access = AccessRule.authenticated[Any, SlotCountArgs]

  object OwnBookingCountHandler extends LiveQueryHandler(OwnBookingCount):
    def run(args: SlotCountArgs, actor: User)(using db: TypedDb[Any]): Int =
      slotsOf(args).count(_.bookedById.contains(actor.id))

  object BrokenCount extends LiveQuerySpec[Any, Any, SlotCountArgs, Unit, Int]:
    val access = AccessRule.public[Any, SlotCountArgs]

  object BrokenCountHandler extends PublicLiveQueryHandler(BrokenCount):
    def run(args: SlotCountArgs)(using db: TypedDb[Any]): Int =
      throw new IllegalStateException("broken count")

  object UnlistedCount extends LiveQuerySpec[Any, Any, SlotCountArgs, Unit, Int]:
    val access = AccessRule.public[Any, SlotCountArgs]

  val options = SalonApp.options.copy(
    liveQueries = List(OpenSlotCountHandler, OwnBookingCountHandler, BrokenCountHandler)
  )

class SimulatorWatchSpec extends SalonScenarioSuite:
  import SimulatorWatchFixture.*

  private val watchedSalon = seedSalon(
    Scenario.ofOptions[SalonSchema](SimulatorWatchFixture.options, SalonApp.portFakes)
  )

  private def onlyWatch(scenario: Scenario[?, ?, ?, ?, ?]): ScenarioStep.Watch =
    scenario.steps
      .collectFirst { case step: ScenarioStep.Watch => step }
      .getOrElse(fail("no watch step"))

  test("a watch binds the typed result and records the substituted args"):
    val watching = watchedSalon
      .watch("cliente", OpenSlotCount, SlotCountArgs(ref("ana")), as = "open")
      .expect("the week opened one slot"): world =>
        val open: Int = world.value("open")
        assertEquals(open, 1)
    traceOf(watching).map { trace =>
      val professional = trace.createdRefs[Professional].map(_.value)
      assertEquals(
        trace.steps.collect { case watched: StepRecord.Watched => watched },
        List(
          StepRecord.Watched(
            watching.steps.indexWhere(_.isInstanceOf[ScenarioStep.Watch]),
            QueryName("OpenSlotCount"),
            ActingAs("cliente"),
            Json.obj("professionalId" -> professional.head.asJson),
            Json.fromInt(1)
          )
        )
      )
    }

  test("the anonymous actor may watch a public live query"):
    traceOf(
      watchedSalon
        .watch(Anonymous, OpenSlotCount, SlotCountArgs(ref("ana")), as = "open")
        .expect("a walk-in reads the same count")(world => assertEquals(world.value("open"), 1))
    ).void

  test("a watch reads the result at its own step and a later command does not update it"):
    traceOf(
      watchedSalon
        .watch("cliente", OpenSlotCount, SlotCountArgs(ref("ana")), as = "before")
        .watch("cliente", OwnBookingCount, SlotCountArgs(ref("ana")), as = "ownBefore")
        .command("cliente", BookSlotCommand(ref("slot"), "cliente@x.com"))
        .watch("cliente", OpenSlotCount, SlotCountArgs(ref("ana")), as = "after")
        .watch("cliente", OwnBookingCount, SlotCountArgs(ref("ana")), as = "ownAfter")
        .expect("the booking moved the slot from open to the client's own"): world =>
          assertEquals(world.value("before"), 1)
          assertEquals(world.value("ownBefore"), 0)
          assertEquals(world.value("after"), 0)
          assertEquals(world.value("ownAfter"), 1)
    ).void

  test("a watch its access rule denies fails the step"):
    failureOf(
      watchedSalon.watch(Anonymous, OwnBookingCount, SlotCountArgs(ref("ana")), as = "own")
    ).map { error =>
      val stepIndex = watchedSalon.steps.size
      assertEquals(
        error,
        SimulatorError.LiveQueryDenied(stepIndex, ".watch OwnBookingCount", "OwnBookingCount")
      )
      assertEquals(
        error.message,
        s"step $stepIndex (.watch OwnBookingCount): the `access` rule of the live query " +
          "'OwnBookingCount' denied this actor, so the watch has no result to bind.\n" +
          "Check who the step acts as and what the rule reads on this state."
      )
    }

  test("watchExpecting records an access denial and continues without binding a result"):
    val scenario = watchedSalon
      .watchExpecting(
        Anonymous,
        OwnBookingCount,
        SlotCountArgs(ref("ana")),
        ExpectedOutcome.Rejected
      )
      .watch("cliente", OwnBookingCount, SlotCountArgs(ref("ana")), as = "own")
      .expect("the signed-in customer can read their count")(world =>
        assertEquals(world.value("own"), 0)
      )
    assertEquals(
      ScenarioValidation.bindingNames(scenario.steps),
      ScenarioValidation.bindingNames(watchedSalon.steps) :+ "own"
    )
    traceOf(scenario).map { trace =>
      val professional = trace.createdRefs[Professional].head
      assertEquals(
        trace.steps.collect { case denied: StepRecord.WatchDenied => denied },
        List(
          StepRecord.WatchDenied(
            watchedSalon.steps.size,
            QueryName("OwnBookingCount"),
            Anonymous,
            Json.obj("professionalId" -> professional.value.asJson)
          )
        )
      )
    }

  test("watchExpecting fails when the app admits the actor"):
    failureOf(
      watchedSalon.watchExpecting(
        "cliente",
        OwnBookingCount,
        SlotCountArgs(ref("ana")),
        ExpectedOutcome.Rejected
      )
    ).map(
      assertEquals(
        _,
        SimulatorError.ExpectedAnyRejectionMissing(
          watchedSalon.steps.size,
          ".watchExpecting OwnBookingCount",
          "OwnBookingCount"
        )
      )
    )

  test("watchExpecting fails when the handler throws"):
    failureOf(
      watchedSalon.watchExpecting(
        "cliente",
        BrokenCount,
        SlotCountArgs(ref("ana")),
        ExpectedOutcome.Rejected
      )
    ).map(
      assertEquals(
        _,
        SimulatorError.LiveQueryFailed(
          watchedSalon.steps.size,
          ".watchExpecting BrokenCount",
          "BrokenCount"
        )
      )
    )

  test("a watch whose handler throws fails the step"):
    failureOf(
      watchedSalon.watch("cliente", BrokenCount, SlotCountArgs(ref("ana")), as = "broken")
    ).map { error =>
      val stepIndex = watchedSalon.steps.size
      assertEquals(
        error,
        SimulatorError.LiveQueryFailed(stepIndex, ".watch BrokenCount", "BrokenCount")
      )
      assertEquals(
        error.message,
        s"step $stepIndex (.watch BrokenCount): the live query 'BrokenCount' produced no " +
          "result. Either its handler threw (the exception text is in the app's own log), the " +
          "app lists no handler under that name in `MarcelApp.liveQueries`, or the handler's " +
          "args type did not decode these args."
      )
    }

  test("a watch of a live query the app does not list fails the step"):
    failureOf(
      watchedSalon.watch("cliente", UnlistedCount, SlotCountArgs(ref("ana")), as = "unlisted")
    ).map(
      assertEquals(
        _,
        SimulatorError.LiveQueryFailed(
          watchedSalon.steps.size,
          ".watch UnlistedCount",
          "UnlistedCount"
        )
      )
    )

  test("a result the binding cannot decode fails the step"):
    val nobody = OpenSlotCount.argsEncoder(SlotCountArgs(RefTo[Professional]("nobody")))
    val undecodable = ScenarioStep.Watch(
      Anonymous,
      OpenSlotCount.name,
      nobody,
      ResultBinding.of[String]("open", OpenSlotCount.name)
    )
    failureOf(watchedSalon.withSteps(watchedSalon.steps :+ undecodable)).map {
      case error: SimulatorError.QueryResultUndecodable =>
        assertEquals(error.stepIndex, watchedSalon.steps.size)
        assertEquals(error.stepDescription, ".watch OpenSlotCount")
        assertEquals(error.queryName, "OpenSlotCount")
        assert(
          error.detail.startsWith(
            "the result 'OpenSlotCount' answered, bound to 'open', did not decode: "
          ),
          error.detail
        )
      case other => fail(s"expected an undecodable result, got ${other.message}")
    }

  private val watching = SalonApp.scenario
    .startingAt(t0)
    .register("cliente@x.com", as = "cliente")
    .command("cliente", CreateProfessionalCommand("Ana"), creates = "ana".as[Professional])
    .watch("cliente", OpenSlotCount, SlotCountArgs(ref("ana")), as = "open")

  test("the step records the actor, the spec's name, the sentinel args and the bound name"):
    val step = onlyWatch(watching)
    assertEquals(step.actor, ActingAs("cliente"): ScenarioActor)
    assertEquals(step.queryName, QueryName("OpenSlotCount"))
    assertEquals(
      step.args,
      Json.obj("professionalId" -> ScenarioRef.sentinel("ana").asJson)
    )
    assertEquals(step.bindsResultTo.scenarioName, "open")
    assertEquals(step.bindsResultTo.decode(Json.fromInt(4)), Right(4))

  test("a watch step is described by its query name"):
    assertEquals(StepDescription.of(onlyWatch(watching)), ".watch OpenSlotCount")

  test("a watched name joins the one binding namespace and creates no entity"):
    assertEquals(ScenarioValidation.bindingNames(watching.steps), Vector("cliente", "ana", "open"))
    assertEquals(ScenarioValidation.conflictingBindingTypes(watching.steps), Nil)
    val clashing = Vector(
      ScenarioStep.Watch(Anonymous, QueryName("OpenSlotCount"), Json.obj(), ResultBinding.raw("x")),
      ScenarioStep.Register("a@x.com", "x")
    )
    assertEquals(ScenarioValidation.duplicateBindingNames(clashing), List("x"))

  private val key = OpenSlotCount.key(SlotCountArgs(RefTo[Professional]("ana-ref")))
  private val viewer = RefTo[User]("0198b0b0-0000-7000-8000-0000000000ff")
  private val position = PublishedPosition("runtime", PublishedRevision.zero.next)
  private val cursor = EventId("0198b0b0-0000-7000-8000-000000000009")
  private val anonymous = AuthorizedViewer.Anonymous(Json.Null)

  private def snapshotBody(results: LiveQueryResults): Json =
    (SyncBootstrap.FullSnapshot(
      AuthorizedSnapshot(position, cursor, Map.empty, anonymous, CoverState.empty, results, Nil)
    ): SyncBootstrap[Json]).asJson

  test("the positioned snapshot is read from the sync=2 route"):
    assertEquals(ScenarioWire.positionedSnapshotUri.renderString, "/__marcel/db?sync=2")

  test("a watch request posts a request that covers nothing and watches the one key"):
    val request = ScenarioWire.watchRequest(ScenarioWire.positionedSnapshotUri, None, key)
    assertEquals(request.method, Method.POST)
    assertEquals(request.uri, ScenarioWire.positionedSnapshotUri)
    assertEquals(request.headers.get[Authorization], None)
    assertEquals(request.cookies, Nil)
    request
      .as[Json]
      .map(body =>
        assertEquals(
          body.as[SyncBootstrapRequest],
          Right(SyncBootstrapRequest(Set.empty, None, Set(key)))
        )
      )

  test("a registered viewer's watch request carries the bearer token a read does"):
    val request = ScenarioWire.watchRequest(ScenarioWire.positionedSnapshotUri, Some(viewer), key)
    val token = request.headers
      .get[Authorization]
      .map(_.credentials)
      .collect { case Credentials.Token(scheme, value) => (scheme, value) }
    assertEquals(token.map(_._1), Some(AuthScheme.Bearer))
    assertEquals(
      token.map(_._2).map(JwtCodec.verify(ScenarioWire.sessionSecret, _).map(_.userId)),
      Some(Right(viewer))
    )

  test("a full snapshot answers the watched key's outcome"):
    val ready = LiveQueryOutcome.Ready(Json.fromInt(2))
    val denied = LiveQueryOutcome.Failure(LiveQueryFailure.Denied)
    assertEquals(
      ScenarioWire.liveQueryOutcomeIn(snapshotBody(LiveQueryResults(Map(key -> ready))), key),
      Right(ready)
    )
    assertEquals(
      ScenarioWire.liveQueryOutcomeIn(snapshotBody(LiveQueryResults(Map(key -> denied))), key),
      Right(denied)
    )

  test("a snapshot without the watched key is a decode error naming the query"):
    assertEquals(
      ScenarioWire.liveQueryOutcomeIn(snapshotBody(LiveQueryResults.empty), key),
      Left(ScenarioWireDecodeError.WatchedKeyUnanswered(QueryName("OpenSlotCount")))
    )
    assertEquals(
      ScenarioWireDecodeError.WatchedKeyUnanswered(QueryName("OpenSlotCount")).render,
      "a snapshot with no outcome for the watched live query 'OpenSlotCount'"
    )

  test("a reused cache and a body that is no bootstrap are unreadable snapshots"):
    val reused: SyncBootstrap[Json] =
      SyncBootstrap.ReuseCache(
        position,
        cursor,
        anonymous,
        CoverState.empty,
        Map.empty,
        LiveQueryResults.empty,
        Nil
      )
    assertEquals(
      ScenarioWire.liveQueryOutcomeIn(reused.asJson, key),
      Left(ScenarioWireDecodeError.PositionedSnapshotUnreadable("the body reused a cache"))
    )
    assertEquals(
      ScenarioWire.liveQueryOutcomeIn(Json.obj("db" -> Json.obj()), key).left.map {
        case _: ScenarioWireDecodeError.PositionedSnapshotUnreadable => "unreadable"
        case other => other.render
      },
      Left("unreadable")
    )
    assertEquals(
      ScenarioWireDecodeError.PositionedSnapshotUnreadable("the body reused a cache").render,
      "a body that is not a full positioned snapshot: the body reused a cache"
    )
