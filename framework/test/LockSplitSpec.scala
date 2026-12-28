package marcel.test

import java.time.Instant

import cats.effect.IO
import cats.syntax.all.*
import io.circe.{Codec, Json}
import io.circe.parser.parse
import marcel.boot.*
import marcel.core.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.webhooks.*
import marcel.effects.{Clock, CommandPortRegistry, Random, SeededRandom, SystemClock}
import munit.CatsEffectSuite

import java.nio.file.{Files as JFiles, Path}
import java.util.concurrent.{
  ConcurrentLinkedQueue,
  CountDownLatch,
  Semaphore as JSemaphore,
  TimeUnit
}
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import marcel.i18n.TestMessages

class LockSplitSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 60.seconds

  private val counterName = EntityName("counter")
  private val memberName = EntityName("member")

  private val counterDef = EntityDef[Json](
    name = counterName,
    fields = Map(
      "value" -> FieldDef.Num(required = true, kind = NumberKind.Decimal),
      "note" -> FieldDef.Str(required = false)
    )
  )
  private val memberDef = EntityDef[Json](
    name = memberName,
    fields = Map("name" -> FieldDef.Str(required = true))
  )

  /** Fake port: counts live calls so tests can assert how many times a handler actually ran. */
  trait Probe:
    def tick_!(tag: String): Int
    def explode_!(): Int

  final class ProbeLive extends Probe:
    val calls = new AtomicInteger(0)
    val explodeCalls = new AtomicInteger(0)
    @volatile var explodeStarted: Option[CountDownLatch] = None
    @volatile var explodeProceed: Option[CountDownLatch] = None
    val explodeError = new IllegalStateException("provider exploded")
    def tick_!(tag: String): Int = calls.incrementAndGet()
    def explode_!(): Int =
      val _ = explodeCalls.incrementAndGet()
      explodeStarted.foreach(_.countDown())
      explodeProceed.foreach(_.await())
      throw explodeError

  final case class SplitFx(
      probe: Probe,
      clock: Clock = SystemClock,
      random: Random = SeededRandom(7L)
  )

  final case class RefArgs(ref: String) derives Codec.AsObject
  final case class NameArgs(name: String) derives Codec.AsObject

  private def spec(commandName: String): CommandSpec[Any, Unit, RefArgs, Unit] =
    new CommandSpec[Any, Unit, RefArgs, Unit]:
      override val name: CommandName = CommandName(commandName)
      def access: AccessRule[Any, Unit, RefArgs, Unit] = AccessRule.public[Any, RefArgs]
      def validate(args: RefArgs, db: TypedDb[Any], clock: Clock) = Nil
      def optimisticHint(args: RefArgs, db: TypedDb[Any]) = Nil

  private def counterValue(db: RawDb, ref: Ref): Int =
    db.get(counterName)
      .flatMap(_.get(ref))
      .flatMap(_.get("value"))
      .flatMap(_.asNumber)
      .flatMap(_.toInt)
      .getOrElse(0)

  private def setValueDraft(ref: Ref, v: Int): EventDraft =
    EventDraft.FieldUpdated(counterName, ref, Map("value" -> Json.fromInt(v)), None)

  private def noteDraft(ref: Ref, note: String): EventDraft =
    EventDraft.FieldUpdated(counterName, ref, Map("note" -> Json.fromString(note)), None)

  /** Read-modify-write increment. Optional latches gate the rounds from the test body:
    *   - `barrier`: all participants pass it together on their FIRST round (`CountDownLatch`
    *     drained to zero is a no-op for re-runs).
    *   - `roundStarted`/`proceed`: the handler announces each round after reading state and parks
    *     until the test releases it — the window where a concurrent commit is injected.
    */
  final class IncrementHandler(
      handlerSpec: CommandSpec[Any, Unit, RefArgs, Unit],
      barrier: Option[CountDownLatch] = None,
      roundStarted: Option[JSemaphore] = None,
      proceed: Option[JSemaphore] = None,
      tagOf: Int => String = _ => "increment"
  ) extends CommandHandler[Any, Unit, SplitFx, RefArgs, Unit](handlerSpec):
    val runs = new AtomicInteger(0)
    def handle(args: RefArgs, proof: Unit, ports: SplitFx)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val _ = runs.incrementAndGet()
      val v = counterValue(db.rawDb, Ref(args.ref))
      val _ = ports.probe.tick_!(tagOf(v))
      barrier.foreach { b =>
        b.countDown(); b.await()
      }
      roundStarted.foreach(_.release())
      proceed.foreach(_.acquire())
      Right(List(setValueDraft(Ref(args.ref), v + 1)))

  /** Rejects when the counter is below 1 — used to prove rejections decided against stale reads
    * re-run instead of persisting.
    */
  final class RejectIfZeroHandler(
      handlerSpec: CommandSpec[Any, Unit, RefArgs, Unit],
      roundStarted: JSemaphore,
      proceed: JSemaphore
  ) extends CommandHandler[Any, Unit, SplitFx, RefArgs, Unit](handlerSpec):
    val runs = new AtomicInteger(0)
    def handle(args: RefArgs, proof: Unit, ports: SplitFx)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val _ = runs.incrementAndGet()
      val v = counterValue(db.rawDb, Ref(args.ref))
      val _ = ports.probe.tick_!("reject-if-zero")
      roundStarted.release()
      proceed.acquire()
      if v < 1 then
        Left(
          OperationError
            .Form("TOO_SMALL", TestMessages.text(s"counter is $v, needs >= 1"))
        )
      else Right(Nil)

  /** Reads no row, so only the cursor check can flag it stale. */
  final class HistoryReadHandler(
      handlerSpec: CommandSpec[Any, Unit, RefArgs, Unit],
      roundStarted: JSemaphore,
      proceed: JSemaphore,
      writeAfter: (Ref, Int) => EventDraft
  ) extends CommandHandler[Any, Unit, SplitFx, RefArgs, Unit](handlerSpec):
    val runs = new AtomicInteger(0)
    def handle(args: RefArgs, proof: Unit, ports: SplitFx)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val _ = runs.incrementAndGet()
      val entries = db.view(using counterDef).readHistory(RefTo[Json](args.ref)).size
      roundStarted.release()
      proceed.acquire()
      Right(List(writeAfter(Ref(args.ref), entries)))

  final class EffectResultHandler(
      handlerSpec: CommandSpec[Any, Unit, RefArgs, Unit],
      roundStarted: JSemaphore,
      proceed: JSemaphore
  ) extends CommandHandler[Any, Unit, SplitFx, RefArgs, Unit](handlerSpec):
    val runs = new AtomicInteger(0)
    def handle(args: RefArgs, proof: Unit, ports: SplitFx)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val _ = runs.incrementAndGet()
      val v = counterValue(db.rawDb, Ref(args.ref))
      val delta = ports.probe.tick_!("result-delta")
      roundStarted.release()
      proceed.acquire()
      Right(List(setValueDraft(Ref(args.ref), v + delta)))

  final class BypassingEffectResultHandler(
      handlerSpec: CommandSpec[Any, Unit, RefArgs, Unit],
      callOutsideRegistry: () => Int,
      roundStarted: JSemaphore,
      proceed: JSemaphore
  ) extends CommandHandler[Any, Unit, SplitFx, RefArgs, Unit](handlerSpec):
    val runs = new AtomicInteger(0)
    def handle(args: RefArgs, proof: Unit, ports: SplitFx)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val _ = runs.incrementAndGet()
      val v = counterValue(db.rawDb, Ref(args.ref))
      val delta = callOutsideRegistry()
      roundStarted.release()
      proceed.acquire()
      Right(List(setValueDraft(Ref(args.ref), v + delta)))

  object GlobalProbeLive:
    val calls = new AtomicInteger(0)
    def tick_!(): Int = calls.incrementAndGet()

  final class ThrowingEffectHandler(
      handlerSpec: CommandSpec[Any, Unit, RefArgs, Unit]
  ) extends CommandHandler[Any, Unit, SplitFx, RefArgs, Unit](handlerSpec):
    val runs = new AtomicInteger(0)
    def handle(args: RefArgs, proof: Unit, ports: SplitFx)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val _ = runs.incrementAndGet()
      val _ = counterValue(db.rawDb, Ref(args.ref))
      val _ = ports.probe.explode_!()
      Right(Nil)

  final class StateTaggedEffectHandler(
      handlerSpec: CommandSpec[Any, Unit, RefArgs, Unit],
      firstRoundStarted: JSemaphore,
      firstRoundProceed: JSemaphore
  ) extends CommandHandler[Any, Unit, SplitFx, RefArgs, Unit](handlerSpec):
    val runs = new AtomicInteger(0)
    def handle(args: RefArgs, proof: Unit, ports: SplitFx)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val _ = runs.incrementAndGet()
      val v = counterValue(db.rawDb, Ref(args.ref))
      val _ = ports.probe.tick_!(s"value=$v")
      if v == 0 then
        firstRoundStarted.release()
        firstRoundProceed.acquire()
      Right(List(setValueDraft(Ref(args.ref), v + 1)))

  final class ClaimOnceHandler(
      handlerSpec: CommandSpec[Any, Unit, RefArgs, Unit],
      firstRoundStarted: JSemaphore,
      firstRoundProceed: JSemaphore
  ) extends CommandHandler[Any, Unit, SplitFx, RefArgs, Unit](handlerSpec):
    val runs = new AtomicInteger(0)
    def handle(args: RefArgs, proof: Unit, ports: SplitFx)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val _ = runs.incrementAndGet()
      val v = counterValue(db.rawDb, Ref(args.ref))
      if v > 0 then
        Left(
          OperationError
            .Form("ALREADY_CLAIMED", TestMessages.text(s"counter is $v"))
        )
      else
        val _ = ports.probe.tick_!("claim")
        firstRoundStarted.release()
        firstRoundProceed.acquire()
        Right(List(setValueDraft(Ref(args.ref), 1)))

  final class ClockAndRandomHandler(
      handlerSpec: CommandSpec[Any, Unit, RefArgs, Unit],
      firstRoundStarted: JSemaphore,
      firstRoundProceed: JSemaphore
  ) extends CommandHandler[Any, Unit, SplitFx, RefArgs, Unit](handlerSpec):
    val runs = new AtomicInteger(0)
    val draws = new ConcurrentLinkedQueue[Long]()
    def handle(args: RefArgs, proof: Unit, ports: SplitFx)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val _ = runs.incrementAndGet()
      val v = counterValue(db.rawDb, Ref(args.ref))
      if v > 0 then
        val _ = ports.clock.now_!()
        val _ = ports.random.nextUuid_!()
      draws.add(ports.random.nextLong_!()): Unit
      val delta = ports.probe.tick_!("after-clock-and-random")
      if v == 0 then
        firstRoundStarted.release()
        firstRoundProceed.acquire()
      Right(List(setValueDraft(Ref(args.ref), v + delta)))

  final class StagedPresenceHandler(
      handlerSpec: CommandSpec[Any, Unit, RefArgs, Unit],
      firstRoundStarted: JSemaphore,
      firstRoundProceed: JSemaphore,
      shouldRejectChangedState: Boolean
  ) extends CommandHandler[Any, Unit, SplitFx, RefArgs, Unit](handlerSpec):
    val runs = new AtomicInteger(0)
    def handle(args: RefArgs, proof: Unit, ports: SplitFx)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val _ = runs.incrementAndGet()
      val v = counterValue(db.rawDb, Ref(args.ref))
      marcel.effects.PresenceStaging.record(s"presence-$v", "subject-1")
      if v == 0 then
        firstRoundStarted.release()
        firstRoundProceed.acquire()
        Right(Nil)
      else if shouldRejectChangedState then
        Left(
          OperationError
            .Form("STATE_CHANGED", TestMessages.text(s"counter is $v"))
        )
      else Right(Nil)

  final class StateTaggedWebhook(
      firstRoundStarted: JSemaphore,
      firstRoundProceed: JSemaphore,
      shouldThrowChangedState: Boolean
  ) extends WebhookHandler[Any, SplitFx]("state-tagged"):
    def verify: WebhookVerifier = WebhookVerifier.none
    def handle(req: WebhookRequest, ports: SplitFx)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val ref = Ref(req.bodyString)
      val v = counterValue(db.rawDb, ref)
      val _ = ports.probe.tick_!(s"value=$v")
      if v == 0 then
        firstRoundStarted.release()
        firstRoundProceed.acquire()
      else if shouldThrowChangedState then throw new IllegalStateException("provider said no")
      Right(List(setValueDraft(ref, v + 1)))

  /** Blocks until the gate opens — the "slow external call" of the liveness test. */
  final class BlockingHandler(
      handlerSpec: CommandSpec[Any, Unit, RefArgs, Unit],
      started: CountDownLatch,
      gate: CountDownLatch
  ) extends CommandHandler[Any, Unit, SplitFx, RefArgs, Unit](handlerSpec):
    def handle(args: RefArgs, proof: Unit, ports: SplitFx)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      started.countDown()
      gate.await()
      Right(Nil)

  private object CreateMemberSpec extends CommandSpec[Any, Unit, NameArgs, Unit]:
    override val name: CommandName = CommandName("create_member")
    def access: AccessRule[Any, Unit, NameArgs, Unit] = AccessRule.public[Any, NameArgs]
    def validate(args: NameArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: NameArgs, db: TypedDb[Any]) = Nil

  /** Pure CRUD on `member` — the unrelated command of the liveness test. */
  private object CreateMember
      extends CommandHandler[Any, Unit, SplitFx, NameArgs, Unit](CreateMemberSpec):
    def handle(args: NameArgs, proof: Unit, ports: SplitFx)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      Right(
        List(
          EventDraft.EntityCreated(memberName, Map("name" -> Json.fromString(args.name)))
        )
      )

  /** Same-clientReqId race: both racers rendezvous on the barrier mid-handler, so both pass the
    * optimistic dedup check before either commits.
    */
  final class RacingCreateHandler(
      barrier: CountDownLatch
  ) extends CommandHandler[Any, Unit, SplitFx, NameArgs, Unit](CreateMemberSpec):
    def handle(args: NameArgs, proof: Unit, ports: SplitFx)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val _ = ports.probe.tick_!(args.name)
      barrier.countDown()
      barrier.await()
      Right(
        List(
          EventDraft.EntityCreated(memberName, Map("name" -> Json.fromString(args.name)))
        )
      )

  final class GatedCreateHandler(started: JSemaphore, gates: Vector[CountDownLatch])
      extends CommandHandler[Any, Unit, SplitFx, NameArgs, Unit](CreateMemberSpec):
    private val runs = new AtomicInteger(0)
    def handle(args: NameArgs, proof: Unit, ports: SplitFx)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val run = runs.getAndIncrement()
      val _ = ports.probe.tick_!(args.name)
      started.release()
      gates(run).await()
      Right(
        List(
          EventDraft.EntityCreated(memberName, Map("name" -> Json.fromString(args.name)))
        )
      )

  private def freshOpts(
      handlers: List[CommandHandler[?, Unit, SplitFx, ?, ?]],
      probe: ProbeLive,
      webhooks: List[WebhookHandler[?, SplitFx]] = Nil
  ): IO[RuntimeOptions[Unit, SplitFx, Unit]] =
    IO(JFiles.createTempDirectory("lock-split-spec-").resolve("app.db")).map { p =>
      RuntimeOptions[Unit, SplitFx, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(SplitFx(probe)),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = p,
        entities = List(counterDef, memberDef),
        ports = (),
        handlers = handlers,
        webhooks = webhooks
      )
    }

  private def createCounter(rt: Runtime[IO, Unit, SplitFx, Unit]): IO[Ref] =
    rt.append(EventDraft.EntityCreated(counterName, Map("value" -> Json.fromInt(0)))).map {
      case e: Event.EntityCreated => e.ref
      case other => fail(s"expected EntityCreated, got $other")
    }

  private def readTraces(logPath: Path): IO[List[Json]] =
    IO.blocking {
      val sidecar = logPath.resolveSibling("effect-traces.jsonl")
      if !JFiles.exists(sidecar) then Nil
      else
        JFiles
          .readAllLines(sidecar)
          .asScala
          .toList
          .filter(_.nonEmpty)
          .map(line => parse(line).fold(err => throw new RuntimeException(err.message), identity))
    }

  private def outcomesOf(traces: List[Json]): List[String] =
    traces.map(_.hcursor.get[String]("outcome").fold(err => fail(err.message), identity))

  private def evaluationCalls(traces: List[Json], outcome: String): List[(Int, List[Json])] =
    traces
      .filter(_.hcursor.get[String]("outcome").contains(outcome))
      .map { trace =>
        val cursor = trace.hcursor
        val calls = cursor.get[List[Json]]("effects").fold(err => fail(err.message), identity)
        (
          cursor.get[Int]("round").fold(err => fail(err.message), identity),
          calls.map(_.hcursor.downField("args").focus.getOrElse(Json.Null))
        )
      }

  private def namedResults(traces: List[Json]): List[List[(String, Json)]] =
    traces.map(
      _.hcursor.get[List[Json]]("effects").fold(err => fail(err.message), identity).map { call =>
        val cursor = call.hcursor
        val name =
          for
            port <- cursor.get[String]("port")
            method <- cursor.get[String]("method")
          yield s"$port.$method"
        (
          name.fold(err => fail(err.message), identity),
          cursor.get[Json]("result").getOrElse(Json.Null)
        )
      }
    )

  private def tracedCalls(traces: List[Json]): Int =
    traces
      .map(_.hcursor.get[List[Json]]("effects").fold(err => fail(err.message), identity).size)
      .sum

  private def tagArgs(tag: String): Json = Json.obj("tag" -> Json.fromString(tag))

  test("liveness: an unrelated CRUD command completes while a slow handler is mid-flight") {
    val started = new CountDownLatch(1)
    val gate = new CountDownLatch(1)
    val probe = new ProbeLive
    val blocking = new BlockingHandler(spec("block"), started, gate)
    for
      opts <- freshOpts(List(blocking, CreateMember), probe)
      _ <- Runtime.create(opts).use { rt =>
        for
          fiberA <- rt.invoke(blocking, RefArgs("-"), clientReqId = ClientReqId("slow")).start
          _ <- IO.blocking(started.await())
          // The acceptance criterion: B lands while A's handler is still parked. On the
          // pre-split runtime A holds the writer lock here and this times out.
          events <- rt
            .invoke(CreateMember, NameArgs("zoe"), clientReqId = ClientReqId("fast"))
            .timeout(10.seconds)
          _ <- IO(assertEquals(events.size, 2)) // CommandInvoked + EntityCreated
          _ <- IO(gate.countDown())
          _ <- fiberA.joinWithNever
          db <- rt.state
        yield assertEquals(db.getOrElse(memberName, Map.empty).size, 1)
      }
    yield ()
  }

  test("lost update: N concurrent increments of one counter serialize to exactly N") {
    val n = 8
    val barrier = new CountDownLatch(n)
    val probe = new ProbeLive
    val inc = new IncrementHandler(spec("inc"), barrier = Some(barrier))
    for
      opts <- freshOpts(List(inc), probe)
      _ <- Runtime.create(opts).use { rt =>
        for
          ref <- createCounter(rt)
          _ <- (1 to n).toList.parTraverse_ { i =>
            rt.invoke(inc, RefArgs(ref.value), clientReqId = ClientReqId(s"inc-$i"))
          }
          db <- rt.state
        yield assertEquals(counterValue(db, ref), n)
      }
      traces <- readTraces(opts.dbPath)
      outcomes = outcomesOf(traces)
    yield
      assertEquals(outcomes.count(_ == "invoked"), n)
      assertEquals(outcomes.toSet - "invoked" - "superseded", Set.empty[String])
      assertEquals(
        tracedCalls(traces),
        probe.calls.get(),
        "every live call is traced once, committed or superseded"
      )
      assert(inc.runs.get() >= n * 2 - 1, "state conflicts still re-evaluate handler logic")
  }

  test("conflict re-run: the committing evaluation uses its own live call") {
    val roundStarted = new JSemaphore(0)
    val proceed = new JSemaphore(0)
    val probe = new ProbeLive
    val withResult = new EffectResultHandler(spec("withResult"), roundStarted, proceed)
    for
      opts <- freshOpts(List(withResult), probe)
      result <- Runtime.create(opts).use { rt =>
        for
          ref <- createCounter(rt)
          fiberA <- rt
            .invoke(withResult, RefArgs(ref.value), clientReqId = ClientReqId("occ"))
            .start
          // Round 1 has read value=0 and is parked; commit value=5 underneath it.
          _ <- IO.blocking(roundStarted.acquire())
          _ <- rt.appendBatch(List(setValueDraft(ref, 5)))
          _ <- IO(proceed.release())
          // Round 2 re-runs live against fresh state; release it with no interference.
          _ <- IO.blocking(roundStarted.acquire())
          _ <- IO(proceed.release())
          _ <- fiberA.joinWithNever
          db <- rt.state
        yield (counterValue(db, ref), probe.calls.get(), withResult.runs.get())
      }
      traces <- readTraces(opts.dbPath)
    yield
      val (finalValue, liveCalls, handlerRuns) = result
      assertEquals(finalValue, 7, "the fresh state (5) uses the second provider result (2)")
      assertEquals(handlerRuns, 2, "the handler logic must re-evaluate against fresh state")
      assertEquals(liveCalls, 2, "every evaluation calls the provider")
      assertEquals(outcomesOf(traces), List("superseded", "invoked"))
      assertEquals(tracedCalls(traces), 2, "each live call appears in exactly one trace record")
  }

  test("adversarial: a captured raw port bypasses the journal and repeats on a stale round") {
    val roundStarted = new JSemaphore(0)
    val proceed = new JSemaphore(0)
    val raw = new ProbeLive
    val handler = new BypassingEffectResultHandler(
      spec("capturedRawBypass"),
      () => raw.tick_!("outside-registry"),
      roundStarted,
      proceed
    )
    for
      opts <- freshOpts(List(handler), new ProbeLive)
      result <- Runtime.create(opts).use { rt =>
        for
          ref <- createCounter(rt)
          fiber <- rt
            .invoke(handler, RefArgs(ref.value), clientReqId = ClientReqId("raw-bypass"))
            .start
          _ <- IO.blocking(roundStarted.acquire())
          _ <- rt.appendBatch(List(setValueDraft(ref, 5)))
          _ <- IO(proceed.release())
          _ <- IO.blocking(roundStarted.acquire())
          _ <- IO(proceed.release())
          _ <- fiber.joinWithNever
          db <- rt.state
        yield (counterValue(db, ref), raw.calls.get(), handler.runs.get())
      }
      traces <- readTraces(opts.dbPath)
    yield
      val (finalValue, liveCalls, runs) = result
      assertEquals(finalValue, 7, "fresh state 5 used the repeated raw call's second result")
      assertEquals(runs, 2)
      assertEquals(liveCalls, 2, "the raw receiver never crossed EffectRewire")
      assertEquals(traces, Nil, "bypassed calls cannot appear in the effect journal sidecar")
  }

  test("adversarial: a global Live call bypasses the journal and repeats on a stale round") {
    val roundStarted = new JSemaphore(0)
    val proceed = new JSemaphore(0)
    GlobalProbeLive.calls.set(0)
    val handler = new BypassingEffectResultHandler(
      spec("globalLiveBypass"),
      () => GlobalProbeLive.tick_!(),
      roundStarted,
      proceed
    )
    for
      opts <- freshOpts(List(handler), new ProbeLive)
      result <- Runtime.create(opts).use { rt =>
        for
          ref <- createCounter(rt)
          fiber <- rt
            .invoke(handler, RefArgs(ref.value), clientReqId = ClientReqId("live-bypass"))
            .start
          _ <- IO.blocking(roundStarted.acquire())
          _ <- rt.appendBatch(List(setValueDraft(ref, 5)))
          _ <- IO(proceed.release())
          _ <- IO.blocking(roundStarted.acquire())
          _ <- IO(proceed.release())
          _ <- fiber.joinWithNever
          db <- rt.state
        yield (counterValue(db, ref), GlobalProbeLive.calls.get(), handler.runs.get())
      }
      traces <- readTraces(opts.dbPath)
    yield
      val (finalValue, liveCalls, runs) = result
      assertEquals(finalValue, 7, "fresh state 5 used the repeated global call's second result")
      assertEquals(runs, 2)
      assertEquals(liveCalls, 2, "the global singleton never crossed EffectRewire")
      assertEquals(traces, Nil, "bypassed calls cannot appear in the effect journal sidecar")
  }

  test("no-conflict disjoint writes: a concurrent commit to another entity causes zero re-runs") {
    val roundStarted = new JSemaphore(0)
    val proceed = new JSemaphore(0)
    val probe = new ProbeLive
    val inc =
      new IncrementHandler(spec("inc"), roundStarted = Some(roundStarted), proceed = Some(proceed))
    for
      opts <- freshOpts(List(inc), probe)
      result <- Runtime.create(opts).use { rt =>
        for
          ref <- createCounter(rt)
          fiberA <- rt.invoke(inc, RefArgs(ref.value), clientReqId = ClientReqId("disj")).start
          _ <- IO.blocking(roundStarted.acquire())
          // Concurrent write to a DIFFERENT entity — not in the handler's read set.
          _ <- rt.appendBatch(
            List(EventDraft.EntityCreated(memberName, Map("name" -> Json.fromString("bob"))))
          )
          _ <- IO(proceed.release())
          _ <- fiberA.joinWithNever
          db <- rt.state
        yield (
          counterValue(db, ref),
          probe.calls.get(),
          inc.runs.get(),
          db.getOrElse(memberName, Map.empty).size
        )
      }
      traces <- readTraces(opts.dbPath)
    yield
      val (finalValue, liveCalls, handlerRuns, members) = result
      assertEquals(finalValue, 1)
      assertEquals(liveCalls, 1, "no conflict => the handler must run exactly once")
      assertEquals(handlerRuns, 1)
      assertEquals(members, 1)
      assertEquals(outcomesOf(traces), List("invoked"))
  }

  test("dedup race: two concurrent invokes with the same clientReqId append once") {
    val barrier = new CountDownLatch(2)
    val probe = new ProbeLive
    val racing = new RacingCreateHandler(barrier)
    for
      opts <- freshOpts(List(racing), probe)
      _ <- Runtime.create(opts).use { rt =>
        for
          results <- (
            rt.invoke(racing, NameArgs("dup"), clientReqId = ClientReqId("same")),
            rt.invoke(racing, NameArgs("dup"), clientReqId = ClientReqId("same"))
          ).parTupled
          (a, b) = results
          db <- rt.state
        yield
          assertEquals(a, b, "both racers must observe the same committed events")
          assertEquals(db.getOrElse(memberName, Map.empty).size, 1, "exactly one append")
      }
      traces <- readTraces(opts.dbPath)
    yield
      assertEquals(outcomesOf(traces).sorted, List("invoked", "superseded"))
      assertEquals(evaluationCalls(traces, "superseded"), List(1 -> List(tagArgs("dup"))))
      assertEquals(tracedCalls(traces), 2)
  }

  test("degraded fallback: conflicts on every optimistic round still terminate") {
    val roundStarted = new JSemaphore(0)
    val proceed = new JSemaphore(0)
    val probe = new ProbeLive
    val inc =
      new IncrementHandler(spec("inc"), roundStarted = Some(roundStarted), proceed = Some(proceed))
    for
      opts <- freshOpts(List(inc), probe)
      result <- Runtime.create(opts).use { rt =>
        for
          ref <- createCounter(rt)
          fiberA <- rt.invoke(inc, RefArgs(ref.value), clientReqId = ClientReqId("fall")).start
          // Rounds 1..3: invalidate the read set while the round is parked. Round 4 is the
          // fully-locked fallback — it parks too (holding the lock), so it is released with no
          // interference (an appendBatch here would deadlock the test, not the runtime).
          _ <- (1 to 3).toList.traverse_ { i =>
            for
              _ <- IO.blocking(roundStarted.acquire())
              _ <- rt.appendBatch(List(noteDraft(ref, s"intruder-$i")))
              _ <- IO(proceed.release())
            yield ()
          }
          _ <- IO.blocking(roundStarted.acquire())
          _ <- IO(proceed.release())
          _ <- fiberA.joinWithNever
          db <- rt.state
        yield (counterValue(db, ref), probe.calls.get(), inc.runs.get())
      }
      traces <- readTraces(opts.dbPath)
    yield
      val (finalValue, liveCalls, handlerRuns) = result
      assertEquals(finalValue, 1, "the locked run reads authoritative state (note-only writes)")
      assertEquals(handlerRuns, 4, "3 optimistic evaluations + 1 locked evaluation")
      assertEquals(liveCalls, 4, "every evaluation calls the provider")
      assertEquals(outcomesOf(traces), List("superseded", "superseded", "superseded", "invoked"))
  }

  test("the locked fallback commits its own path and traces each earlier one as superseded") {
    val roundStarted = new JSemaphore(0)
    val proceed = new JSemaphore(0)
    val probe = new ProbeLive
    val inc = new IncrementHandler(
      spec("taggedInc"),
      roundStarted = Some(roundStarted),
      proceed = Some(proceed),
      tagOf = v => s"value=$v"
    )
    for
      opts <- freshOpts(List(inc), probe)
      finalValue <- Runtime.create(opts).use { rt =>
        for
          ref <- createCounter(rt)
          fiber <- rt.invoke(inc, RefArgs(ref.value), clientReqId = ClientReqId("fall-tag")).start
          _ <- (1 to 3).toList.traverse_ { i =>
            for
              _ <- IO.blocking(roundStarted.acquire())
              _ <- rt.appendBatch(List(setValueDraft(ref, i)))
              _ <- IO(proceed.release())
            yield ()
          }
          _ <- IO.blocking(roundStarted.acquire())
          _ <- IO(proceed.release())
          _ <- fiber.joinWithNever
          db <- rt.state
        yield counterValue(db, ref)
      }
      traces <- readTraces(opts.dbPath)
    yield
      assertEquals(finalValue, 4)
      assertEquals(probe.calls.get(), 4)
      assertEquals(outcomesOf(traces), List("superseded", "superseded", "superseded", "invoked"))
      assertEquals(
        evaluationCalls(traces, "superseded"),
        List(1, 2, 3).map(evaluation => (evaluation, List(tagArgs(s"value=${evaluation - 1}"))))
      )
  }

  test("a commit admission failure after live calls traces them as aborted") {
    val probe = new ProbeLive
    val inc = new IncrementHandler(spec("inc"))
    val refused = new IllegalStateException("ship admission refused")
    val isArmed = new java.util.concurrent.atomic.AtomicBoolean(false)
    val armedAdmissions = new AtomicInteger(0)
    val failSecondArmedAdmission = IO.defer {
      val isCommitAdmission = isArmed.get() && armedAdmissions.incrementAndGet() == 2
      IO.raiseWhen(isCommitAdmission)(refused)
    }
    for
      opts <- freshOpts(List(inc), probe)
      outcome <- Runtime
        .create(opts.copy(afterShipQueueAdmission = failSecondArmedAdmission))
        .use { rt =>
          for
            ref <- createCounter(rt)
            _ <- IO(isArmed.set(true))
            result <- rt
              .invoke(inc, RefArgs(ref.value), clientReqId = ClientReqId("refused"))
              .attempt
          yield result
        }
      traces <- readTraces(opts.dbPath)
    yield
      assertEquals(outcome, Left(refused))
      assertEquals(probe.calls.get(), 1)
      assertEquals(evaluationCalls(traces, "aborted"), List((1, List(tagArgs("increment")))))
      assertEquals(outcomesOf(traces), List("aborted"))
  }

  test("an invocation cancelled before its commit traces its live calls as aborted") {
    val probe = new ProbeLive
    val inc = new IncrementHandler(spec("inc"))
    val isArmed = new java.util.concurrent.atomic.AtomicBoolean(false)
    val armedAdmissions = new AtomicInteger(0)
    val cancelCommitAdmission = IO.defer {
      val isCommitAdmission = isArmed.get() && armedAdmissions.incrementAndGet() == 2
      IO.whenA(isCommitAdmission)(IO.canceled)
    }
    for
      opts <- freshOpts(List(inc), probe)
      (outcome, finalValue) <- Runtime
        .create(opts.copy(afterShipQueueAdmission = cancelCommitAdmission))
        .use { rt =>
          for
            ref <- createCounter(rt)
            _ <- IO(isArmed.set(true))
            fiber <- rt.invoke(inc, RefArgs(ref.value), clientReqId = ClientReqId("gone")).start
            outcome <- fiber.join
            db <- rt.state
          yield (outcome, counterValue(db, ref))
        }
      traces <- readTraces(opts.dbPath)
    yield
      assert(outcome.isCanceled, outcome.toString)
      assertEquals(finalValue, 0)
      assertEquals(probe.calls.get(), 1)
      assertEquals(outcomesOf(traces), List("aborted"))
      assertEquals(evaluationCalls(traces, "aborted"), List((1, List(tagArgs("increment")))))
  }

  test("an invocation cancelled during its commit handoff traces the committed calls") {
    val probe = new ProbeLive
    val inc = new IncrementHandler(spec("inc"))
    val isArmed = new java.util.concurrent.atomic.AtomicBoolean(false)
    val cancelDuringHandoff = IO.defer(IO.whenA(isArmed.getAndSet(false))(IO.canceled))
    for
      opts <- freshOpts(List(inc), probe)
      (outcome, finalValue) <- Runtime
        .create(opts.copy(beforeShipQueueHandoff = cancelDuringHandoff))
        .use { rt =>
          for
            ref <- createCounter(rt)
            _ <- IO(isArmed.set(true))
            fiber <- rt.invoke(inc, RefArgs(ref.value), clientReqId = ClientReqId("cut")).start
            outcome <- fiber.join
            db <- rt.writerDb
          yield (outcome, counterValue(db.rawDb, ref))
        }
      traces <- readTraces(opts.dbPath)
    yield
      assert(outcome.isCanceled, outcome.toString)
      assertEquals(finalValue, 1)
      assertEquals(outcomesOf(traces), List("invoked"))
      assertEquals(tracedCalls(traces), 1)
  }

  test("a dedup loser cancelled after its locked check traces its calls as superseded") {
    val started = new JSemaphore(0)
    val gates = Vector.fill(2)(new CountDownLatch(1))
    val probe = new ProbeLive
    val gated = new GatedCreateHandler(started, gates)
    val isArmed = new java.util.concurrent.atomic.AtomicBoolean(false)
    val cancelAfterAttempt = IO.defer(IO.whenA(isArmed.getAndSet(false))(IO.canceled))
    for
      opts <- freshOpts(List(gated), probe)
      outcome <- Runtime.create(opts.copy(afterCommitAttempt = cancelAfterAttempt)).use { rt =>
        val invoke = rt.invoke(gated, NameArgs("dup"), clientReqId = ClientReqId("same"))
        for
          winner <- invoke.start
          _ <- IO.blocking(started.acquire())
          loser <- invoke.start
          _ <- IO.blocking(started.acquire())
          _ <- IO(gates(0).countDown())
          _ <- winner.joinWithNever
          _ <- IO(isArmed.set(true))
          _ <- IO(gates(1).countDown())
          outcome <- loser.join
        yield outcome
      }
      traces <- readTraces(opts.dbPath)
    yield
      assert(outcome.isCanceled, outcome.toString)
      assertEquals(outcomesOf(traces), List("invoked", "superseded"))
      assertEquals(evaluationCalls(traces, "superseded"), List(1 -> List(tagArgs("dup"))))
  }

  test("rejection staleness: a rejection decided against stale reads re-runs and accepts") {
    val roundStarted = new JSemaphore(0)
    val proceed = new JSemaphore(0)
    val probe = new ProbeLive
    val rejecting = new RejectIfZeroHandler(spec("rejectIfZero"), roundStarted, proceed)
    for
      opts <- freshOpts(List(rejecting), probe)
      result <- Runtime.create(opts).use { rt =>
        for
          ref <- createCounter(rt)
          fiberA <- rt
            .invoke(rejecting, RefArgs(ref.value), clientReqId = ClientReqId("rej"))
            .attempt
            .start
          // Round 1 read value=0 (it would reject); make the read stale with a passing value.
          _ <- IO.blocking(roundStarted.acquire())
          _ <- rt.appendBatch(List(setValueDraft(ref, 1)))
          _ <- IO(proceed.release())
          // Round 2 reads value=1 and accepts.
          _ <- IO.blocking(roundStarted.acquire())
          _ <- IO(proceed.release())
          outcome <- fiberA.joinWithNever
        yield (outcome, probe.calls.get(), rejecting.runs.get())
      }
    yield
      val (outcome, liveCalls, handlerRuns) = result
      assert(outcome.isRight, s"stale rejection must re-run and accept, got $outcome")
      assertEquals(handlerRuns, 2)
      assertEquals(liveCalls, 2)
  }

  test("a provider exception after a conflict is raised again and persists one rejection") {
    val started = new CountDownLatch(1)
    val proceed = new CountDownLatch(1)
    val probe = new ProbeLive
    probe.explodeStarted = Some(started)
    probe.explodeProceed = Some(proceed)
    val throwing = new ThrowingEffectHandler(spec("throwingEffect"))
    for
      opts <- freshOpts(List(throwing), probe)
      result <- Runtime.create(opts).use { rt =>
        for
          ref <- createCounter(rt)
          fiber <- rt
            .invoke(throwing, RefArgs(ref.value), clientReqId = ClientReqId("throw-replay"))
            .attempt
            .start
          _ <- IO.blocking(started.await())
          _ <- rt.appendBatch(List(setValueDraft(ref, 5)))
          _ <- IO(proceed.countDown())
          outcome <- fiber.joinWithNever
          db <- rt.state
        yield (outcome, counterValue(db, ref))
      }
      events <- EventStore.readAll(opts.dbPath)
      rejections = events.collect { case ev: Event.CommandRejected => ev }
    yield
      val (outcome, value) = result
      val rejected = outcome match
        case Left(err: CommandRejectedError) => err
        case other => fail(s"expected CommandRejectedError, got $other")
      assertEquals(rejected.errors.map(OperationError.code), List("HANDLER_THREW"))
      assertEquals(value, 5, "the rejected handler must append no domain consequence")
      assertEquals(probe.explodeCalls.get(), 2)
      assertEquals(throwing.runs.get(), 2)
      assertEquals(rejections.size, 1)
  }

  test("FEL-484: a state check that rejects before the port returns the domain rejection") {
    val firstRoundStarted = new JSemaphore(0)
    val firstRoundProceed = new JSemaphore(0)
    val probe = new ProbeLive
    val claim = new ClaimOnceHandler(spec("claimOnce"), firstRoundStarted, firstRoundProceed)
    for
      opts <- freshOpts(List(claim), probe)
      result <- Runtime.create(opts).use { rt =>
        for
          ref <- createCounter(rt)
          fiber <- rt
            .invoke(claim, RefArgs(ref.value), clientReqId = ClientReqId("claim-once"))
            .attempt
            .start
          _ <- IO.blocking(firstRoundStarted.acquire())
          _ <- rt.appendBatch(List(setValueDraft(ref, 5)))
          _ <- IO(firstRoundProceed.release())
          outcome <- fiber.joinWithNever
          db <- rt.state
        yield (outcome, counterValue(db, ref))
      }
      traces <- readTraces(opts.dbPath)
    yield
      val (outcome, value) = result
      val rejected = outcome match
        case Left(err: CommandRejectedError) => err
        case other => fail(s"expected CommandRejectedError, got $other")
      assertEquals(rejected.errors.map(OperationError.code), List("ALREADY_CLAIMED"))
      assertEquals(value, 5)
      assertEquals(probe.calls.get(), 1)
      assertEquals(claim.runs.get(), 2)
      assertEquals(outcomesOf(traces), List("superseded"))
      assertEquals(evaluationCalls(traces, "superseded"), List((1, List(tagArgs("claim")))))
  }

  test("changed effect args after a conflict run live and commit the fresh outcome") {
    val firstRoundStarted = new JSemaphore(0)
    val firstRoundProceed = new JSemaphore(0)
    val probe = new ProbeLive
    val tagged =
      new StateTaggedEffectHandler(spec("stateTagged"), firstRoundStarted, firstRoundProceed)
    for
      opts <- freshOpts(List(tagged), probe)
      value <- Runtime.create(opts).use { rt =>
        for
          ref <- createCounter(rt)
          fiber <- rt
            .invoke(tagged, RefArgs(ref.value), clientReqId = ClientReqId("changed-args"))
            .start
          _ <- IO.blocking(firstRoundStarted.acquire())
          _ <- rt.appendBatch(List(setValueDraft(ref, 5)))
          _ <- IO(firstRoundProceed.release())
          _ <- fiber.joinWithNever
          db <- rt.state
        yield counterValue(db, ref)
      }
      traces <- readTraces(opts.dbPath)
    yield
      assertEquals(value, 6)
      assertEquals(probe.calls.get(), 2)
      assertEquals(tagged.runs.get(), 2)
      assertEquals(outcomesOf(traces), List("superseded", "invoked"))
      assertEquals(evaluationCalls(traces, "superseded"), List((1, List(tagArgs("value=0")))))
  }

  test("clock reads and random draws repeat across evaluations and are traced") {
    val firstRoundStarted = new JSemaphore(0)
    val firstRoundProceed = new JSemaphore(0)
    val probe = new ProbeLive
    val handler =
      new ClockAndRandomHandler(spec("clockAndRandom"), firstRoundStarted, firstRoundProceed)
    for
      opts <- freshOpts(List(handler), probe)
      value <- Runtime.create(opts).use { rt =>
        for
          ref <- createCounter(rt)
          fiber <- rt
            .invoke(handler, RefArgs(ref.value), clientReqId = ClientReqId("clock-random"))
            .start
          _ <- IO.blocking(firstRoundStarted.acquire())
          _ <- rt.appendBatch(List(setValueDraft(ref, 5)))
          _ <- IO(firstRoundProceed.release())
          _ <- fiber.joinWithNever
          db <- rt.state
        yield counterValue(db, ref)
      }
      traces <- readTraces(opts.dbPath)
    yield
      assertEquals(value, 7)
      assertEquals(handler.runs.get(), 2)
      assertEquals(probe.calls.get(), 2)
      assertEquals(handler.draws.asScala.toList.distinct.size, 1)
      assertEquals(outcomesOf(traces), List("superseded", "invoked"))
      val calls = namedResults(traces)
      assertEquals(
        calls.map(_.map(_._1)),
        List(
          List("random.nextLong_!", "probe.tick_!"),
          List("clock.now_!", "random.nextUuid_!", "random.nextLong_!", "probe.tick_!")
        )
      )
      assertEquals(
        calls.flatten.collect { case (name, result) if name.startsWith("random.") => result },
        List.fill(3)(Json.fromString("<redacted:random>"))
      )
  }

  test("only the committing evaluation's presence staging is applied") {
    val firstRoundStarted = new JSemaphore(0)
    val firstRoundProceed = new JSemaphore(0)
    val handler = new StagedPresenceHandler(
      spec("stagedPresence"),
      firstRoundStarted,
      firstRoundProceed,
      shouldRejectChangedState = false
    )
    for
      _ <- IO(marcel.effects.PresenceRegistry.clear())
      opts <- freshOpts(List(handler), new ProbeLive)
      _ <- Runtime.create(opts).use { rt =>
        for
          ref <- createCounter(rt)
          fiber <- rt
            .invoke(handler, RefArgs(ref.value), clientReqId = ClientReqId("presence-commit"))
            .start
          _ <- IO.blocking(firstRoundStarted.acquire())
          _ <- rt.appendBatch(List(setValueDraft(ref, 5)))
          _ <- IO(firstRoundProceed.release())
          _ <- fiber.joinWithNever
        yield ()
      }
      stale <- IO(marcel.effects.PresenceRegistry.claim("presence-0", Instant.now()))
      fresh <- IO(marcel.effects.PresenceRegistry.claim("presence-5", Instant.now()))
      _ <- IO(marcel.effects.PresenceRegistry.clear())
    yield
      assertEquals(stale, None)
      assertEquals(fresh, Some("subject-1"))
      assertEquals(handler.runs.get(), 2)
  }

  test("a rejected final evaluation applies no presence staging") {
    val firstRoundStarted = new JSemaphore(0)
    val firstRoundProceed = new JSemaphore(0)
    val handler = new StagedPresenceHandler(
      spec("stagedPresenceRejected"),
      firstRoundStarted,
      firstRoundProceed,
      shouldRejectChangedState = true
    )
    for
      _ <- IO(marcel.effects.PresenceRegistry.clear())
      opts <- freshOpts(List(handler), new ProbeLive)
      outcome <- Runtime.create(opts).use { rt =>
        for
          ref <- createCounter(rt)
          fiber <- rt
            .invoke(handler, RefArgs(ref.value), clientReqId = ClientReqId("presence-rejected"))
            .attempt
            .start
          _ <- IO.blocking(firstRoundStarted.acquire())
          _ <- rt.appendBatch(List(setValueDraft(ref, 1)))
          _ <- IO(firstRoundProceed.release())
          result <- fiber.joinWithNever
        yield result
      }
      stale <- IO(marcel.effects.PresenceRegistry.claim("presence-0", Instant.now()))
      fresh <- IO(marcel.effects.PresenceRegistry.claim("presence-1", Instant.now()))
      _ <- IO(marcel.effects.PresenceRegistry.clear())
    yield
      outcome match
        case Left(err: CommandRejectedError) =>
          assertEquals(err.errors.map(OperationError.code), List("STATE_CHANGED"))
        case other => fail(s"expected CommandRejectedError, got $other")
      assertEquals((stale, fresh), (None, None))
  }

  test("webhook: changed effect args after a conflict commit the fresh outcome") {
    val firstRoundStarted = new JSemaphore(0)
    val firstRoundProceed = new JSemaphore(0)
    val probe = new ProbeLive
    val webhook =
      new StateTaggedWebhook(firstRoundStarted, firstRoundProceed, shouldThrowChangedState = false)
    for
      opts <- freshOpts(Nil, probe, List(webhook))
      value <- Runtime.create(opts).use { rt =>
        for
          ref <- createCounter(rt)
          fiber <- rt
            .invokeWebhook(webhook.name, webhookRequest(ref), ClientReqId("webhook-changed"))
            .start
          _ <- IO.blocking(firstRoundStarted.acquire())
          _ <- rt.appendBatch(List(setValueDraft(ref, 5)))
          _ <- IO(firstRoundProceed.release())
          _ <- fiber.joinWithNever
          db <- rt.state
        yield counterValue(db, ref)
      }
      traces <- readTraces(opts.dbPath)
    yield
      assertEquals(value, 6)
      assertEquals(probe.calls.get(), 2)
      assertEquals(outcomesOf(traces), List("superseded", "invoked"))
  }

  test("webhook: a propagated throw traces every live call as aborted") {
    val firstRoundStarted = new JSemaphore(0)
    val firstRoundProceed = new JSemaphore(0)
    val probe = new ProbeLive
    val webhook =
      new StateTaggedWebhook(firstRoundStarted, firstRoundProceed, shouldThrowChangedState = true)
    for
      opts <- freshOpts(Nil, probe, List(webhook))
      outcome <- Runtime.create(opts).use { rt =>
        for
          ref <- createCounter(rt)
          fiber <- rt
            .invokeWebhook(webhook.name, webhookRequest(ref), ClientReqId("webhook-throw"))
            .attempt
            .start
          _ <- IO.blocking(firstRoundStarted.acquire())
          _ <- rt.appendBatch(List(setValueDraft(ref, 5)))
          _ <- IO(firstRoundProceed.release())
          result <- fiber.joinWithNever
        yield result
      }
      traces <- readTraces(opts.dbPath)
      events <- EventStore.readAll(opts.dbPath)
    yield
      outcome match
        case Left(err: IllegalStateException) => assertEquals(err.getMessage, "provider said no")
        case other => fail(s"expected the handler's throw, got $other")
      assertEquals(outcomesOf(traces), List("aborted", "aborted"))
      assertEquals(
        evaluationCalls(traces, "aborted"),
        List((1, List(tagArgs("value=0"))), (2, List(tagArgs("value=5"))))
      )
      assertEquals(events.collect { case ev: Event.CommandRejected => ev }, Nil)
  }

  private def webhookRequest(ref: Ref): WebhookRequest =
    WebhookRequest.of(ref.value.getBytes(java.nio.charset.StandardCharsets.UTF_8), Nil, Map.empty)

  test("history conflict: a command that read history re-runs after a concurrent commit") {
    val roundStarted = new JSemaphore(0)
    val proceed = new JSemaphore(0)
    val probe = new ProbeLive
    val counting = new HistoryReadHandler(
      spec("historyCount"),
      roundStarted,
      proceed,
      (ref, entries) => noteDraft(ref, s"$entries entries")
    )
    for
      opts <- freshOpts(List(counting), probe)
      result <- Runtime.create(opts).use { rt =>
        for
          ref <- createCounter(rt)
          fiberA <- rt
            .invoke(counting, RefArgs(ref.value), clientReqId = ClientReqId("history"))
            .start
          _ <- IO.blocking(roundStarted.acquire())
          _ <- rt.appendBatch(List(setValueDraft(ref, 5)))
          _ <- IO(proceed.release())
          reran <- IO.blocking(roundStarted.tryAcquire(10, TimeUnit.SECONDS))
          _ <- IO(proceed.release())
          _ <- fiberA.joinWithNever
          db <- rt.state
        yield (reran, db.get(counterName).flatMap(_.get(ref)).flatMap(_.get("note")))
      }
    yield
      val (reran, note) = result
      assert(reran, "the stale history read must re-run the handler")
      assertEquals(counting.runs.get(), 2)
      assertEquals(note, Some(Json.fromString("2 entries")))
  }

  test("history conflict: a record recreated and deleted again re-runs the reader") {
    val roundStarted = new JSemaphore(0)
    val proceed = new JSemaphore(0)
    val probe = new ProbeLive
    val sizing = new HistoryReadHandler(
      spec("historySize"),
      roundStarted,
      proceed,
      (_, entries) =>
        EventDraft.EntityCreated(memberName, Map("name" -> Json.fromString(s"$entries")))
    )
    for
      opts <- freshOpts(List(sizing), probe)
      result <- Runtime.create(opts).use { rt =>
        for
          ref <- createCounter(rt)
          _ <- rt.appendBatch(List(EventDraft.EntityDeleted(counterName, ref)))
          fiberA <- rt
            .invoke(sizing, RefArgs(ref.value), clientReqId = ClientReqId("cycle"))
            .start
          _ <- IO.blocking(roundStarted.acquire())
          _ <- rt.appendBatch(
            List(
              EventDraft.EntityCreated(
                counterName,
                Map("value" -> Json.fromInt(0)),
                Some(RefTarget.Resolved(RefTo[Json](ref.value)))
              )
            )
          )
          _ <- rt.appendBatch(List(EventDraft.EntityDeleted(counterName, ref)))
          _ <- IO(proceed.release())
          reran <- IO.blocking(roundStarted.tryAcquire(10, TimeUnit.SECONDS))
          _ <- IO(proceed.release())
          _ <- fiberA.joinWithNever
          db <- rt.state
        yield (reran, db.getOrElse(memberName, Map.empty).values.toList)
      }
    yield
      val (reran, members) = result
      assert(reran, "the history grew while the entity's rows returned to empty")
      assertEquals(sizing.runs.get(), 2)
      assertEquals(members.map(_.get("name")), List(Some(Json.fromString("4"))))
  }
