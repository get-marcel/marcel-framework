package marcel.effects

import io.circe.Json
import marcel.core.{
  ClientReqId,
  CommandName,
  Commit,
  Event,
  EventEnvelope,
  EventId,
  OperationError,
  RawDb,
  TxnId
}
import marcel.effects.TestOnlyEffectCapabilities.given
import marcel.i18n.TestMessages

import java.time.Instant
import java.util.concurrent.atomic.AtomicInteger
import java.util.concurrent.{Callable, Executors, TimeUnit}
import scala.jdk.CollectionConverters.*

final case class RandomRegistry(
    clock: Clock = SystemClock,
    random: Random = SeededRandom(42L),
    pager: Pager = new FakePager
)

final class FailingOnceRandom extends SecureRandomPort:
  val calls = AtomicInteger()

  override def nextLong_!()(using ReadEffect): Long =
    val call = calls.incrementAndGet()
    if call == 1 then throw new IllegalStateException("entropy unavailable") else call.toLong

class CommandInvocationSpec extends munit.FunSuite:

  private val invocationClock = FrozenClock.at(Instant.parse("2026-03-01T15:30:00Z"))
  private val settledAt = Instant.parse("2026-03-01T15:31:00Z")
  private val committedAt = Instant.parse("2026-03-01T15:30:01Z")

  private def invocationOf(
      registry: RandomRegistry,
      rewire: EffectRewire[RandomRegistry] = EffectRewire.noop
  ): CommandInvocation[RandomRegistry] =
    CommandInvocation.of(
      CommandName("Cmd"),
      CommandPortRegistry(registry)(using
        CommandPortRegistry.Derivation(rewire, PortSubstitution.derived[RandomRegistry])
      ),
      invocationClock
    )

  private def portsOf(invocation: CommandInvocation[RandomRegistry]): RandomRegistry =
    invocation.startEvaluation()._2

  private def commitOf(head: Event): Commit =
    Commit(List(head), Map.empty: RawDb, Map.empty: RawDb, EventId("base"), head.envelope.id)

  private val envelope = EventEnvelope(EventId("evt-1"), committedAt, TxnId("txn-1"))

  private val invoked: Event =
    Event.CommandInvoked(envelope, CommandName("Cmd"), Map.empty, None, ClientReqId("r1"))

  private val rejected: Event = Event.CommandRejected(
    envelope,
    CommandName("Cmd"),
    Map.empty,
    None,
    List(OperationError.Form("NOPE", TestMessages.text("no"))),
    ClientReqId("r1")
  )

  private def outcomesOf(settled: List[SettledEvaluation]): List[(EffectTraceOutcome, Instant)] =
    settled.map(evaluation => evaluation.outcome -> evaluation.at)

  test("the Clock port is the invocation clock and every other port keeps its value"):
    val registry = RandomRegistry()
    val invocation = invocationOf(registry)
    val ports = portsOf(invocation)
    assert(ports.clock eq invocationClock)
    assert(ports.pager eq registry.pager)
    assert(invocation.clock eq invocationClock)

  test("the evaluation traces the invocation's clock read and replayed draw"):
    val invocation = invocationOf(RandomRegistry(), EffectRewire.derived)
    val firstDraw = portsOf(invocation).random.nextLong_!()
    val ports = portsOf(invocation)
    assertEquals(ports.clock.now_!(), invocationClock.now_!())
    assertEquals(ports.random.nextLong_!(), firstDraw)
    assertEquals(ports.pager.page_!("ana"), Right("paged:ana"))
    val secondCalls = invocation.settle(settledAt).flatMap(_.calls).filter(_.evaluation.number == 2)
    assertEquals(
      secondCalls.map(entry => entry.call.port -> entry.call.method),
      List("clock" -> "now_!", "random" -> "nextLong_!", "pager" -> "page_!")
    )
    assertEquals(
      secondCalls.take(2).map(_.outcome),
      List(
        Right(io.circe.Encoder[Instant].apply(invocationClock.now_!())),
        Right(Json.fromString("<redacted:random>"))
      )
    )

  test("each evaluation's k-th draw of a kind returns the same value"):
    val invocation = invocationOf(RandomRegistry())
    val first = portsOf(invocation).random
    val firstLong = first.nextLong_!()
    val firstUuid = first.nextUuid_!()
    val second = portsOf(invocation).random
    assertEquals(second.nextUuid_!(), firstUuid)
    assertNotEquals(second.nextUuid_!(), firstUuid)
    assertEquals(second.nextLong_!(), firstLong)

  test("byte draws repeat per size"):
    val invocation = invocationOf(RandomRegistry())
    val first = portsOf(invocation).random
    val four = first.nextBytes_!(4).toList
    val eight = first.nextBytes_!(8).toList
    val second = portsOf(invocation).random
    assertEquals(second.nextBytes_!(8).toList, eight)
    assertEquals(second.nextBytes_!(4).toList, four)

  test("the registry's Random decides every value, drawn once on first use"):
    val seeded = new java.util.Random(42L)
    val invocation = invocationOf(RandomRegistry())
    val firstDraw = seeded.nextLong()
    assertEquals(portsOf(invocation).random.nextLong_!(), firstDraw)
    val second = portsOf(invocation).random
    assertEquals(second.nextLong_!(), firstDraw)
    assertEquals(second.nextLong_!(), seeded.nextLong())

  test("drawn bytes are copies, so a caller's mutation never changes a replay"):
    val invocation = invocationOf(RandomRegistry())
    val drawn = portsOf(invocation).random.nextBytes_!(4)
    val original = drawn.clone()
    drawn(0) = (drawn(0) + 1).toByte
    assertEquals(portsOf(invocation).random.nextBytes_!(4).toList, original.toList)

  test("concurrent draws in one evaluation each get a value the next evaluation replays"):
    val invocation = invocationOf(RandomRegistry())
    val random = portsOf(invocation).random
    val threads = 8
    val drawsPerThread = 500
    val pool = Executors.newFixedThreadPool(threads)
    val concurrent =
      try
        val draws: Callable[List[Long]] = () => List.fill(drawsPerThread)(random.nextLong_!())
        pool.invokeAll(List.fill(threads)(draws).asJava).asScala.toList.flatMap(_.get())
      finally
        pool.shutdown()
        val _ = pool.awaitTermination(10, TimeUnit.SECONDS)
    val replay = portsOf(invocation).random
    val replayed = List.fill(threads * drawsPerThread)(replay.nextLong_!())
    assertEquals(concurrent.sorted, replayed.sorted)

  test("a draw that threw throws again at its position, and a caught retry draws afresh"):
    val source = FailingOnceRandom()
    val invocation = invocationOf(RandomRegistry(random = source))
    def drawAfterFailure(random: Random): Long =
      val failure = intercept[IllegalStateException](random.nextLong_!())
      assertEquals(failure.getMessage, "entropy unavailable")
      random.nextLong_!()
    val first = drawAfterFailure(portsOf(invocation).random)
    assertEquals(drawAfterFailure(portsOf(invocation).random), first)
    assertEquals(source.calls.get, 2)

  test("a registry without Clock or Random ports is unchanged"):
    val registry = ClocklessRegistry()
    val invocation = CommandInvocation.of(
      CommandName("Cmd"),
      CommandPortRegistry(registry)(using
        CommandPortRegistry
          .Derivation(EffectRewire.noop, PortSubstitution.derived[ClocklessRegistry])
      ),
      invocationClock
    )
    assert(invocation.startEvaluation()._2.pager eq registry.pager)

  test("the committing evaluation takes its command's outcome and every other is superseded"):
    val invocation = invocationOf(RandomRegistry(), EffectRewire.derived)
    val first = portsOf(invocation)
    val (committing, second) = invocation.startEvaluation()
    val _ = first.pager.page_!("ana")
    val _ = second.pager.page_!("ana")
    val _ = second.pager.page_!("bia")
    invocation.recordCommit(committing, commitOf(invoked))
    val settled = invocation.settle(settledAt)
    assertEquals(
      outcomesOf(settled),
      List(
        EffectTraceOutcome.Superseded(1) -> settledAt,
        EffectTraceOutcome.Invoked(EventId("evt-1"), TxnId("txn-1")) -> committedAt
      )
    )
    assertEquals(
      settled.map(_.calls.map(entry => entry.evaluation.number -> entry.call.argsJson)),
      List(
        List(1 -> Json.obj("who" -> Json.fromString("ana"))),
        List("ana", "bia").map(who => 2 -> Json.obj("who" -> Json.fromString(who)))
      )
    )

  test("a rejected command settles its evaluation as rejected"):
    val invocation = invocationOf(RandomRegistry(), EffectRewire.derived)
    val (evaluation, ports) = invocation.startEvaluation()
    val _ = ports.pager.page_!("ana")
    invocation.recordCommit(evaluation, commitOf(rejected))
    assertEquals(
      outcomesOf(invocation.settle(settledAt)),
      List(EffectTraceOutcome.Rejected(EventId("evt-1"), TxnId("txn-1")) -> committedAt)
    )

  test("a request another invocation committed supersedes every evaluation"):
    val invocation = invocationOf(RandomRegistry(), EffectRewire.derived)
    for name <- List("ana", "bia") do
      val _ = portsOf(invocation).pager.page_!(name)
    invocation.recordCommitByAnotherInvocation()
    assertEquals(
      outcomesOf(invocation.settle(settledAt)),
      List(1, 2).map(number => EffectTraceOutcome.Superseded(number) -> settledAt)
    )

  test("without a commit every evaluation with calls is aborted"):
    val invocation = invocationOf(RandomRegistry(), EffectRewire.derived)
    val _ = portsOf(invocation).pager.page_!("ana")
    val _ = portsOf(invocation)
    val _ = portsOf(invocation).pager.page_!("bia")
    assertEquals(
      outcomesOf(invocation.settle(settledAt)),
      List(1, 3).map(number => EffectTraceOutcome.Aborted(number) -> settledAt)
    )
