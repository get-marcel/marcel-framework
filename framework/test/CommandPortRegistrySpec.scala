package marcel.effects

import marcel.core.CommandName
import marcel.effects.TestOnlyEffectCapabilities.given

import java.time.Instant

class CommandPortRegistrySpec extends munit.FunSuite:

  private val invocationClock = FrozenClock.at(Instant.parse("2026-03-01T15:30:00Z"))
  private val settledAt = Instant.parse("2026-03-01T15:31:00Z")

  private def tracedCalls(commandPorts: CommandPortRegistry[SampleRegistry]): List[String] =
    val invocation = CommandInvocation.of(CommandName("Cmd"), commandPorts, invocationClock)
    val ports = invocation.startEvaluation()._2
    assertEquals(ports.clock.now_!(), invocationClock.now_!())
    assertEquals(ports.pager.page_!("ana"), Right("paged:ana"))
    invocation
      .settle(settledAt)
      .flatMap(_.calls)
      .map(entry => s"${entry.call.port}.${entry.call.method}")

  test("map swaps port values and keeps the registry type's tracing and clock"):
    val clock = FrozenClock.at(Instant.parse("2026-02-01T00:00:00Z"))
    val pager = new FakePager
    val commandPorts =
      CommandPortRegistry(SampleRegistry()).map(_.copy(clock = clock, pager = pager))
    assert(commandPorts.ports.pager eq pager)
    assert(commandPorts.transactionClock eq clock)
    assertEquals(tracedCalls(commandPorts), List("clock.now_!", "pager.page_!"))

  test("a registry with no Clock port dates transactions with the system clock"):
    assertEquals(CommandPortRegistry(ClocklessRegistry()).transactionClock, SystemClock)
    assertEquals(CommandPortRegistry(()).transactionClock, SystemClock)

  test("faked ports keep the registry type's tracing"):
    val pager = new FakePager
    val fakes = Map(
      classOf[Clock].getName -> SystemClock,
      classOf[Pager].getName -> pager,
      classOf[Ledger].getName -> new FakeLedger
    )
    CommandPortRegistry(SampleRegistry()).substitute(fakes) match
      case Right(commandPorts) =>
        assert(commandPorts.ports.pager eq pager)
        assertEquals(tracedCalls(commandPorts), List("clock.now_!", "pager.page_!"))
      case Left(missing) => fail(s"unexpected missing fakes: $missing")
