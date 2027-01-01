package marcel.test

import cats.effect.IO
import cats.effect.unsafe.metrics.PollerMetrics
import cats.effect.unsafe.{
  IORuntime,
  IORuntimeBuilder,
  PollResult,
  PollingContext,
  PollingSystem,
  SleepSystem
}

import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}
import java.util.concurrent.{CountDownLatch, TimeUnit}

class ComputeThreadWakeSpec extends munit.FunSuite:
  private final class WakerHoldingSystem(fiberRan: CountDownLatch) extends PollingSystem:
    type Api = AnyRef
    type Poller = AnyRef

    private val runningThreads = AtomicInteger()
    private val shouldHoldNextWaker = AtomicBoolean()
    @volatile var didRunWhileWakerWasHeld = false

    def awaitEveryThreadParked(): Unit =
      val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(20)
      while runningThreads.get() > 0 do
        assert(System.nanoTime() < deadline, "a compute thread never parked")
        Thread.sleep(1)

    def holdNextWaker(): Unit = shouldHoldNextWaker.set(true)

    def interrupt(targetThread: Thread, targetPoller: AnyRef): Unit =
      SleepSystem.interrupt(targetThread, targetPoller)
      if shouldHoldNextWaker.compareAndSet(true, false) then
        didRunWhileWakerWasHeld = fiberRan.await(5, TimeUnit.SECONDS)

    // The runtime calls `interrupt` only for threads that poll.
    def needsPoll(poller: AnyRef): Boolean = true
    def poll(poller: AnyRef, nanos: Long): PollResult =
      val isParking = nanos != 0
      if isParking then runningThreads.decrementAndGet(): Unit
      try SleepSystem.poll(poller, nanos)
      finally if isParking then runningThreads.incrementAndGet(): Unit
    def processReadyEvents(poller: AnyRef): Boolean = SleepSystem.processReadyEvents(poller)
    def makeApi(context: PollingContext[AnyRef]): AnyRef = SleepSystem.makeApi(context)
    def makePoller(): AnyRef =
      runningThreads.incrementAndGet()
      SleepSystem.makePoller()
    def closePoller(poller: AnyRef): Unit = SleepSystem.closePoller(poller)
    def metrics(poller: AnyRef): PollerMetrics = SleepSystem.metrics(poller)
    def close(): Unit = SleepSystem.close()

  private def withRuntime[A](pollingSystem: PollingSystem)(use: IORuntime => A): A =
    val runtime = IORuntimeBuilder().setPollingSystem(pollingSystem).build()
    try use(runtime)
    finally runtime.shutdown()

  test("a woken compute thread runs its fiber without waiting for the thread that woke it"):
    val fiberRan = CountDownLatch(1)
    val pollingSystem = WakerHoldingSystem(fiberRan)
    withRuntime(pollingSystem): runtime =>
      // A thread that is still up would take the fiber without a wake.
      pollingSystem.awaitEveryThreadParked()
      pollingSystem.holdNextWaker()
      IO(fiberRan.countDown()).unsafeRunAndForget()(using runtime)
      assert(pollingSystem.didRunWhileWakerWasHeld)
