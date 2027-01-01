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

import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.{CountDownLatch, TimeUnit}

class ComputeThreadWakeSpec extends munit.FunSuite:
  /** Parks idle threads. After `holdWakers`, whoever wakes one goes on only once `hasRun` opens. */
  private final class HoldingWakers(hasRun: CountDownLatch) extends PollingSystem:
    type Api = AnyRef
    type Poller = AnyRef

    private val holdsWakers = AtomicBoolean()
    private val heldWaker = CountDownLatch(1)
    @volatile private var didRunMeanwhile = false

    def holdWakers(): Unit = holdsWakers.set(true)

    def ranWhileWakerWasHeld(): Boolean =
      assert(heldWaker.await(20, TimeUnit.SECONDS), "nobody woke a compute thread")
      didRunMeanwhile

    def interrupt(targetThread: Thread, targetPoller: AnyRef): Unit =
      SleepSystem.interrupt(targetThread, targetPoller)
      if holdsWakers.compareAndSet(true, false) then
        didRunMeanwhile = hasRun.await(5, TimeUnit.SECONDS)
        heldWaker.countDown()

    // The runtime calls `interrupt` only for threads that poll.
    def needsPoll(poller: AnyRef): Boolean = true
    def poll(poller: AnyRef, nanos: Long): PollResult = SleepSystem.poll(poller, nanos)
    def processReadyEvents(poller: AnyRef): Boolean = SleepSystem.processReadyEvents(poller)
    def makeApi(context: PollingContext[AnyRef]): AnyRef = SleepSystem.makeApi(context)
    def makePoller(): AnyRef = SleepSystem.makePoller()
    def closePoller(poller: AnyRef): Unit = SleepSystem.closePoller(poller)
    def metrics(poller: AnyRef): PollerMetrics = SleepSystem.metrics(poller)
    def close(): Unit = SleepSystem.close()

  private def withRuntime[A](pollingSystem: PollingSystem)(use: IORuntime => A): A =
    val runtime = IORuntimeBuilder().setPollingSystem(pollingSystem).build()
    try use(runtime)
    finally runtime.shutdown()

  test("a woken compute thread runs its fiber without waiting for the thread that woke it"):
    val hasRun = CountDownLatch(1)
    val pollingSystem = HoldingWakers(hasRun)
    withRuntime(pollingSystem): runtime =>
      // Every thread parks first, or one that is still up takes the fiber.
      Thread.sleep(500)
      pollingSystem.holdWakers()
      IO(hasRun.countDown()).unsafeRunAndForget()(using runtime)
      assert(pollingSystem.ranWhileWakerWasHeld())
