package marcel.runtime

import cats.effect.IO

import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.Semaphore
import java.util.concurrent.atomic.AtomicInteger
import scala.annotation.tailrec

/** Per-key mutual exclusion for commands declaring a `serializationKey` (see `CommandSpec`).
  *
  * One fair `java.util.concurrent.Semaphore` per live key in a `ConcurrentHashMap`, with refcounted
  * cleanup so abandoned keys don't accumulate (every cart that ever existed would otherwise leak an
  * entry). The blocking `acquire` runs inside `IO.blocking` — the runtime's blocking pool is
  * virtual threads, so parking a waiter is cheap and pins nothing.
  *
  * Deadlock-free by construction: the runtime derives ONE key per command from its args and
  * acquires it up front, before the first state snapshot — there is no nesting and no mid-handler
  * acquisition, so no lock-order cycles can exist. Fairness gives same-key commands strict FIFO
  * (among already-parked waiters); different keys and key-less commands never touch the same
  * semaphore and stay fully parallel.
  */
final class KeyedLocks:

  /** Refcount counts REGISTERED INTEREST (holders + waiters + arrivals about to park), not lock
    * ownership. `refs == 0` means retired: the holder is being removed from the map and must not be
    * retained — racers re-loop and install a fresh one.
    */
  private final class Holder:
    val sem = new Semaphore(1, true) // fair => FIFO among parked waiters
    val refs = new AtomicInteger(1) // creator's reference

    @tailrec
    def tryRetain(): Boolean =
      val current = refs.get()
      if current <= 0 then false
      else if refs.compareAndSet(current, current + 1) then true
      else tryRetain()

  private val locks = new ConcurrentHashMap[String, Holder]()

  // Not @tailrec: the retry loops through `retainAfterRetired` (mutual recursion). Depth is
  // bounded by retire races in flight — effectively one or two frames.
  private def retain(key: String): Holder =
    locks.get(key) match
      case null =>
        val fresh = new Holder
        locks.putIfAbsent(key, fresh) match
          case null => fresh
          case raced => if raced.tryRetain() then raced else retainAfterRetired(key, raced)
      case existing =>
        if existing.tryRetain() then existing else retainAfterRetired(key, existing)

  /** A retired holder can briefly linger in the map between its refcount hitting 0 and the `remove`
    * below; help remove it and retry.
    */
  private def retainAfterRetired(key: String, retired: Holder): Holder =
    val _ = locks.remove(key, retired)
    retain(key)

  private def releaseRef(key: String, holder: Holder): Unit =
    if holder.refs.decrementAndGet() == 0 then
      val _ = locks.remove(key, holder)

  /** Run `fa` holding the key's permit. `None` is the common case and adds zero overhead. The
    * release is exception- and cancellation-safe (`bracket`): a throwing handler or a cancelled
    * fiber still releases the permit and drops the refcount.
    */
  def withPermit[A](key: Option[String])(fa: IO[A]): IO[A] =
    key match
      case None => fa
      case Some(k) =>
        IO.blocking {
          val holder = retain(k)
          holder.sem.acquire()
          holder
        }.bracket(_ => fa) { holder =>
          IO.delay {
            holder.sem.release()
            releaseRef(k, holder)
          }
        }

  /** Test/observability hook: number of keys currently tracked (holders + waiters). */
  private[marcel] def liveKeyCount: Int = locks.size()
