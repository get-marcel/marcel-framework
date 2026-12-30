package marcel.runtime

import scala.concurrent.duration.*

/** Times on which the machine that gives the app away and the next one agree. */
private[marcel] object HandoffTiming:
  val LeaseLookEvery: FiniteDuration = 1.second

  /** The next machine needs a moment to see that the lease is free. */
  val MaxFreeLooks = 5

  val MaxProcessEnd: FiniteDuration = 5.seconds

  private val HostRestart = 10.seconds

  /** A next machine that starts again leaves the lease to the one before it. */
  val LeaveToPreviousFor: FiniteDuration =
    LeaseLookEvery * MaxFreeLooks + MaxProcessEnd + HostRestart
