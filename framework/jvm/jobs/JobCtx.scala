package marcel.jobs

import java.time.Instant

import marcel.async.*
import marcel.core.*

final case class JobCtx(
    trackedJobId: RefTo[TrackedJob],
    attemptNumber: Int,
    startedAt: Instant,
    principal: JobPrincipal,
    /** Retry-stable key: the same on every attempt, boot recovery and admin retry of this job. Pass
      * it to destinations that honor idempotency keys.
      */
    idempotencyKey: String
)
