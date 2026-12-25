package marcel.test

import java.time.Instant

import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.jobs.*
import munit.FunSuite

import scala.concurrent.duration.*

/** `JobRequested.runAfter` — the relative-delay scheduling builder. Unlike its absolute sibling
  * `runAt`, it does NOT emit a job draft: it wraps one in `EventDraft.DelayedEmissionAfter`,
  * because only the runtime may turn "in 10 days" into an absolute instant (a handler reading the
  * clock would break replay determinism). That indirection is exactly what this spec pins.
  */
class JobRequestedDraftSpec extends FunSuite:

  case class Invoice(
      id: RefTo[Invoice],
      createdAt: Instant,
      updatedAt: Instant,
      total: Int
  ) extends Entity[Invoice] derives MarcelCodec, MarcelEntity

  case class ChargeInvoiceJob(invoice: RefTo[Invoice], attempt: Int) extends JobRequested
      derives MarcelCodec

  private given meta: JobRequestedMeta[ChargeInvoiceJob] =
    JobRequested.captured[ChargeInvoiceJob]

  private val job: ChargeInvoiceJob = ChargeInvoiceJob(RefTo[Invoice]("inv-1"), attempt = 1)

  /** The delayed-emission wrapper, or a loud failure naming what came out instead. */
  private def delayedEmission(draft: EventDraft): EventDraft.DelayedEmissionAfter =
    draft match
      case d: EventDraft.DelayedEmissionAfter => d
      case other => fail(s"expected a DelayedEmissionAfter, got $other")

  private def scheduledJob(draft: EventDraft): EventDraft.JobRequested =
    delayedEmission(draft).drafts match
      case (only: EventDraft.JobRequested) :: Nil => only
      case other => fail(s"expected exactly one JobRequested draft, got $other")

  test("runAfter wraps the job in a delayed emission instead of emitting it directly"):
    val draft = JobRequested.runAfter(job, 10.days)
    assertEquals(delayedEmission(draft).drafts.size, 1)
    assertEquals(scheduledJob(draft).jobType, "ChargeInvoiceJob")

  test("runAfter carries the delay in millis, leaving the absolute instant to the runtime"):
    assertEquals(delayedEmission(JobRequested.runAfter(job, 10.days)).delayMs, 864000000L)
    assertEquals(delayedEmission(JobRequested.runAfter(job, 90.seconds)).delayMs, 90000L)

  test("runAfter with a zero delay schedules for immediate emission, not for the epoch"):
    val draft = JobRequested.runAfter(job, Duration.Zero)
    assertEquals(delayedEmission(draft).delayMs, 0L)

  test("runAfter truncates a sub-millisecond delay to zero"):
    assertEquals(delayedEmission(JobRequested.runAfter(job, 500.micros)).delayMs, 0L)

  test("runAfter passes a negative delay through, so an already-due job fires at once"):
    assertEquals(delayedEmission(JobRequested.runAfter(job, (-5).minutes)).delayMs, -300000L)

  test("the wrapped job draft carries runAt = 0: the delay lives on the wrapper alone"):
    assertEquals(scheduledJob(JobRequested.runAfter(job, 10.days)).runAt, Instant.EPOCH)

  test("the wrapped job draft carries the encoded payload"):
    val payload = scheduledJob(JobRequested.runAfter(job, 1.hour)).payload
    assertEquals(payload.hcursor.get[String]("invoice"), Right("inv-1"))
    assertEquals(payload.hcursor.get[Int]("attempt"), Right(1))
    assertEquals(meta.decoder.decodeJson(payload), Right(job))

  test("the wrapped job draft carries the entity context the meta extracts"):
    assertEquals(scheduledJob(JobRequested.runAfter(job, 1.hour)).context, List(Ref("inv-1")))

  test("the wrapped job draft records the declared data mode"):
    assertEquals(
      scheduledJob(JobRequested.runAfter(job, 1.hour)).dataMode,
      PersistedAsyncDataMode.CapturedAtRequest
    )

  test("groupKey and priority default to the unkeyed, normal-priority job"):
    val scheduled = scheduledJob(JobRequested.runAfter(job, 1.hour))
    assertEquals(scheduled.groupKey, "")
    assertEquals(scheduled.priority, 0)

  test("groupKey and priority ride on the wrapped job, not on the delayed emission itself"):
    // The dedup/serialization key applies when the job is finally emitted; the scheduling job that
    // carries it stays unkeyed. Asserted so a change to that split is a deliberate one.
    val draft = JobRequested.runAfter(job, 1.hour, groupKey = "invoice:inv-1", priority = 5)
    assertEquals(scheduledJob(draft).groupKey, "invoice:inv-1")
    assertEquals(scheduledJob(draft).priority, 5)
    assertEquals(delayedEmission(draft).groupKey, "")
    assertEquals(delayedEmission(draft).priority, 0)

  test("runAfter(d) and runNow produce the same job draft, differing only in the wrapper"):
    val immediate = JobRequested.runNow(job, groupKey = "k", priority = 2)
    assertEquals(immediate, scheduledJob(JobRequested.runAfter(job, 3.days, "k", 2)))

  test("runAfter is pure: two calls with the same arguments are equal"):
    assertEquals(JobRequested.runAfter(job, 3.days), JobRequested.runAfter(job, 3.days))
