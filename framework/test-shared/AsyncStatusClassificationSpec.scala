package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.effects.{EffectStatus, ManualParkReason, ParkCause}
import marcel.jobs.JobStatus
import munit.FunSuite

class AsyncStatusClassificationSpec extends FunSuite:

  private val at = Instant.ofEpochMilli(1_000)

  private val effectStatuses: List[EffectStatus] = List(
    EffectStatus.Queued,
    EffectStatus.Attempting,
    EffectStatus.Retrying(at),
    EffectStatus.Sent(at),
    EffectStatus.Failed("boom", at, Some(Json.obj("code" -> Json.fromString("declined")))),
    EffectStatus.Skipped("not needed", at),
    EffectStatus.NeedsManualReconciliation(
      ManualParkReason.Unconsultable(ParkCause.NoAnswer),
      "unknown",
      at
    )
  )

  private val jobStatuses: List[JobStatus] = List(
    JobStatus.Queued,
    JobStatus.Attempting(Some("worker-1"), Some(at)),
    JobStatus.Retrying(at),
    JobStatus.Succeeded(at),
    JobStatus.Failed("boom", at),
    JobStatus.Skipped("not needed", at),
    JobStatus.Cancelled("operator", at)
  )

  private def effectAnswers[A](question: EffectStatus => A): List[(String, A)] =
    effectStatuses.map(status => status.productPrefix -> question(status))

  private def jobAnswers(question: JobStatus => Boolean): List[(String, Boolean)] =
    jobStatuses.map(status => status.productPrefix -> question(status))

  private def effectsWhere(answers: (String, Boolean)*): List[(String, Boolean)] =
    val trueFor = answers.toMap
    effectStatuses.map(status =>
      status.productPrefix -> trueFor.getOrElse(status.productPrefix, false)
    )

  private def jobsWhere(answers: (String, Boolean)*): List[(String, Boolean)] =
    val trueFor = answers.toMap
    jobStatuses.map(status =>
      status.productPrefix -> trueFor.getOrElse(status.productPrefix, false)
    )

  test("EffectStatus.isTerminal: every status that stops automatic dispatch"):
    assertEquals(
      effectAnswers(_.isTerminal),
      List(
        "Queued" -> false,
        "Attempting" -> false,
        "Retrying" -> false,
        "Sent" -> true,
        "Failed" -> true,
        "Skipped" -> true,
        "NeedsManualReconciliation" -> true
      )
    )

  test("EffectStatus.isAwaitingDispatch: Queued and Retrying only"):
    assertEquals(
      effectAnswers(_.isAwaitingDispatch),
      effectsWhere("Queued" -> true, "Retrying" -> true)
    )

  test("EffectStatus.isAttempting: Attempting only"):
    assertEquals(effectAnswers(_.isAttempting), effectsWhere("Attempting" -> true))

  test("EffectStatus.isSent: Sent only"):
    assertEquals(effectAnswers(_.isSent), effectsWhere("Sent" -> true))

  test("EffectStatus.isFailed: Failed only"):
    assertEquals(effectAnswers(_.isFailed), effectsWhere("Failed" -> true))

  test("EffectStatus.isParkedForReconciliation: NeedsManualReconciliation only"):
    assertEquals(
      effectAnswers(_.isParkedForReconciliation),
      effectsWhere("NeedsManualReconciliation" -> true)
    )

  test("EffectStatus.canRejectLocalCompletion: settled provider outcomes except Skipped"):
    assertEquals(
      effectAnswers(_.canRejectLocalCompletion),
      List(
        "Queued" -> false,
        "Attempting" -> false,
        "Retrying" -> false,
        "Sent" -> true,
        "Failed" -> true,
        "Skipped" -> false,
        "NeedsManualReconciliation" -> true
      )
    )

  test("EffectStatus.failureKnownError: the encoded error of Failed only"):
    assertEquals(
      effectAnswers(_.failureKnownError),
      List(
        "Queued" -> None,
        "Attempting" -> None,
        "Retrying" -> None,
        "Sent" -> None,
        "Failed" -> Some(Json.obj("code" -> Json.fromString("declined"))),
        "Skipped" -> None,
        "NeedsManualReconciliation" -> None
      )
    )

  test("JobStatus.isTerminal: every status that stops automatic execution"):
    assertEquals(
      jobAnswers(_.isTerminal),
      List(
        "Queued" -> false,
        "Attempting" -> false,
        "Retrying" -> false,
        "Succeeded" -> true,
        "Failed" -> true,
        "Skipped" -> true,
        "Cancelled" -> true
      )
    )

  test("JobStatus single-status questions answer for their own status only"):
    assertEquals(jobAnswers(_.isAttempting), jobsWhere("Attempting" -> true))
    assertEquals(jobAnswers(_.isSucceeded), jobsWhere("Succeeded" -> true))
    assertEquals(jobAnswers(_.isFailed), jobsWhere("Failed" -> true))
    assertEquals(jobAnswers(_.isCancelled), jobsWhere("Cancelled" -> true))

  test("JobStatus.canAdminRetry: Failed and Cancelled only"):
    assertEquals(
      jobAnswers(_.canAdminRetry),
      jobsWhere("Failed" -> true, "Cancelled" -> true)
    )
