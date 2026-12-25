package marcel.test

import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

/** Pins agent-facing effect guidance that is not expressible through Scala types alone. */
class SkeletonEffectGuidanceContractSpec extends FunSuite:

  private val repoRoot: Path =
    val cwd = Paths.get("").toAbsolutePath
    if Files.exists(cwd.resolve("framework/.skeleton/.agents/skills/tracked-effect/SKILL.md")) then
      cwd
    else fail(s"could not resolve repo root from cwd=$cwd")

  private def skill(name: String): String =
    Files.readString(
      repoRoot.resolve(s"framework/.skeleton/.agents/skills/$name/SKILL.md"),
      StandardCharsets.UTF_8
    )

  private def section(text: String, start: String, end: String): String =
    val from = text.indexOf(start)
    val until = text.indexOf(end, from + start.length)
    assert(from >= 0, s"missing section start: $start")
    assert(until > from, s"missing section end after $start: $end")
    text.substring(from, until)

  test("awaited effect guidance pins all six response statuses"):
    val awaited = section(
      skill("tracked-effect"),
      "## `.awaited(timeout)`",
      "## When to use this skill vs `external-effect`"
    )
    val documented =
      "\"(sent|skipped|failed|needsManualReconciliation|localCompletionFailed|pending)\"".r
        .findAllMatchIn(awaited)
        .map(_.group(1))
        .toSet
    assertEquals(
      documented,
      Set(
        "sent",
        "skipped",
        "failed",
        "needsManualReconciliation",
        "localCompletionFailed",
        "pending"
      )
    )

  test("tracked-effect guidance distinguishes broad repair markers from awaited success"):
    val text = skill("tracked-effect")
    assert(text.contains("`.localCompletionFailures`"))
    assert(text.contains("`Sent`, `Failed`, or `NeedsManualReconciliation` status"))
    assert(text.contains("`localCompletionFailed` is only the awaited-response rendering"))
    assert(text.contains("never re-fire the provider"))

  test("canonical email guidance declares Resend mode and both required hooks"):
    val text = skill("email-sender")
    val metadataSnippet = section(
      text,
      "// 1. shared/effects/OrderConfirmationEmailRequested.scala",
      "// 2. jvm/Handlers.scala"
    )
    assert(
      metadataSnippet.contains(
        """given EffectRequestedMeta[OrderConfirmationEmailRequested] =
          |  EffectRequested.materialized[OrderConfirmationEmailRequested, PreparedOrderConfirmationEmail](
          |    EffectDeliveryMode.ProviderIdempotent
          |  )""".stripMargin
      )
    )
    assert(text.contains("def onTerminalFailure("))
    assert(text.contains("req: OrderConfirmationEmailRequested,"))
    assert(text.contains("failure: TerminalFailure"))
    assert(text.contains("def onNeedsManualReconciliation("))
    assert(text.contains("required: ReconciliationRequired"))
