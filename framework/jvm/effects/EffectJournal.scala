package marcel.effects

import io.circe.Json
import marcel.core.{AppCodeFailure, CommandName}

/** One `_!` call of an invocation. `seq` is its position in the evaluation that made it. */
final case class JournalEntry(
    evaluation: JournalEvaluation,
    seq: Int,
    call: PortCall,
    outcome: Either[Throwable, Json],
    durationMs: Long
):
  def outcomeLabel: String = if outcome.isRight then "ok" else "threw"

  /** The call's trace arguments, capped like its result. */
  def argsJson: Json = EffectJournal.capped(call.argsJson)

/** One evaluation of an invocation's handler, numbered from 1. */
final class JournalEvaluation private[effects] (val number: Int, journal: EffectJournal):

  /** Runs `liveCall` and records it in the invocation's [[EffectJournal]]. */
  def call[R](portCall: PortCall)(liveCall: => R)(encodeResult: R => Json): R =
    journal.call(this, portCall)(liveCall)(encodeResult)

  override def toString: String = s"JournalEvaluation($number)"

object EffectJournal:
  private[effects] val MaxEncodedLength = 16 * 1024
  private[effects] val PreviewLength = 2000

  private[effects] def capped(json: Json): Json =
    val rendered = json.noSpaces
    if rendered.length <= MaxEncodedLength then json
    else
      Json.obj(
        "_truncated" -> Json.True,
        "preview" -> Json.fromString(rendered.take(PreviewLength))
      )

/** The `_!` calls of one command or webhook invocation, across every evaluation of its handler.
  * Every evaluation runs every call live.
  */
final class EffectJournal(commandName: CommandName, log: String => Unit = _ => ()):
  // Mutable: handler threads append, the runtime reads; never lock a live call.
  private var calls = Vector.empty[JournalEntry]
  private var evaluationCount = 0

  def startEvaluation(): JournalEvaluation = synchronized {
    evaluationCount += 1
    new JournalEvaluation(evaluationCount, this)
  }

  private[effects] def call[R](evaluation: JournalEvaluation, portCall: PortCall)(
      liveCall: => R
  )(encodeResult: R => Json): R =
    val startedAt = System.nanoTime()
    val result = AppCodeFailure.caught(liveCall)
    val durationMs = (System.nanoTime() - startedAt) / 1_000_000
    val outcome = result.map(value =>
      AppCodeFailure
        .caught(EffectJournal.capped(encodeResult(value)))
        .getOrElse(Json.fromString("<result-encoding-failed>"))
    )
    val entry = synchronized {
      val entry = JournalEntry(
        evaluation = evaluation,
        seq = calls.count(_.evaluation eq evaluation),
        call = portCall,
        outcome = outcome,
        durationMs = durationMs
      )
      calls = calls :+ entry
      entry
    }
    log(
      s"effect.call cmd=${commandName.value} port=${portCall.port} method=${portCall.method} " +
        s"ms=$durationMs outcome=${entry.outcomeLabel}"
    )
    result.fold(throw _, identity)

  /** Every recorded call, in the order the calls returned. */
  def entries: List[JournalEntry] = synchronized(calls.toList)
