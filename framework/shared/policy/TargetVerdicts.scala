package marcel.policy

import marcel.core.Ref

import java.util.IdentityHashMap
import scala.collection.mutable

/** The verdicts of `viaRef` targets in one pass over one state. Not thread-safe. */
private[marcel] final class TargetVerdicts:
  import TargetVerdicts.*

  // Mutable, as each row checked in a pass may add a verdict.
  private val verdictsOf =
    IdentityHashMap[ReadPredicate.ViaRef[?, ?, ?, ?], mutable.Map[Ref, Boolean]]()

  def of(rule: ReadPredicate.ViaRef[?, ?, ?, ?], target: Ref)(
      evaluate: => Boolean
  ): Boolean =
    val verdicts = verdictsOf.computeIfAbsent(rule, _ => mutable.HashMap.empty)
    verdicts.getOrElse(
      target, {
        val verdict = evaluate
        if verdicts.sizeIs < MaxHeld then verdicts.update(target, verdict)
        verdict
      }
    )

private[marcel] object TargetVerdicts:
  /** Per rule; bounds the memory of one pass. */
  val MaxHeld = 10_000
