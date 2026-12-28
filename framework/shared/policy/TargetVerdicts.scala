package marcel.policy

import marcel.core.Ref

import java.util.IdentityHashMap
import scala.collection.mutable

/** What `viaRef` rules said of the rows they point at, for one thread that checks many rows of one
  * state. Rows that share a target then read it once.
  */
final class TargetVerdicts private[marcel] ():
  import TargetVerdicts.*

  private val verdictsOf =
    IdentityHashMap[ReadPredicate.ViaRef[?, ?, ?, ?], mutable.Map[Ref, Boolean]]()

  private[marcel] def of(rule: ReadPredicate.ViaRef[?, ?, ?, ?], target: Ref)(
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
  /** Per rule. Later targets are evaluated for each row. */
  private[marcel] val MaxHeld = 10_000
