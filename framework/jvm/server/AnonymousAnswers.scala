package marcel.server

import io.circe.Json
import marcel.handlers.{AdmittedLiveQuery, LiveQueryAdmission, LiveQueryFault}
import marcel.read.LiveQueryKey
import marcel.runtime.{ObservedEntities, PublishedState, TrackingDb}

import java.util.concurrent.Future.State
import java.util.concurrent.atomic.AtomicReference
import java.util.concurrent.{ExecutionException, FutureTask}
import scala.collection.immutable.ListMap

/** Answers live queries from `state` for an anonymous visitor. Each call decides access again, as a
  * rule may read the clock; what a query computed is held for the same arguments and proof. Calls
  * that need the same result at once share its run. A failed run is not held.
  */
private[marcel] final class AnonymousAnswers private (
    state: PublishedState,
    admit: LiveQueryAdmission,
    heldRuns: ListMap[AnonymousAnswers.RunKey, FutureTask[AnonymousAnswers.Answer]]
):
  import AnonymousAnswers.*

  private val runs = AtomicReference(heldRuns)

  /** `None` when the query refuses an anonymous visitor; throws when it fails. */
  def resultOf(key: LiveQueryKey): Option[Json] =
    admit(key, None, state.db) match
      case Right(admitted) => Some(sharedResult(RunKey(key, admitted.proof), admitted))
      case Left(LiveQueryFault.AccessDenied) => None
      case Left(fault) => throw failure(key, fault)

  /** The answers at `next`, with the held results whose entities are the same there. */
  def movedTo(next: PublishedState): AnonymousAnswers =
    if next eq state then this
    else new AnonymousAnswers(next, admit, runs.get.filter((_, run) => holdsAt(next, run)))

  private def sharedResult(runKey: RunKey, admitted: AdmittedLiveQuery): Json =
    val newRun = FutureTask(() => answer(runKey, admitted))
    val run = runs.updateAndGet(current =>
      (current - runKey).updated(runKey, current.getOrElse(runKey, newRun)).takeRight(MaxHeld)
    )(runKey)
    run.run()
    try run.get().result
    catch
      case failed: ExecutionException =>
        val _ = runs.updateAndGet(_.filterNot((_, held) => held eq run))
        throw failed.getCause

  private def answer(runKey: RunKey, admitted: AdmittedLiveQuery): Answer =
    val tracking = TrackingDb(state.db)
    val result =
      admitted.resultFrom(tracking.db).fold(fault => throw failure(runKey.query, fault), identity)
    if result.noSpaces.length > MaxHeldLength then
      val _ = runs.updateAndGet(_ - runKey)
    Answer(result, tracking.observed)

private[marcel] object AnonymousAnswers:
  private[marcel] val MaxHeld = 100

  /** In characters of JSON text, per result. A longer one runs again for each page. */
  private[marcel] val MaxHeldLength = 100_000

  private final case class RunKey(query: LiveQueryKey, proof: Any)

  private final case class Answer(result: Json, reads: ObservedEntities)

  def at(state: PublishedState, admit: LiveQueryAdmission): AnonymousAnswers =
    new AnonymousAnswers(state, admit, ListMap.empty)

  // What an unfinished run will have read is not known yet.
  private def holdsAt(state: PublishedState, run: FutureTask[Answer]): Boolean =
    run.state == State.SUCCESS &&
      !run.resultNow().reads.isStaleAgainst(state.rows)

  private def failure(key: LiveQueryKey, fault: LiveQueryFault): Exception = fault match
    case LiveQueryFault.HandlerError(cause) =>
      val failed =
        IllegalStateException(s"live query ${key.name.value} failed: $cause", cause)
      failed.setStackTrace(cause.getStackTrace)
      failed
    case _ => IllegalStateException(s"live query ${key.name.value} did not run: $fault")
