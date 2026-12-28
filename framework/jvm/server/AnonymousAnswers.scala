package marcel.server

import io.circe.Json
import marcel.handlers.{LiveQueryEvaluator, LiveQueryFault}
import marcel.read.LiveQueryKey
import marcel.runtime.{ObservedEntities, PublishedState, TrackingDb}

import java.util.concurrent.Future.State
import java.util.concurrent.{ExecutionException, FutureTask}
import scala.collection.mutable

/** Live-query results for an anonymous visitor, kept while no commit changes an entity they read.
  * The `capacity` most recently used are kept. Pages that ask for one at once share its run.
  */
private[marcel] final class AnonymousAnswers(capacity: Int, liveQueries: LiveQueryEvaluator):
  import AnonymousAnswers.*

  private var latest = Option.empty[PublishedState]
  private val runs = mutable.LinkedHashMap.empty[LiveQueryKey, FutureTask[Answer]]

  /** `None` when the query refuses an anonymous visitor; throws when it fails. */
  def resultAt(state: PublishedState)(key: LiveQueryKey): Option[Json] =
    val run = runAt(state, key)
    // Only the first caller's thread runs it, and the others wait for that run.
    run.run()
    answerOf(run).result match
      case Right(result) => Some(result)
      case Left(LiveQueryFault.AccessDenied) => None
      case Left(LiveQueryFault.HandlerError(cause)) => throw cause
      case Left(fault @ (LiveQueryFault.UnknownQuery | LiveQueryFault.UndecodableArguments)) =>
        throw IllegalStateException(s"live query ${key.name.value} did not run: $fault")

  private def runAt(state: PublishedState, key: LiveQueryKey): FutureTask[Answer] =
    synchronized {
      if !latest.exists(_ eq state) then
        val _ = runs.filterInPlace((_, run) => holdsAt(state, run))
        latest = Some(state)
      val run = runs.remove(key).getOrElse(FutureTask(() => answerAt(state, key)))
      runs.update(key, run)
      if runs.size > capacity then
        val _ = runs.remove(runs.head._1)
      run
    }

  private def answerOf(run: FutureTask[Answer]): Answer =
    try run.get()
    catch case failed: ExecutionException => throw failed.getCause

  private def answerAt(state: PublishedState, key: LiveQueryKey): Answer =
    val tracking = TrackingDb(state.db)
    val result = liveQueries(key, None, tracking.db)
    Answer(result, tracking.observed)

private[marcel] object AnonymousAnswers:
  private final case class Answer(result: Either[LiveQueryFault, Json], reads: ObservedEntities)

  // What an unfinished run will have read is not known yet.
  private def holdsAt(state: PublishedState, run: FutureTask[Answer]): Boolean =
    run.state == State.SUCCESS &&
      !run.resultNow().reads.isStaleAgainst(state.rows)
