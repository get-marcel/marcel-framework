package marcel.jobs

import java.time.Instant

import cats.effect.IO
import marcel.async.*
import marcel.core.*
import marcel.read.*
import marcel.runtime.*

/** Framework appends decided under the writer lock; `afterCommit` runs for each commit before the
  * append returns.
  */
private[marcel] final class InternalAppend(
    runtime: Runtime[IO, ?, ?, ?],
    now: IO[Instant],
    afterCommit: Commit => IO[Unit]
):

  /** `prepare` runs under the writer lock with the storable clock and must not append. */
  def when[A, B](
      prepare: (TypedDb[Any], Instant) => IO[Either[A, (List[EventDraft], B)]],
      causation: Option[CausationId],
      principal: JobPrincipal,
      builders: List[EventEnvelope => Event] = Nil
  ): IO[Either[A, PreparedAppend[B]]] =
    runtime
      .appendInternalBatchWhen(
        prepare = db =>
          now.flatMap(at =>
            prepare(db, at)
              .map(_.map((drafts, prepared) => InternalBatch(builders, drafts, prepared)))
          ),
        principal = principal,
        causation = causation
      )
      .flatTap {
        case Right(PreparedAppend(_, Right(commit))) => afterCommit(commit)
        case _ => IO.unit
      }

  /** Appends `drafts` only while `condition` holds; false when it did not. Raises the writer's
    * `CommandRejectedError` when it rejects the drafts.
    */
  def lifecycleWhen(
      condition: (RawDb, Instant) => IO[Boolean],
      drafts: List[EventDraft],
      causation: Option[CausationId],
      principal: JobPrincipal,
      builders: List[EventEnvelope => Event] = Nil
  ): IO[Boolean] =
    when[Unit, Unit](
      (db, at) => condition(db.rawDb, at).map(holds => Either.cond(holds, drafts -> (), ())),
      causation,
      principal,
      builders
    ).flatMap {
      case Left(_) => IO.pure(false)
      case Right(PreparedAppend(_, outcome)) => IO.fromEither(outcome).as(true)
    }
