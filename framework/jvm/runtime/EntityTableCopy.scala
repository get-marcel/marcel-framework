package marcel.runtime

import marcel.core.*
import marcel.read.CommittedState
import marcel.runtime.db.EntityTableRepo
import marcel.runtime.db.EntityTableRepo.{CaughtUp, Comparison}

import cats.effect.{IO, Ref as CatsRef}

/** Keeps the entity tables equal to the published state. No read uses them, so a failure is logged
  * and ends the copy until the next boot, and never fails a command or the boot itself.
  */
private[marcel] final class EntityTableCopy private (
    repo: EntityTableRepo,
    isFollowing: CatsRef[IO, Boolean],
    log: String => IO[Unit]
):
  def record(commit: Commit): IO[Unit] =
    isFollowing.get.flatMap(IO.whenA(_)(stopOnFailure(repo.record(commit))))

  /** Raises when the tables lack a published commit or disagree with `published`. */
  def requireEqual(published: CommittedState): IO[Unit] =
    repo.compare(published).flatMap {
      case Comparison.Equal => IO.unit
      // A commit is recorded first, so a canceled publication leaves them ahead.
      case Comparison.AtAnotherPosition(Some(cursor)) if cursor.value > published.cursor.value =>
        IO.unit
      case comparison =>
        IO.raiseError(
          IllegalStateException(s"the entity tables disagree with the state: $comparison")
        )
    }

  private def catchUp(state: CommittedState): IO[Unit] =
    stopOnFailure(repo.catchUp(state).flatMap {
      case CaughtUp.Repaired(difference) => log(s"entity tables: rebuilt after $difference")
      case CaughtUp.Replaced(error) => log(s"entity tables: rebuilt after $error")
      case CaughtUp.Built | CaughtUp.Followed(_) => IO.unit
    })

  private def stopOnFailure(write: IO[Unit]): IO[Unit] =
    write.handleErrorWith(error =>
      isFollowing.set(false) *> log(s"entity tables: not updated until the next boot: $error")
    )

private[marcel] object EntityTableCopy:
  def start(
      repo: EntityTableRepo,
      state: CommittedState,
      log: String => IO[Unit]
  ): IO[EntityTableCopy] =
    CatsRef.of[IO, Boolean](true).map(EntityTableCopy(repo, _, log)).flatTap(_.catchUp(state))
