package marcel.runtime.files

import marcel.runtime.*

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import marcel.boot.*
import marcel.runtime.store.Head
import marcel.server.*
import marcel.runtime.files.StoredFileUploads.{FileFields, UploadKey}
import marcel.effects.{
  FileStorageBackend,
  IdempotentWriteEffect,
  PortFailure,
  ReadEffect,
  S3FileStorage
}

import java.time.{Duration as JavaDuration, Instant}
import scala.concurrent.duration.*
import scala.jdk.DurationConverters.*

private[marcel] object StoredFileSweep:

  final case class Schedule(
      every: FiniteDuration,
      grace: FiniteDuration,
      checkEvery: FiniteDuration
  )

  object Schedule:
    val daily: Schedule = Schedule(every = 24.hours, grace = 1.hour, checkEvery = 1.hour)

  enum Disabled:
    case Unscheduled
    case SharedTempDirectory
    case UnprefixedBucket
    case NoFileStorage
    case NoFileField
    case ReplayBehindHead(replayedEvents: Long, headSeq: Long)

    override def toString: String = this match
      case Unscheduled => "no sweep schedule is set"
      case SharedTempDirectory => "the temp-dir file storage is shared by every app on the machine"
      case UnprefixedBucket => "the S3 file storage has no per-app key prefix"
      case NoFileStorage => "this app has no file storage"
      case NoFileField => "no entity has a file field"
      case ReplayBehindHead(replayedEvents, headSeq) =>
        s"boot replayed $replayedEvents events of the S3 event log but its HEAD names seq $headSeq"

  def scheduleFor(storage: FileStorageEnv): Either[Disabled, Schedule] = storage match
    case FileStorageEnv.S3(config, _) if S3FileStorage.rootOf(config).isEmpty =>
      Left(Disabled.UnprefixedBucket)
    case FileStorageEnv.S3(_, _) | FileStorageEnv.LocalDisk(_, _) => Right(Schedule.daily)
    case FileStorageEnv.TempDirFallback(_, _) => Left(Disabled.SharedTempDirectory)

  private def sweeping(
      opts: RuntimeOptions[?, ?, ?],
      replayedEvents: Long,
      headAtBoot: Option[Head],
      fileFields: FileFields
  ): Either[Disabled, (Schedule, FileStorageBackend)] =
    for
      schedule <- opts.storedFileSweep
      storage <- opts.fileStorage.toRight(Disabled.NoFileStorage)
      _ <- headAtBoot
        .filter(_.lastSeq != replayedEvents)
        .map(head => Disabled.ReplayBehindHead(replayedEvents, head.lastSeq))
        .toLeft(())
      _ <- Either.cond(fileFields.nonEmpty, (), Disabled.NoFileField)
    yield (schedule, storage)

  enum Outcome:
    case Swept(
        considered: Int,
        deleted: List[UploadKey],
        failed: List[(UploadKey, PortFailure[FileStorageBackend.CleanupError])] = Nil
    )
    case ListingFailed(failure: PortFailure[FileStorageBackend.CleanupError])
    case NotWriter

  final class Sweeper(
      grace: FiniteDuration,
      storage: FileStorageBackend,
      runtime: Runtime[IO, ?, ?, ?],
      now: IO[Instant]
  ):
    def sweep: IO[Outcome] =
      IO.blocking(storage.listUploads_!(using ReadEffect.grant))
        .flatMap {
          case Left(failure) => IO.pure(Outcome.ListingFailed(failure))
          case Right(listed) =>
            now.flatMap { at =>
              val idle = listed
                .flatMap(UploadKey.parse)
                .filter(key => hasElapsed(key.uploadedAt, at, grace))
                // State must include commits whose uploads have left the in-flight set.
                .filterNot(runtime.uploadsInFlight.contains)
              // Published rows first: a commit between the two reads is then in the writer's.
              (runtime.state, runtime.writerRowsIfWritable).flatMapN {
                case (_, None) => IO.pure(Outcome.NotWriter)
                case (published, Some(written)) =>
                  val referenced = List(published, written).flatMap(runtime.fileFields.keysIn)
                  deleteUnreferenced(idle, referenced.toSet)
              }
            }
        }

    private def deleteUnreferenced(idle: List[UploadKey], referenced: Set[UploadKey]): IO[Outcome] =
      idle
        .filterNot(referenced)
        .sortBy(_.path)
        .traverse(key =>
          IO.blocking(storage.delete_!(key.file)(using IdempotentWriteEffect(None))).map(key -> _)
        )
        .map { results =>
          val (failed, deleted) = results.partitionMap {
            case (key, Right(())) => Right(key)
            case (key, Left(failure)) => Left(key -> failure)
          }
          Outcome.Swept(idle.size, deleted, failed)
        }

  def inBackground(
      opts: RuntimeOptions[?, ?, ?],
      replayedEvents: Long,
      headAtBoot: Option[Head],
      runtime: Runtime[IO, ?, ?, ?]
  ): Resource[IO, Unit] =
    sweeping(opts, replayedEvents, headAtBoot, runtime.fileFields) match
      case Left(Disabled.Unscheduled) => Resource.unit[IO]
      case Left(reason) =>
        Resource.eval(MarcelLog.line(opts.name, s"stored-file-sweep: off for this run: $reason"))
      case Right((schedule, storage)) =>
        val now = IO(opts.commandPorts.transactionClock.now_!()(using ReadEffect.grant))
        val sweeper = Sweeper(schedule.grace, storage, runtime, now)
        // Judge `every` by wall clock: a frozen microVM's sleep does not advance.
        def after(lastPass: Instant): IO[Nothing] =
          (IO.sleep(schedule.checkEvery) *> now)
            .flatMap(at =>
              if hasElapsed(lastPass, at, schedule.every) then
                sweeper.sweep.attempt.flatMap(report(opts.name, _)).as(at)
              else IO.pure(lastPass)
            )
            .flatMap(after)
        Resource.eval(now).flatMap(startedAt => after(startedAt).background.void)

  private def hasElapsed(since: Instant, at: Instant, period: FiniteDuration): Boolean =
    JavaDuration.between(since, at).compareTo(period.toJava) >= 0

  private def report(app: Option[String], outcome: Either[Throwable, Outcome]): IO[Unit] =
    val lines = outcome match
      case Right(Outcome.Swept(considered, deleted, failed)) =>
        deleted.map(key => s"deleted ${key.path}") ++
          failed.map((key, failure) => s"FAILED to delete ${key.path}: $failure") :+
          s"considered=$considered deleted=${deleted.size} failed=${failed.size}"
      case Right(Outcome.ListingFailed(failure)) =>
        List(s"FAILED to list stored files, deleted nothing: $failure")
      case Right(Outcome.NotWriter) =>
        List("skipped, deleted nothing: this process is not the app's writer")
      case Left(error) => List(s"FAILED, deleted nothing: $error")
    lines.traverse_(line => MarcelLog.line(app, s"stored-file-sweep: $line"))
