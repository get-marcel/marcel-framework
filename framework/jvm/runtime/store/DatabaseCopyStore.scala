package marcel.runtime.store

import marcel.runtime.db.EntityTables

import cats.effect.{IO, Outcome, Resource}
import cats.syntax.all.*
import fs2.Stream
import io.circe.parser.decode
import io.circe.syntax.*
import io.circe.{Codec, Decoder}

import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.nio.ByteBuffer
import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Path, StandardOpenOption}
import java.security.MessageDigest
import java.util.HexFormat
import java.util.zip.{Deflater, GZIPInputStream, GZIPOutputStream}
import scala.concurrent.duration.*

/** A database file in S3, cut in parts of `partBytes`. It is a cache of the log up to `anchor`, and
  * never its source. `stamp` names the code that computed its tables, if known.
  */
private[marcel] final case class DatabaseCopy(
    id: DatabaseCopy.Id,
    storeFormat: Int,
    anchor: LogAnchor,
    stamp: Option[EntityTables.Stamp],
    fileBytes: Long,
    partBytes: Int,
    partDigests: List[String]
) derives Codec.AsObject

private[marcel] object DatabaseCopy:
  /** Unique per copy. `writerEpoch` is that of the lease under which it was made. */
  final case class Id(writerEpoch: Long, name: String) derives Codec.AsObject

  private given Codec[LogAnchor] = Codec.AsObject.derived
  private given Codec[EntityTables.Stamp] = Codec.AsObject.derived

/** The one database copy that an app's log has in S3: its parts, and the object `COPY` that names
  * them and is written last. A reader finds a whole copy or none.
  */
private[marcel] final class DatabaseCopyStore(appPrefix: String, reads: S3Ops, writes: S3Ops):
  import DatabaseCopyStore.*

  private val pointerKey = s"$appPrefix/COPY"
  private val partsPrefix = s"$appPrefix/copies/"

  private def copyPrefix(id: DatabaseCopy.Id): String = s"$partsPrefix${id.writerEpoch}/${id.name}/"

  private def partKey(id: DatabaseCopy.Id, index: Int): String =
    f"${copyPrefix(id)}part-$index%06d.gz"

  def latest: IO[Option[Published]] = latestIn(reads)

  private def latestIn(ops: S3Ops): IO[Option[Published]] =
    ops
      .get(pointerKey)
      .flatMap(orRaise("GET", pointerKey))
      .map(_.map((bytes, etag) => Published(decodePointer(bytes), etag)))

  /** Uploads `file` and makes it the copy that readers find, in the place of `previous`. Raises
    * when `isWriter` turns false meanwhile, or when the current copy is no longer `previous`. A
    * failure to delete parts that nobody needs is only logged.
    */
  def publish(
      file: Path,
      position: TablesPosition,
      writerEpoch: Long,
      previous: Option[Published],
      isWriter: IO[Boolean],
      bytesPerSecond: Long
  ): IO[DatabaseCopy] =
    IO.randomUUID.flatMap { name =>
      val id = DatabaseCopy.Id(writerEpoch, name.toString)
      val uploaded = upload(file, id, position, bytesPerSecond) <*
        isWriter.flatMap(IO.raiseUnless(_)(IllegalStateException("this runtime stopped writing")))
      IO.uncancelable { poll =>
        poll(uploaded)
          .guaranteeCase {
            case Outcome.Succeeded(_) => IO.unit
            case Outcome.Errored(_) | Outcome.Canceled() =>
              deleteParts(_.startsWith(copyPrefix(id)))
          }
          .flatTap(replacePointer(_, previous))
      }.flatTap(_ => deleteParts(isOlderThan(id)))
    }

  private def upload(
      file: Path,
      id: DatabaseCopy.Id,
      position: TablesPosition,
      bytesPerSecond: Long
  ): IO[DatabaseCopy] =
    channelOf(file, StandardOpenOption.READ).use { channel =>
      for
        fileBytes <- IO.blocking(channel.size)
        digests <- Stream
          .emits(partIndexes(fileBytes))
          .covary[IO]
          .meteredStartImmediately((PartBytes.toDouble / bytesPerSecond).seconds)
          .parEvalMap(Parallelism)(index => uploadPart(channel, partKey(id, index), index))
          .compile
          .toList
      yield DatabaseCopy(
        id,
        EventStore.FormatVersion,
        position.anchor,
        position.stamp,
        fileBytes,
        PartBytes,
        digests
      )
    }

  private def replacePointer(copy: DatabaseCopy, previous: Option[Published]): IO[Unit] =
    val condition = previous.fold(Precondition.IfAbsent)(found => Precondition.IfMatch(found.etag))
    writes.put(pointerKey, copy.asJson.noSpaces.getBytes(UTF_8), condition).flatMap {
      case Right(_) => IO.unit
      case Left(failure) =>
        // A shutdown waits for this read, so it is not retried as `reads` are.
        latestIn(writes).map(_.exists(_.copy.exists(_.id == copy.id))).flatMap {
          case true => IO.unit
          case false =>
            // A PUT without an answer can still land, and then needs its parts.
            IO.unlessA(failure.isInconclusive)(deleteParts(_.startsWith(copyPrefix(copy.id)))) *>
              IO.raiseError(failure.raised(s"[database-copy] PUT $pointerKey"))
        }
    }

  /** Writes the file of `copy` to `target`, and raises when a part is missing or altered. */
  def download(copy: DatabaseCopy, target: Path): IO[Unit] =
    channelOf(target, StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE).use { channel =>
      Stream
        .emits(copy.partDigests.zipWithIndex)
        .covary[IO]
        .parEvalMapUnordered(Parallelism) { (digest, index) =>
          val key = partKey(copy.id, index)
          for
            found <- reads.get(key).flatMap(orRaise("GET", key))
            (bytes, _) <- found.liftTo[IO](IllegalStateException(s"$key is missing"))
            _ <- IO.raiseUnless(digestOf(bytes) == digest)(
              IllegalStateException(s"$key does not match its digest")
            )
            _ <- IO.blocking(writePart(channel, index.toLong * copy.partBytes, bytes))
          yield ()
        }
        .compile
        .drain *>
        IO.blocking(channel.size)
          .flatMap(size =>
            IO.raiseUnless(size == copy.fileBytes)(
              IllegalStateException(s"the copy has $size bytes instead of ${copy.fileBytes}")
            )
          )
    }

  // A later epoch may be uploading, so its parts stay.
  private def isOlderThan(current: DatabaseCopy.Id)(key: String): Boolean =
    !key.startsWith(copyPrefix(current)) &&
      key
        .stripPrefix(partsPrefix)
        .takeWhile(_ != '/')
        .toLongOption
        .exists(_ <= current.writerEpoch)

  private def deleteParts(isUnneeded: String => Boolean): IO[Unit] =
    writes
      .list(partsPrefix)
      .map(_.filter(isUnneeded))
      .flatMap(keys => IO.whenA(keys.nonEmpty)(writes.deleteAll(keys)))
      .handleErrorWith(error =>
        IO.println(s"[database-copy] deleting unneeded parts failed: $error")
      )

  private def uploadPart(channel: FileChannel, key: String, index: Int): IO[String] =
    IO.blocking(compressedPart(channel, index.toLong * PartBytes))
      .flatMap(bytes => putPart(key, bytes, UploadAttempts).as(digestOf(bytes)))

  // Retried here, since a cancel waits for the call in progress.
  private def putPart(key: String, bytes: Array[Byte], attemptsLeft: Int): IO[Unit] =
    writes.put(key, bytes, Precondition.Always).flatMap {
      case Left(failure) if failure.isInconclusive && attemptsLeft > 1 =>
        IO.sleep(UploadPause) >> putPart(key, bytes, attemptsLeft - 1)
      case answer => orRaise("PUT", key)(answer).void
    }

  private def orRaise[A](call: String, key: String)(result: Either[S3Failure, A]): IO[A] =
    S3Failure.orRaise(s"[database-copy] $call $key")(result)

private[marcel] object DatabaseCopyStore:
  final case class Published(copy: Either[DatabaseFile.Unusable, DatabaseCopy], etag: String)

  private final case class PointerFormat(storeFormat: Int) derives Decoder

  private def decodePointer(bytes: Array[Byte]): Either[DatabaseFile.Unusable, DatabaseCopy] =
    val json = new String(bytes, UTF_8)
    decode[PointerFormat](json)
      .leftMap(DatabaseFile.Unusable.Unreadable(_))
      .flatMap {
        case PointerFormat(EventStore.FormatVersion) =>
          decode[DatabaseCopy](json).leftMap(DatabaseFile.Unusable.Unreadable(_))
        case PointerFormat(other) => Left(DatabaseFile.Unusable.OtherFormat(other))
      }

  // Parts in flight are in memory whole, several times over.
  private val PartBytes = 4 * 1024 * 1024
  private val Parallelism = 4

  private val UploadAttempts = 3
  private val UploadPause = 1.second

  private def partIndexes(fileBytes: Long): Range =
    0 until Math.ceilDiv(fileBytes, PartBytes.toLong).toInt

  private def channelOf(path: Path, options: StandardOpenOption*): Resource[IO, FileChannel] =
    Resource.fromAutoCloseable(IO.blocking(FileChannel.open(path, options*)))

  private def digestOf(bytes: Array[Byte]): String =
    HexFormat.of.formatHex(MessageDigest.getInstance("SHA-256").digest(bytes))

  private def compressedPart(channel: FileChannel, from: Long): Array[Byte] =
    val window = ByteBuffer.allocate(math.min(PartBytes.toLong, channel.size - from).toInt)
    while window.hasRemaining && channel.read(window, from + window.position()) >= 0 do ()
    val out = ByteArrayOutputStream()
    val gzip = new GZIPOutputStream(out):
      this.`def`.setLevel(Deflater.BEST_SPEED)
    try gzip.write(window.array, 0, window.position())
    finally gzip.close()
    out.toByteArray

  private def writePart(channel: FileChannel, from: Long, compressed: Array[Byte]): Unit =
    val raw = GZIPInputStream(ByteArrayInputStream(compressed)).readAllBytes()
    val buffer = ByteBuffer.wrap(raw)
    while buffer.hasRemaining do channel.write(buffer, from + buffer.position()): Unit
