package marcel.runtime.store

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import fs2.Stream
import io.circe.Codec
import io.circe.parser.decode
import io.circe.syntax.*

import java.io.{ByteArrayInputStream, ByteArrayOutputStream}
import java.nio.ByteBuffer
import java.nio.channels.FileChannel
import java.nio.file.{Path, StandardOpenOption}
import java.security.MessageDigest
import java.util.HexFormat
import java.util.zip.{Deflater, GZIPInputStream, GZIPOutputStream}

/** A database file in S3, cut in parts of `partBytes`. It is a cache of the log up to `anchor`, and
  * never its source.
  */
private[marcel] final case class DatabaseCopy(
    id: DatabaseCopy.Id,
    storeFormat: Int,
    anchor: LogAnchor,
    fileBytes: Long,
    partBytes: Int,
    partDigests: List[String]
) derives Codec.AsObject

private[marcel] object DatabaseCopy:
  /** Unique per copy. `writerEpoch` is that of the lease under which it was made. */
  final case class Id(writerEpoch: Long, name: String) derives Codec.AsObject

  private given Codec[LogAnchor] = Codec.AsObject.derived

/** The one database copy that an app's log has in S3: its parts, and the object `COPY` that names
  * them and is written last. A reader finds a whole copy or none.
  */
private[marcel] final class DatabaseCopyStore(ops: S3Ops, appPrefix: String):
  import DatabaseCopyStore.*

  private val pointerKey = s"$appPrefix/COPY"
  private val partsPrefix = s"$appPrefix/copies/"

  private def copyPrefix(id: DatabaseCopy.Id): String = s"$partsPrefix${id.writerEpoch}/${id.name}/"

  private def partKey(id: DatabaseCopy.Id, index: Int): String =
    f"${copyPrefix(id)}part-$index%06d.gz"

  def latest: IO[Option[Published]] =
    ops
      .get(pointerKey)
      .flatMap(orRaise("GET", pointerKey))
      .map(_.map((bytes, etag) => Published(readable(bytes), etag)))

  /** Uploads `file` and makes it the copy that readers find, in the place of `previous`. Raises,
    * and leaves the current copy as it is, when that is no longer `previous`.
    */
  def publish(
      file: Path,
      anchor: LogAnchor,
      writerEpoch: Long,
      previous: Option[Published]
  ): IO[Published] =
    for
      name <- IO.randomUUID
      id = DatabaseCopy.Id(writerEpoch, name.toString)
      copy <- opened(file, StandardOpenOption.READ).use { channel =>
        for
          fileBytes <- IO.blocking(channel.size)
          digests <- Stream
            .emits(partIndexes(fileBytes, PartBytes))
            .covary[IO]
            .parEvalMap(Parallelism)(index => upload(channel, partKey(id, index), index))
            .compile
            .toList
        yield DatabaseCopy(id, EventStore.FormatVersion, anchor, fileBytes, PartBytes, digests)
      }
      condition = previous.fold(Precondition.IfAbsent)(found => Precondition.IfMatch(found.etag))
      etag <- ops
        .put(pointerKey, copy.asJson.noSpaces.getBytes("UTF-8"), condition)
        .flatMap(orRaise("PUT", pointerKey))
      _ <- deleteOthers(copy.id)
    yield Published(Some(copy), etag)

  /** Writes the file of `copy` to `target`, and raises when a part is missing or altered. */
  def download(copy: DatabaseCopy, target: Path): IO[Unit] =
    opened(target, StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE).use { channel =>
      Stream
        .emits(copy.partDigests.zipWithIndex)
        .covary[IO]
        .parEvalMapUnordered(Parallelism) { (digest, index) =>
          val key = partKey(copy.id, index)
          for
            found <- ops.get(key).flatMap(orRaise("GET", key))
            (bytes, _) <- found.liftTo[IO](IllegalStateException(s"$key is missing"))
            _ <- IO.raiseUnless(digestOf(bytes) == digest)(
              IllegalStateException(s"$key does not match its digest")
            )
            _ <- IO.blocking(unzipInto(channel, index.toLong * copy.partBytes, bytes))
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
  private def deleteOthers(current: DatabaseCopy.Id): IO[Unit] =
    ops
      .list(partsPrefix)
      .map(_.filterNot(_.startsWith(copyPrefix(current))).filter { key =>
        key
          .stripPrefix(partsPrefix)
          .takeWhile(_ != '/')
          .toLongOption
          .exists(_ <= current.writerEpoch)
      })
      .flatMap(keys => IO.whenA(keys.nonEmpty)(ops.deleteAll(keys)))

  private def upload(channel: FileChannel, key: String, index: Int): IO[String] =
    for
      bytes <- IO.blocking(zipped(channel, index.toLong * PartBytes))
      _ <- ops.put(key, bytes, Precondition.Always).flatMap(orRaise("PUT", key))
    yield digestOf(bytes)

  private def orRaise[A](call: String, key: String)(result: Either[S3Failure, A]): IO[A] =
    S3Failure.orRaise(s"[database-copy] $call $key")(result)

private[marcel] object DatabaseCopyStore:
  /** `copy` is None when only another version of the framework can read it. */
  final case class Published(copy: Option[DatabaseCopy], etag: String)

  private def readable(pointer: Array[Byte]): Option[DatabaseCopy] =
    decode[DatabaseCopy](new String(pointer, "UTF-8")).toOption
      .filter(_.storeFormat == EventStore.FormatVersion)

  // Parts in flight are in memory whole, several times over.
  private val PartBytes = 4 * 1024 * 1024
  private val Parallelism = 4

  private def partIndexes(fileBytes: Long, partBytes: Int): Range =
    0 until Math.ceilDiv(fileBytes, partBytes.toLong).toInt

  private def opened(path: Path, options: StandardOpenOption*): Resource[IO, FileChannel] =
    Resource.fromAutoCloseable(IO.blocking(FileChannel.open(path, options*)))

  private def digestOf(bytes: Array[Byte]): String =
    HexFormat.of.formatHex(MessageDigest.getInstance("SHA-256").digest(bytes))

  private def zipped(channel: FileChannel, from: Long): Array[Byte] =
    val window = ByteBuffer.allocate(math.min(PartBytes.toLong, channel.size - from).toInt)
    while window.hasRemaining && channel.read(window, from + window.position()) >= 0 do ()
    val out = ByteArrayOutputStream()
    val gzip = new GZIPOutputStream(out):
      this.`def`.setLevel(Deflater.BEST_SPEED)
    try gzip.write(window.array, 0, window.position())
    finally gzip.close()
    out.toByteArray

  private def unzipInto(channel: FileChannel, from: Long, bytes: Array[Byte]): Unit =
    val raw = GZIPInputStream(ByteArrayInputStream(bytes)).readAllBytes()
    val buffer = ByteBuffer.wrap(raw)
    while buffer.hasRemaining do channel.write(buffer, from + buffer.position()): Unit
