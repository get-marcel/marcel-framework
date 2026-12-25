package marcel.effects

import marcel.codec.{MarcelCodec, PercentEncoding}
import marcel.core.Effect
import marcel.entity.StoredFileRef
import marcel.native.StoredFileRoute
import marcel.runtime.files.StoredFileUploads
import marcel.server.{AppEnv, FileStorageEnv}
import org.http4s.{MediaType, Status}
import org.http4s.util.Renderer
import software.amazon.awssdk.core.ResponseBytes
import software.amazon.awssdk.core.sync.RequestBody
import software.amazon.awssdk.http.urlconnection.UrlConnectionHttpClient
import software.amazon.awssdk.regions.Region
import software.amazon.awssdk.services.s3.S3Client
import software.amazon.awssdk.services.s3.model.{
  Delete,
  DeleteObjectRequest,
  DeleteObjectsRequest,
  GetObjectRequest,
  GetObjectResponse,
  ListObjectsV2Request,
  NoSuchKeyException,
  ObjectIdentifier,
  PutObjectRequest,
  S3Exception
}

import java.nio.ByteBuffer
import java.nio.channels.FileChannel
import java.nio.charset.{Charset, StandardCharsets}
import java.io.IOException
import java.util.concurrent.ConcurrentHashMap
import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.{
  DirectoryNotEmptyException,
  FileVisitResult,
  Files,
  NoSuchFileException,
  Path,
  SimpleFileVisitor,
  StandardCopyOption,
  StandardOpenOption
}
import scala.annotation.tailrec
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/** Framework-shipped port that reads the files an app stores with `StoredFileRef.upload` and builds
  * their URLs. Only the framework writes and deletes stored files: a handler declares an upload,
  * and the framework deletes an upload once nothing in current state names it.
  */
trait FileStorage:
  def read_!(file: StoredFileRef)(using
      ReadEffect
  ): Either[PortFailure[FileStorageError], Array[Byte]]

  def readString_!(
      file: StoredFileRef,
      charset: Charset = StandardCharsets.UTF_8
  )(using ReadEffect): Either[PortFailure[FileStorageError], String] =
    read_!(file).map(bytes => new String(bytes, charset))

  /** The path of the app's own route that serves `file`, without scheme or host, or a URL under the
    * S3 storage's public base URL when one is configured.
    */
  def url(file: StoredFileRef): String

object FileStorage:

  /** The default `fileStorage` of an app's ports: the storage the process environment selects, or a
    * local store under the temp dir when none is set. Never throws.
    */
  def fromEnv(): FileStorage = FileStorageBackend.from(FileStorageEnv.fromProcessEnv())

// Every operation uses a reference's key as it is, never normalized again.
private[marcel] trait FileStorageBackend extends FileStorage:
  private[marcel] def put_!(
      file: StoredFileRef,
      bytes: Array[Byte],
      contentType: Option[MediaType],
      mode: FileStorageBackend.WriteMode
  )(using IdempotentWriteEffect): Either[PortFailure[FileStorageBackend.WriteError], Unit]

  private[marcel] def delete_!(file: StoredFileRef)(using
      IdempotentWriteEffect
  ): Either[PortFailure[FileStorageBackend.CleanupError], Unit]

  private[marcel] def listUploads_!(using
      ReadEffect
  ): Either[PortFailure[FileStorageBackend.CleanupError], List[String]]

  private[marcel] def readStored_!(file: StoredFileRef)(using
      ReadEffect
  ): Either[PortFailure[FileStorageError], FileStorageBackend.StoredBytes] =
    read_!(file).map(FileStorageBackend.StoredBytes(_, FileStorageBackend.servedType(file, None)))

private[marcel] object FileStorageBackend:

  // CreateNew writes only when nothing is stored at the key, atomically.
  enum WriteMode:
    case Replace
    case CreateNew

  enum WriteError derives MarcelCodec:
    case AlreadyExists
    case Other(code: String, message: String)

  enum CleanupError derives MarcelCodec:
    case Other(code: String, message: String)

  final class StoredBytes(val bytes: Array[Byte], val mediaType: MediaType)

  def nameType(file: StoredFileRef): Option[MediaType] =
    val key = StoredFileRef.keyOf(file)
    val dot = key.lastIndexOf('.')
    Option.when(dot > key.lastIndexOf('/'))(key.substring(dot + 1)).flatMap(MediaType.forExtension)

  def servedType(file: StoredFileRef, stored: Option[MediaType]): MediaType =
    stored.orElse(nameType(file)).getOrElse(MediaType.application.`octet-stream`)

  def from(env: FileStorageEnv): FileStorageBackend =
    env match
      case FileStorageEnv.S3(config, region) => S3FileStorage.from(config, region)
      case FileStorageEnv.LocalDisk(root, publicPrefix) => LocalFileStorage(root, publicPrefix)
      case FileStorageEnv.TempDirFallback(root, publicPrefix) =>
        LocalFileStorage(root, publicPrefix)

  def unknownOutcome(thrown: Throwable): PortFailure[Nothing] =
    PortFailure.OutcomeUnknown(PortFailure.describe(thrown))

/** Local-disk implementation. Layout:
  *
  * {{{
  * root/
  *   user-content/<path>
  * }}}
  *
  * Writes use a temp file in the destination directory, fsync it, atomic-move it into place, and
  * best-effort fsync the directory.
  */
class LocalFileStorage(
    root: Path,
    publicPrefix: String = FileStorageEnv.publicPrefixFromProcessEnv
) extends FileStorageBackend derives Effect:

  private[marcel] final def destination(file: StoredFileRef): Path =
    userContent.resolve(StoredFileRef.keyOf(file))

  private final def userContent: Path = root.resolve("user-content").normalize()

  final def url(file: StoredFileRef): String =
    StoredFileRoute.contentUrl(publicPrefix, StoredFileRef.keyOf(file))

  override private[marcel] def put_!(
      file: StoredFileRef,
      bytes: Array[Byte],
      contentType: Option[MediaType],
      mode: FileStorageBackend.WriteMode
  )(using IdempotentWriteEffect): Either[PortFailure[FileStorageBackend.WriteError], Unit] =
    try
      val dest = destination(file)
      Files.createDirectories(dest.getParent)
      if mode == FileStorageBackend.WriteMode.CreateNew && Files.exists(dest) then
        Left(PortFailure.Known(FileStorageBackend.WriteError.AlreadyExists))
      else
        val tmp = Files.createTempFile(dest.getParent, s".${dest.getFileName}.", TempSuffix)
        try
          val ch = FileChannel.open(
            tmp,
            StandardOpenOption.WRITE,
            StandardOpenOption.TRUNCATE_EXISTING
          )
          try
            ch.write(ByteBuffer.wrap(bytes)): Unit
            ch.force(true)
          finally ch.close()
          if mode == FileStorageBackend.WriteMode.Replace then
            Files.move(
              tmp,
              dest,
              StandardCopyOption.ATOMIC_MOVE,
              StandardCopyOption.REPLACE_EXISTING
            )
          else Files.move(tmp, dest, StandardCopyOption.ATOMIC_MOVE)
          forceDirectory(dest.getParent)
          Right(())
        finally Files.deleteIfExists(tmp): Unit
    catch case NonFatal(t) => Left(FileStorageBackend.unknownOutcome(t))

  def read_!(file: StoredFileRef)(using
      ReadEffect
  ): Either[PortFailure[FileStorageError], Array[Byte]] =
    try
      val dest = destination(file)
      if Files.isRegularFile(dest) then Right(Files.readAllBytes(dest))
      else Left(PortFailure.Known(FileStorageError.NotFound))
    catch case NonFatal(t) => Left(FileStorageBackend.unknownOutcome(t))

  override private[marcel] def delete_!(file: StoredFileRef)(using
      IdempotentWriteEffect
  ): Either[PortFailure[FileStorageBackend.CleanupError], Unit] =
    try
      val dest = destination(file)
      Files.deleteIfExists(dest)
      forceDirectory(dest.getParent)
      try
        Files.deleteIfExists(dest.getParent): Unit
        forceDirectory(dest.getParent.getParent)
      catch case _: DirectoryNotEmptyException => ()
      Right(())
    catch case NonFatal(t) => Left(FileStorageBackend.unknownOutcome(t))

  override private[marcel] def listUploads_!(using
      ReadEffect
  ): Either[PortFailure[FileStorageBackend.CleanupError], List[String]] =
    val listed = userContent.resolve(StoredFileUploads.KeyPrefix)
    val found = List.newBuilder[String]
    val collect = new SimpleFileVisitor[Path]:
      override def visitFile(file: Path, attributes: BasicFileAttributes): FileVisitResult =
        if attributes.isRegularFile then
          found += userContent.relativize(file).toString.replace('\\', '/')
        FileVisitResult.CONTINUE
      override def visitFileFailed(file: Path, error: IOException): FileVisitResult =
        error match
          case _: NoSuchFileException if isPutTempFile(file) => FileVisitResult.CONTINUE
          case other => throw other
    try
      if Files.isDirectory(listed) then Files.walkFileTree(listed, collect): Unit
      Right(found.result())
    catch case NonFatal(t) => Left(FileStorageBackend.unknownOutcome(t))

  private final val TempSuffix = ".tmp"

  private final def isPutTempFile(file: Path): Boolean =
    val name = file.getFileName.toString
    name.startsWith(".") && name.endsWith(TempSuffix)

  private final def forceDirectory(dir: Path): Unit =
    try
      val ch = FileChannel.open(dir, StandardOpenOption.READ)
      try ch.force(true)
      finally ch.close()
    catch case NonFatal(_) => ()

object LocalFileStorage:
  val EnvRoot = "MARCEL_FILE_STORAGE_ROOT"
  val EnvPublicPrefix = "MARCEL_FILE_STORAGE_PUBLIC_PREFIX"
  val DefaultPublicPrefix = s"/${StoredFileRoute.Mount}"

  def apply(
      root: Path,
      publicPrefix: String = FileStorageEnv.publicPrefixFromProcessEnv
  ): LocalFileStorage =
    new LocalFileStorage(root, publicPrefix)

final case class S3FileStorageConfig(
    bucket: String,
    keyPrefix: String = "",
    publicBaseUrl: Option[String] = None,
    // The app's public serve-route prefix (same env LocalFileStorage uses). Used by `url` ONLY when
    // `publicBaseUrl` is unset: the link points at the app proxy route (`<publicPrefix>/content/...`)
    // which streams bytes back from S3, so the URL scheme is identical to the local backend and the
    // internal `keyPrefix` never leaks into URLs.
    publicPrefix: String = LocalFileStorage.DefaultPublicPrefix
)

/** S3 implementation of `FileStorage`. `url` points at `publicBaseUrl` when one is configured (a
  * CDN or public bucket endpoint), else at the app's own file route, which streams the object from
  * the bucket.
  */
class S3FileStorage(client: S3Client, config: S3FileStorageConfig) extends FileStorageBackend
    derives Effect:

  override private[marcel] def put_!(
      file: StoredFileRef,
      bytes: Array[Byte],
      contentType: Option[MediaType],
      mode: FileStorageBackend.WriteMode
  )(using IdempotentWriteEffect): Either[PortFailure[FileStorageBackend.WriteError], Unit] =
    val isCreateNew = mode == FileStorageBackend.WriteMode.CreateNew
    try
      val requestBuilder = PutObjectRequest
        .builder()
        .bucket(config.bucket)
        .key(objectKey(file))
      contentType.foreach(ct => requestBuilder.contentType(Renderer.renderString(ct)): Unit)
      if isCreateNew then requestBuilder.ifNoneMatch("*"): Unit
      client.putObject(requestBuilder.build(), RequestBody.fromBytes(bytes)): Unit
      Right(())
    catch
      case e: S3Exception if isCreateNew && e.statusCode() == Status.PreconditionFailed.code =>
        Left(PortFailure.Known(FileStorageBackend.WriteError.AlreadyExists))
      case e: S3Exception =>
        Left(S3FileStorage.failure(e, FileStorageBackend.WriteError.Other(_, _)))
      case NonFatal(t) => Left(FileStorageBackend.unknownOutcome(t))

  def read_!(file: StoredFileRef)(using
      ReadEffect
  ): Either[PortFailure[FileStorageError], Array[Byte]] =
    readStored_!(file).map(_.bytes)

  override private[marcel] def readStored_!(file: StoredFileRef)(using
      ReadEffect
  ): Either[PortFailure[FileStorageError], FileStorageBackend.StoredBytes] =
    try
      val response: ResponseBytes[GetObjectResponse] = client.getObjectAsBytes(
        GetObjectRequest.builder().bucket(config.bucket).key(objectKey(file)).build()
      )
      val storedType = Option(response.response().contentType())
        .flatMap(stored => MediaType.parse(stored).toOption)
        .filterNot(stored => S3FileStorage.UntypedObjectTypes((stored.mainType, stored.subType)))
      Right(
        FileStorageBackend.StoredBytes(
          response.asByteArray(),
          FileStorageBackend.servedType(file, storedType)
        )
      )
    catch
      case _: NoSuchKeyException => Left(PortFailure.Known(FileStorageError.NotFound))
      case e: S3Exception if e.statusCode() == 404 =>
        Left(PortFailure.Known(FileStorageError.NotFound))
      // Apps may not list the bucket, so S3 answers a missing key with 403.
      case e: S3Exception
          if e.statusCode() == 403 && S3FileStorage.errorCode(e).contains("AccessDenied") =>
        Left(PortFailure.Known(FileStorageError.NotFound))
      case e: S3Exception => Left(S3FileStorage.failure(e, FileStorageError.Other(_, _)))
      case NonFatal(t) => Left(FileStorageBackend.unknownOutcome(t))

  override private[marcel] def delete_!(file: StoredFileRef)(using
      IdempotentWriteEffect
  ): Either[PortFailure[FileStorageBackend.CleanupError], Unit] =
    try
      client.deleteObject(
        DeleteObjectRequest.builder().bucket(config.bucket).key(objectKey(file)).build()
      ): Unit
      Right(())
    catch
      case e: S3Exception =>
        Left(S3FileStorage.failure(e, FileStorageBackend.CleanupError.Other(_, _)))
      case NonFatal(t) => Left(FileStorageBackend.unknownOutcome(t))

  override private[marcel] def listUploads_!(using
      ReadEffect
  ): Either[PortFailure[FileStorageBackend.CleanupError], List[String]] =
    val root = S3FileStorage.rootOf(config)
    try keysUnder(s"$root${StoredFileUploads.KeyPrefix}/").map(_.map(_.drop(root.length)).toList)
    catch
      case e: S3Exception =>
        Left(S3FileStorage.failure(e, FileStorageBackend.CleanupError.Other(_, _)))
      case NonFatal(t) => Left(FileStorageBackend.unknownOutcome(t))

  final def url(file: StoredFileRef): String =
    S3FileStorage.url(config, file)

  private final def objectKey(file: StoredFileRef): String =
    S3FileStorage.keyOf(config, StoredFileRef.keyOf(file))

  // `prefix` is taken as-is against the bucket root, not under keyPrefix.
  private[marcel] final def wipePrefix(prefix: String): Either[String, Int] =
    try
      var deleted = 0
      val failures = scala.collection.mutable.ListBuffer.empty[String]
      keysUnder(prefix).left
        .map(_.toString)
        .map { keys =>
          keys.grouped(1000).foreach { batch =>
            val objs = batch.map(k => ObjectIdentifier.builder().key(k).build()).asJava
            // Inspect errors(): DeleteObjects can fail individual keys.
            val delResp = client.deleteObjects(
              DeleteObjectsRequest
                .builder()
                .bucket(config.bucket)
                .delete(Delete.builder().objects(objs).build())
                .build()
            )
            val failed = delResp.errors().asScala
            deleted += (batch.size - failed.size)
            failures ++= failed.map(e => s"${e.key()}: ${e.message()}")
          }
        }
        .flatMap(_ =>
          if failures.nonEmpty then
            Left(
              s"deleted $deleted object(s), ${failures.size} failed: ${failures.take(3).mkString("; ")}"
            )
          else Right(deleted)
        )
    catch case NonFatal(t) => Left(PortFailure.describe(t))

  private final def keysUnder(bucketPrefix: String): Either[PortFailure[Nothing], Vector[String]] =
    val request = ListObjectsV2Request.builder().bucket(config.bucket).prefix(bucketPrefix)
    @tailrec
    def pages(
        token: Option[String],
        listed: Vector[String]
    ): Either[PortFailure[Nothing], Vector[String]] =
      val response = client.listObjectsV2(token.fold(request)(request.continuationToken).build())
      val keys = listed ++ response.contents().asScala.map(_.key())
      if !Option(response.isTruncated).exists(_.booleanValue) then Right(keys)
      else
        Option(response.nextContinuationToken()) match
          case Some(next) => pages(Some(next), keys)
          case None =>
            Left(PortFailure.OutcomeUnknown("S3 cut the listing short without a continuation"))
    pages(None, Vector.empty)

object S3FileStorage:
  val EnvBucket = "MARCEL_S3_FILE_STORAGE_BUCKET"
  val EnvKeyPrefix = "MARCEL_S3_FILE_STORAGE_KEY_PREFIX"
  val EnvPublicBaseUrl = "MARCEL_S3_FILE_STORAGE_PUBLIC_BASE_URL"
  val EnvRegion = "MARCEL_S3_FILE_STORAGE_REGION"

  private val UntypedObjectTypes =
    Set(("application", "octet-stream"), ("binary", "octet-stream"))

  // Add only codes S3 returns for a request it did not carry out.
  private val NotCarriedOutCodes = Set("ConditionalRequestConflict", "OperationAborted")

  private def failure[E](error: S3Exception, refused: (String, String) => E): PortFailure[E] =
    val status = error.statusCode()
    val detail = s"S3 HTTP $status: ${error.getMessage}"
    val code = errorCode(error)
    if status == 429 || code.exists(NotCarriedOutCodes.contains) then PortFailure.NotSent(detail)
    else if status >= 400 && status < 500 then
      PortFailure.Known(refused(code.getOrElse(s"http_$status"), detail))
    else PortFailure.OutcomeUnknown(detail)

  private def errorCode(error: S3Exception): Option[String] =
    Option(error.awsErrorDetails()).flatMap(details => Option(details.errorCode()))

  private def encodeKey(key: String): String =
    key.split("/", -1).map(PercentEncoding.encode).mkString("/")

  private def keyOf(config: S3FileStorageConfig, logicalKey: String): String =
    s"${rootOf(config)}$logicalKey"

  private[marcel] def rootOf(config: S3FileStorageConfig): String =
    val prefix = config.keyPrefix.trim.stripPrefix("/").stripSuffix("/")
    if prefix.isEmpty then "" else s"$prefix/"

  private[marcel] def url(config: S3FileStorageConfig, file: StoredFileRef): String =
    val logicalKey = StoredFileRef.keyOf(file)
    config.publicBaseUrl match
      case Some(baseUrl) =>
        s"${baseUrl.stripSuffix("/")}/${encodeKey(keyOf(config, logicalKey))}"
      case None => StoredFileRoute.contentUrl(config.publicPrefix, logicalKey)

  def from(config: S3FileStorageConfig, region: String): S3FileStorage =
    // Pin the sync HTTP impl explicitly. The SDK auto-detects via ServiceLoader only when exactly
    // one impl is on the classpath; pinning avoids a boot-time failure if another (apache/netty)
    // ever arrives transitively.
    val builder = S3Client
      .builder()
      .httpClientBuilder(UrlConnectionHttpClient.builder())
      .region(Region.of(region))
    S3FileStorage(builder.build(), config)

  /** The S3 backend from the process environment; throws when `MARCEL_S3_FILE_STORAGE_BUCKET` is
    * unset or blank.
    */
  def fromEnv(): S3FileStorage =
    FileStorageEnv
      .parseS3(AppEnv.processEnv)
      .fold(
        message => throw new RuntimeException(message),
        selected => from(selected.config, selected.region)
      )

  def apply(client: S3Client, config: S3FileStorageConfig): S3FileStorage =
    new S3FileStorage(client, config)

/** Test fake: keeps stored files in memory and links them with the real route URL. */
final class InMemoryFileStorage(
    publicPrefix: String = LocalFileStorage.DefaultPublicPrefix
) extends FileStorageBackend:

  private val contentsByKey = ConcurrentHashMap[String, Array[Byte]]()

  def url(file: StoredFileRef): String =
    StoredFileRoute.contentUrl(publicPrefix, StoredFileRef.keyOf(file))

  override private[marcel] def put_!(
      file: StoredFileRef,
      bytes: Array[Byte],
      contentType: Option[MediaType],
      mode: FileStorageBackend.WriteMode
  )(using IdempotentWriteEffect): Either[PortFailure[FileStorageBackend.WriteError], Unit] =
    val key = StoredFileRef.keyOf(file)
    mode match
      case FileStorageBackend.WriteMode.Replace =>
        contentsByKey.put(key, bytes.clone()): Unit
        Right(())
      case FileStorageBackend.WriteMode.CreateNew =>
        Option(contentsByKey.putIfAbsent(key, bytes.clone())) match
          case Some(_) => Left(PortFailure.Known(FileStorageBackend.WriteError.AlreadyExists))
          case None => Right(())

  def read_!(file: StoredFileRef)(using
      ReadEffect
  ): Either[PortFailure[FileStorageError], Array[Byte]] =
    Option(contentsByKey.get(StoredFileRef.keyOf(file)))
      .map(_.clone())
      .toRight(PortFailure.Known(FileStorageError.NotFound))

  override private[marcel] def delete_!(file: StoredFileRef)(using
      IdempotentWriteEffect
  ): Either[PortFailure[FileStorageBackend.CleanupError], Unit] =
    contentsByKey.remove(StoredFileRef.keyOf(file)): Unit
    Right(())

  override private[marcel] def listUploads_!(using
      ReadEffect
  ): Either[PortFailure[FileStorageBackend.CleanupError], List[String]] =
    Right(storedKeys.filter(_.startsWith(s"${StoredFileUploads.KeyPrefix}/")))

  private[marcel] def storedKeys: List[String] =
    contentsByKey.keys.asScala.toList.sorted

  def bytesOf(file: StoredFileRef): Option[Vector[Byte]] =
    Option(contentsByKey.get(StoredFileRef.keyOf(file))).map(_.toVector)
