package marcel.test

import marcel.entity.StoredFileRef
import marcel.server.FileStorageEnv
import marcel.effects.TestOnlyEffectCapabilities.given

import marcel.effects.{
  FileStorageBackend,
  FileStorageError,
  InMemoryFileStorage,
  LocalFileStorage,
  PortFailure,
  S3FileStorage,
  S3FileStorageConfig
}
import marcel.effects.FileStorageBackend.{WriteError, WriteMode}
import munit.FunSuite
import org.http4s.MediaType
import software.amazon.awssdk.core.ResponseBytes
import software.amazon.awssdk.core.sync.RequestBody
import software.amazon.awssdk.services.s3.S3Client
import software.amazon.awssdk.awscore.exception.AwsErrorDetails
import software.amazon.awssdk.services.s3.model.{
  DeleteObjectRequest,
  DeleteObjectResponse,
  DeleteObjectsRequest,
  DeleteObjectsResponse,
  GetObjectRequest,
  GetObjectResponse,
  ListObjectsV2Request,
  ListObjectsV2Response,
  NoSuchKeyException,
  PutObjectRequest,
  PutObjectResponse,
  S3Exception,
  S3Object
}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import java.util.concurrent.atomic.AtomicReference
import scala.collection.concurrent.TrieMap
import scala.jdk.CollectionConverters.*

// Like the SDK, a put without a content type sends its body's octet-stream.
private[test] class StubS3Client(
    onPut: PutObjectRequest => PutObjectResponse = _ =>
      PutObjectResponse.builder().eTag("\"stub\"").build(),
    objects: Map[String, Array[Byte]] = Map.empty
) extends S3Client:
  var lastPut: Option[PutObjectRequest] = None
  private val written = TrieMap.empty[String, (Array[Byte], String)]
  override def serviceName(): String = "s3"
  override def close(): Unit = ()
  override def putObject(req: PutObjectRequest, body: RequestBody): PutObjectResponse =
    lastPut = Some(req)
    val response = onPut(req)
    val bytes = body.contentStreamProvider().newStream().readAllBytes()
    written.update(
      req.key(),
      (bytes, Option(req.contentType()).getOrElse(body.contentType()))
    )
    response
  override def getObjectAsBytes(req: GetObjectRequest): ResponseBytes[GetObjectResponse] =
    written.get(req.key()).orElse(objects.get(req.key()).map(_ -> StubS3Client.NoStoredType)) match
      case Some((bytes, contentType)) =>
        ResponseBytes.fromByteArray(
          GetObjectResponse.builder().contentType(contentType).build(),
          bytes
        )
      case None =>
        throw NoSuchKeyException.builder().statusCode(404).message("no such key").build()

private[test] object StubS3Client:
  private val NoStoredType = "binary/octet-stream"

  def refusing(status: Int, code: String): StubS3Client =
    val refusal = S3Exception
      .builder()
      .statusCode(status)
      .message(s"refused with $status")
      .awsErrorDetails(AwsErrorDetails.builder().errorCode(code).build())
      .build()
    new StubS3Client(_ => throw refusal):
      override def getObjectAsBytes(req: GetObjectRequest): ResponseBytes[GetObjectResponse] =
        throw refusal
      override def deleteObject(req: DeleteObjectRequest): DeleteObjectResponse = throw refusal

class FileStorageSpec extends FunSuite:

  private def put(
      storage: FileStorageBackend,
      key: String,
      bytes: Array[Byte],
      mode: WriteMode = WriteMode.Replace
  ): Either[PortFailure[WriteError], Unit] =
    storage.put_!(fileAt(key), bytes, None, mode)

  test("LocalFileStorage writes and reads user content under the user-content directory"):
    val root = Files.createTempDirectory("file-storage-spec-")
    val storage = LocalFileStorage(root)

    assertEquals(
      storage.put_!(fileAt("uploads/avatar.txt"), "hello".getBytes(UTF_8), None, WriteMode.Replace),
      Right(())
    )

    assertEquals(
      storage.url(fileAt("uploads/avatar.txt")),
      "/__marcel/files/content/uploads/avatar.txt"
    )
    assertEquals(
      Files.readString(root.resolve("user-content").resolve("uploads/avatar.txt")),
      "hello"
    )
    assertEquals(storage.readString_!(fileAt("uploads/avatar.txt")), Right("hello"))

  test("LocalFileStorage writes binary content"):
    val root = Files.createTempDirectory("file-storage-spec-")
    val storage = LocalFileStorage(root)

    assertEquals(put(storage, "uploads/avatar.png", Array[Byte](1, 2, 3)), Right(()))

    assertEquals(
      Files.readAllBytes(root.resolve("user-content/uploads/avatar.png")).toList,
      List[Byte](1, 2, 3)
    )
    assertEquals(
      storage.read_!(fileAt("uploads/avatar.png")).map(_.toList),
      Right(List[Byte](1, 2, 3))
    )

  test("LocalFileStorage honors WriteMode.CreateNew"):
    val storage = LocalFileStorage(Files.createTempDirectory("file-storage-spec-"))
    assertEquals(put(storage, "x.txt", Array[Byte](1)), Right(()))
    assertEquals(
      put(storage, "x.txt", Array[Byte](2), WriteMode.CreateNew),
      Left(PortFailure.Known(WriteError.AlreadyExists))
    )

  test("LocalFileStorage.delete_! removes a file"):
    val storage = LocalFileStorage(Files.createTempDirectory("file-storage-spec-"))
    assertEquals(put(storage, "x.txt", Array[Byte](1)), Right(()))
    assertEquals(storage.delete_!(fileAt("x.txt")), Right(()))
    assertEquals(
      storage.read_!(fileAt("x.txt")).left.toOption,
      Some(PortFailure.Known(FileStorageError.NotFound))
    )

  test("LocalFileStorage.delete_! removes an upload's directory once it holds no other file"):
    val root = Files.createTempDirectory("file-storage-spec-")
    val storage = LocalFileStorage(root)
    val upload = "marcel-uploads/0190a1b2-c3d4-7e5f-8a9b-0c1d2e3f4a5b"
    val directory = root.resolve(s"user-content/$upload")
    List("a.png", "b.png").foreach(name =>
      assertEquals(put(storage, s"$upload/$name", Array[Byte](1)), Right(()))
    )
    assertEquals(storage.delete_!(fileAt(s"$upload/a.png")), Right(()))
    assertEquals(
      Files.list(directory).toList.asScala.map(_.getFileName.toString).toList,
      List("b.png")
    )
    assertEquals(storage.delete_!(fileAt(s"$upload/b.png")), Right(()))
    assertEquals(Files.exists(directory), false)
    assertEquals(Files.isDirectory(root.resolve("user-content/marcel-uploads")), true)

  test("LocalFileStorage lists every file under the upload prefix and nothing beside it"):
    val storage = LocalFileStorage(Files.createTempDirectory("file-storage-spec-"))
    assertEquals(storage.listUploads_!, Right(Nil))
    List(
      "marcel-uploads/a.png",
      "marcel-uploads/0190a1b2-c3d4-7e5f-8a9b-0c1d2e3f4a5b/nota fiscal ç.png",
      "marcel-uploads-old/c.png",
      "d.png"
    )
      .foreach(key => assertEquals(put(storage, key, Array[Byte](1)), Right(()), key))
    assertEquals(
      storage.listUploads_!.map(_.sorted),
      Right(
        List(
          "marcel-uploads/0190a1b2-c3d4-7e5f-8a9b-0c1d2e3f4a5b/nota fiscal ç.png",
          "marcel-uploads/a.png"
        )
      )
    )

  test("S3FileStorage lists every page under the app's prefix as logical paths"):
    def page(key: String): ListObjectsV2Response.Builder =
      ListObjectsV2Response.builder().contents(S3Object.builder().key(key).build())
    val stub = new StubS3Client():
      override def listObjectsV2(request: ListObjectsV2Request): ListObjectsV2Response =
        assertEquals(request.prefix(), "app-1/marcel-uploads/")
        Option(request.continuationToken()) match
          case None =>
            page("app-1/marcel-uploads/1.png")
              .isTruncated(true)
              .nextContinuationToken("page-2")
              .build()
          case Some("page-2") =>
            page("app-1/marcel-uploads/0190a1b2-c3d4-7e5f-8a9b-0c1d2e3f4a5b/2.png")
              .isTruncated(false)
              .build()
          case Some(token) => fail(s"no page answers continuation token $token")
    val storage = S3FileStorage(stub, S3FileStorageConfig(bucket = "b", keyPrefix = "app-1"))
    assertEquals(
      storage.listUploads_!,
      Right(
        List("marcel-uploads/1.png", "marcel-uploads/0190a1b2-c3d4-7e5f-8a9b-0c1d2e3f4a5b/2.png")
      )
    )

  test("S3FileStorage.wipePrefix deletes the keys of every page, and nothing on a cut-short one"):
    def page(key: String): ListObjectsV2Response.Builder =
      ListObjectsV2Response.builder().contents(S3Object.builder().key(key).build())
    final class PagedBucket(lastPage: ListObjectsV2Response) extends StubS3Client():
      val deleted = AtomicReference(Vector.empty[String])
      override def listObjectsV2(request: ListObjectsV2Request): ListObjectsV2Response =
        assertEquals(request.prefix(), "app-1/")
        Option(request.continuationToken()) match
          case None => page("app-1/a.png").isTruncated(true).nextContinuationToken("page-2").build()
          case Some("page-2") => lastPage
          case Some(token) => fail(s"no page answers continuation token $token")
      override def deleteObjects(request: DeleteObjectsRequest): DeleteObjectsResponse =
        deleted.updateAndGet(_ ++ request.delete().objects().asScala.map(_.key())): Unit
        DeleteObjectsResponse.builder().build()
    val config = S3FileStorageConfig(bucket = "b")
    val complete = PagedBucket(page("app-1/b.png").isTruncated(false).build())
    val cutShort = PagedBucket(ListObjectsV2Response.builder().isTruncated(true).build())
    assertEquals(S3FileStorage(complete, config).wipePrefix("app-1/"), Right(2))
    assertEquals(complete.deleted.get, Vector("app-1/a.png", "app-1/b.png"))
    assert(S3FileStorage(cutShort, config).wipePrefix("app-1/").isLeft)
    assertEquals(cutShort.deleted.get, Vector.empty)

  test("S3FileStorage reports a refused or cut-short listing instead of a partial one"):
    val denied = S3Exception
      .builder()
      .statusCode(403)
      .message("denied")
      .awsErrorDetails(AwsErrorDetails.builder().errorCode("AccessDenied").build())
      .build()
    val refusing = new StubS3Client():
      override def listObjectsV2(request: ListObjectsV2Request): ListObjectsV2Response =
        throw denied
    val cutShort = new StubS3Client():
      override def listObjectsV2(request: ListObjectsV2Request): ListObjectsV2Response =
        ListObjectsV2Response.builder().isTruncated(true).build()
    val config = S3FileStorageConfig(bucket = "b", keyPrefix = "app-1")
    assertEquals(
      S3FileStorage(refusing, config).listUploads_!.left.map {
        case PortFailure.Known(FileStorageBackend.CleanupError.Other(code, _)) => code
        case other => other.toString
      },
      Left("AccessDenied")
    )
    assertEquals(
      S3FileStorage(cutShort, config).listUploads_!,
      Left(PortFailure.OutcomeUnknown("S3 cut the listing short without a continuation"))
    )

  test("every backend reads, writes and links a reference's key exactly as it is"):
    val spaced = fileAt(" receipt.pdf")
    val trimmed = fileAt("receipt.pdf")
    val root = Files.createTempDirectory("file-storage-spec-")
    val local = LocalFileStorage(root)
    assertEquals(put(local, " receipt.pdf", Array[Byte](1)), Right(()))
    assert(Files.isRegularFile(root.resolve("user-content/ receipt.pdf")))
    assertEquals(local.read_!(spaced).map(_.toList), Right(List[Byte](1)))
    assertEquals(local.read_!(trimmed), Left(PortFailure.Known(FileStorageError.NotFound)))
    val memory = InMemoryFileStorage()
    assertEquals(put(memory, " receipt.pdf", Array[Byte](2)), Right(()))
    assertEquals(memory.read_!(trimmed), Left(PortFailure.Known(FileStorageError.NotFound)))
    val bucket = StubS3Client(objects = Map("app-1/ receipt.pdf" -> Array[Byte](3)))
    val s3 = S3FileStorage(bucket, S3FileStorageConfig(bucket = "b", keyPrefix = "app-1"))
    assertEquals(s3.read_!(spaced).map(_.toList), Right(List[Byte](3)))
    assertEquals(put(s3, " receipt.pdf", Array[Byte](3)), Right(()))
    assertEquals(bucket.lastPut.map(_.key()), Some("app-1/ receipt.pdf"))
    assertEquals(
      List(local.url(spaced), memory.url(spaced), s3.url(spaced)),
      List.fill(3)("/__marcel/files/content/%20receipt.pdf")
    )

  test("S3FileStorage builds CDN URLs without touching the network"):
    val config = S3FileStorageConfig(
      bucket = "bucket-name",
      keyPrefix = "/apps/app-1/uploads/",
      publicBaseUrl = Some("https://cdn.example.com/user-content/")
    )

    assertEquals(
      S3FileStorage.url(config, fileAt("avatars/me pic.png")),
      "https://cdn.example.com/user-content/apps/app-1/uploads/avatars/me%20pic.png"
    )

  test("S3FileStorage.url falls back to the proxy serve-route when publicBaseUrl is unset"):
    // No publicBaseUrl (private bucket, proxy mode): the public link is the app's serve route
    // (<publicPrefix>/content/<logical-path>), NOT an s3:// URI. The internal keyPrefix stays out of
    // the URL so the link scheme is identical to LocalFileStorage.
    val config = S3FileStorageConfig(
      bucket = "bucket-name",
      keyPrefix = "app-1",
      publicPrefix = "/apps/app-1/__marcel/files"
    )

    assertEquals(
      S3FileStorage.url(config, fileAt("uploads/avatar.png")),
      "/apps/app-1/__marcel/files/content/uploads/avatar.png"
    )

  test("S3FileStorage.url returns the CDN url when publicBaseUrl is set"):
    val config = S3FileStorageConfig(
      bucket = "bucket-name",
      keyPrefix = "app-1",
      publicBaseUrl = Some("https://cdn.example.com/user-content/"),
      publicPrefix = "/apps/app-1/__marcel/files"
    )

    // With a CDN base url the link points straight at the object (keyPrefix included), not the proxy.
    assertEquals(
      S3FileStorage.url(config, fileAt("uploads/avatar.png")),
      "https://cdn.example.com/user-content/app-1/uploads/avatar.png"
    )

  test("S3FileStorage put_! sets If-None-Match only for CreateNew and prefixes the key"):
    val stub = StubS3Client(_ => PutObjectResponse.builder().eTag("\"abc\"").build())
    val storage = S3FileStorage(stub, S3FileStorageConfig(bucket = "b", keyPrefix = "p"))

    assertEquals(put(storage, "a/x.txt", Array[Byte](1)), Right(()))
    assertEquals(stub.lastPut.map(_.key()), Some("p/a/x.txt"))
    assertEquals(stub.lastPut.flatMap(r => Option(r.ifNoneMatch())), None)

    put(storage, "a/x.txt", Array[Byte](1), WriteMode.CreateNew): Unit
    assertEquals(stub.lastPut.flatMap(r => Option(r.ifNoneMatch())), Some("*"))

  test("S3FileStorage reads a file back with its stored type, else its name's type"):
    val stub = StubS3Client()
    val storage = S3FileStorage(stub, S3FileStorageConfig(bucket = "b", keyPrefix = "p"))
    val typed = fileAt("marcel-uploads/0190a1b2-c3d4-7e5f-8a9b-0c1d2e3f4a5b/scan.dat")
    val untypedPng = fileAt("legacy/photo.png")
    val untyped = fileAt("legacy/notes")
    storage.put_!(typed, Array[Byte](1, 2), Some(MediaType.image.webp), WriteMode.CreateNew): Unit
    assertEquals(stub.lastPut.map(_.contentType()), Some("image/webp"))
    storage.put_!(untypedPng, Array[Byte](3), None, WriteMode.CreateNew): Unit
    assertEquals(stub.lastPut.map(_.contentType()), Some(null))
    storage.put_!(untyped, Array[Byte](4), None, WriteMode.CreateNew): Unit
    def read(file: StoredFileRef) =
      storage.readStored_!(file).map(stored => (stored.bytes.toList, stored.mediaType))
    assertEquals(
      List(typed, untypedPng, untyped).map(read),
      List(
        Right((List[Byte](1, 2), MediaType.image.webp)),
        Right((List[Byte](3), MediaType.image.png)),
        Right((List[Byte](4), MediaType.application.`octet-stream`))
      )
    )
    assertEquals(storage.read_!(typed).map(_.toList), Right(List[Byte](1, 2)))

  test("S3FileStorage maps a conditional-write failure on CreateNew to an already-exists error"):
    val stub = StubS3Client(_ =>
      throw S3Exception.builder().statusCode(412).message(("precondition failed")).build()
    )
    val storage = S3FileStorage(stub, S3FileStorageConfig(bucket = "b"))

    assertEquals(
      put(storage, "x.txt", Array[Byte](1), WriteMode.CreateNew),
      Left(PortFailure.Known(WriteError.AlreadyExists))
    )

  private def s3Refusing(status: Int, code: String): S3FileStorage =
    S3FileStorage(StubS3Client.refusing(status, code), S3FileStorageConfig(bucket = "b"))

  private def assertNotSent(
      result: Either[PortFailure[?], ?],
      status: Int,
      clue: String
  ) =
    result match
      case Left(PortFailure.NotSent(detail)) =>
        assert(detail.startsWith(s"S3 HTTP $status: refused with $status"), s"$clue: $detail")
      case other => fail(s"$clue: expected NotSent, got $other")

  private def assertRefusedAs(result: Either[PortFailure[WriteError], ?], code: String) =
    result match
      case Left(PortFailure.Known(WriteError.Other(`code`, message))) =>
        assert(message.startsWith("S3 HTTP"), message)
      case other => fail(s"expected Known(Other($code, ...)), got $other")

  test("S3FileStorage reports a 412 on a Replace write as S3's refusal, not already-exists"):
    assertRefusedAs(
      put(s3Refusing(412, "PreconditionFailed"), "x.txt", Array[Byte](1)),
      "PreconditionFailed"
    )

  test("S3FileStorage reports a conflict S3 did not carry out as NotSent on every operation"):
    for
      code <- List("ConditionalRequestConflict", "OperationAborted")
      mode <- List(WriteMode.CreateNew, WriteMode.Replace)
    do
      assertNotSent(
        put(s3Refusing(409, code), "x.txt", Array[Byte](1), mode),
        409,
        s"$code $mode"
      )
    assertNotSent(s3Refusing(409, "OperationAborted").read_!(fileAt("x.txt")), 409, "read")
    assertNotSent(s3Refusing(409, "OperationAborted").delete_!(fileAt("x.txt")), 409, "delete")

  test("S3FileStorage reports any other 409 on CreateNew as S3's refusal, not already-exists"):
    assertRefusedAs(
      put(s3Refusing(409, "InvalidBucketState"), "x.txt", Array[Byte](1), WriteMode.CreateNew),
      "InvalidBucketState"
    )

  private val refusedWith403 =
    "S3 HTTP 403: refused with 403 (Service: null, Status Code: 403, Request ID: null)"

  test("S3FileStorage reports a 403 AccessDenied on put and delete as S3's refusal"):
    val storage = s3Refusing(403, "AccessDenied")
    assertEquals(
      put(storage, "x.txt", Array[Byte](1)),
      Left(PortFailure.Known(WriteError.Other("AccessDenied", refusedWith403)))
    )
    assertEquals(
      storage.delete_!(fileAt("x.txt")),
      Left(PortFailure.Known(FileStorageBackend.CleanupError.Other("AccessDenied", refusedWith403)))
    )

  test("S3FileStorage reads a 403 AccessDenied as NotFound"):
    assertEquals(
      s3Refusing(403, "AccessDenied").read_!(fileAt("missing.txt")),
      Left(PortFailure.Known(FileStorageError.NotFound))
    )

  test("S3FileStorage reports a read's 403 with any other code as S3's refusal"):
    assertEquals(
      s3Refusing(403, "SignatureDoesNotMatch").read_!(fileAt("x.txt")),
      Left(PortFailure.Known(FileStorageError.Other("SignatureDoesNotMatch", refusedWith403)))
    )

  test("S3FileStorage names a 4xx refusal that carries no S3 error code by its HTTP status"):
    val refusal = S3Exception.builder().statusCode(403).message("refused with 403").build()
    val storage = S3FileStorage(StubS3Client(_ => throw refusal), S3FileStorageConfig(bucket = "b"))
    assertRefusedAs(put(storage, "x.txt", Array[Byte](1)), "http_403")

  test("S3FileStorage reports throttling as never sent and a 5xx as an unknown outcome"):
    assertNotSent(
      put(s3Refusing(429, "SlowDown"), "x.txt", Array[Byte](1)),
      429,
      "throttled"
    )
    put(s3Refusing(500, "InternalError"), "x.txt", Array[Byte](1)) match
      case Left(PortFailure.OutcomeUnknown(detail)) => assert(detail.contains("500"), detail)
      case other => fail(s"expected OutcomeUnknown, got $other")

  test("S3FileStorage reports a missing object as NotFound"):
    val storage = S3FileStorage(StubS3Client(), S3FileStorageConfig(bucket = "b"))
    assertEquals(
      storage.read_!(fileAt("missing.txt")).left.toOption,
      Some(PortFailure.Known(FileStorageError.NotFound))
    )

  // FileStorageEnv.parse is the single env-selection point behind both the `CommandPorts()`
  // default (`FileStorage.fromEnv()`) and AppRunner's parsed config. Driven via an explicit env
  // map (process env is not settable in-test).

  test("selection falls back to a temp-dir LocalFileStorage when no env is set"):
    val storage = FileStorageBackend.from(FileStorageEnv.parse(Map.empty))
    assert(storage.isInstanceOf[LocalFileStorage], storage.getClass.getName)
    // SAFE default must never throw and must root under java.io.tmpdir/marcel-files.
    val expectedRoot = java.nio.file.Path
      .of(System.getProperty("java.io.tmpdir"))
      .resolve("marcel-files")
    val dest = storage.asInstanceOf[LocalFileStorage].destination(fileAt("x.txt"))
    assert(dest.startsWith(expectedRoot), s"$dest not under $expectedRoot")

  test("selection uses MARCEL_FILE_STORAGE_ROOT when set (and no S3 bucket)"):
    val root = Files.createTempDirectory("file-storage-select-")
    val storage =
      FileStorageBackend.from(FileStorageEnv.parse(Map(LocalFileStorage.EnvRoot -> root.toString)))
    assert(storage.isInstanceOf[LocalFileStorage], storage.getClass.getName)
    val dest = storage.asInstanceOf[LocalFileStorage].destination(fileAt("x.txt"))
    assert(dest.startsWith(root.resolve("user-content")), s"$dest not under $root")

  test("selection picks S3 when the bucket var is set (bucket wins over root)"):
    val storage = FileStorageBackend.from(
      FileStorageEnv.parse(
        Map(
          S3FileStorage.EnvBucket -> "fleet-bucket",
          LocalFileStorage.EnvRoot -> "/ignored"
        )
      )
    )
    assert(storage.isInstanceOf[S3FileStorage], storage.getClass.getName)

  test("S3 branch reads publicPrefix from the injected map (not sys.env)"):
    // Guards the parser's purity: every env field, publicPrefix included, must come from the
    // injected map so the serve-route URL is correct under a synthetic env.
    val storage = FileStorageBackend.from(
      FileStorageEnv.parse(
        Map(
          S3FileStorage.EnvBucket -> "fleet-bucket",
          LocalFileStorage.EnvPublicPrefix -> "/apps/app-1/__marcel/files"
        )
      )
    )
    assertEquals(
      storage.url(fileAt("uploads/x.png")),
      "/apps/app-1/__marcel/files/content/uploads/x.png"
    )

class InMemoryFileStorageSpec extends FunSuite:

  private def put(
      storage: InMemoryFileStorage,
      key: String,
      text: String,
      mode: WriteMode = WriteMode.Replace
  ): Either[PortFailure[WriteError], Unit] =
    storage.put_!(fileAt(key), text.getBytes(UTF_8), None, mode)

  test("put_! then read_! and bytesOf round-trip the bytes under the file's key"):
    val storage = new InMemoryFileStorage
    assertEquals(put(storage, "uploads/doc.txt", "payload"), Right(()))
    assertEquals(storage.readString_!(fileAt("uploads/doc.txt")), Right("payload"))
    assertEquals(
      storage.bytesOf(fileAt("uploads/doc.txt")),
      Some("payload".getBytes(UTF_8).toVector)
    )
    assertEquals(storage.storedKeys, List("uploads/doc.txt"))

  test("read_! of a file nothing wrote answers not-found, never a throw"):
    assertEquals(
      new InMemoryFileStorage().read_!(fileAt("missing.txt")).left.toOption,
      Some(PortFailure.Known(FileStorageError.NotFound))
    )
    assertEquals(new InMemoryFileStorage().bytesOf(fileAt("missing.txt")), None)

  test("CreateNew refuses a key that already exists; Replace overwrites it"):
    val storage = new InMemoryFileStorage
    assertEquals(put(storage, "a.txt", "one"), Right(()))
    assertEquals(
      put(storage, "a.txt", "two", WriteMode.CreateNew),
      Left(PortFailure.Known(WriteError.AlreadyExists))
    )
    assertEquals(put(storage, "a.txt", "two"), Right(()))
    assertEquals(storage.readString_!(fileAt("a.txt")), Right("two"))

  test("CreateNew is atomic under contention: exactly one of the racing writers wins"):
    val storage = new InMemoryFileStorage
    val startGate = new java.util.concurrent.CountDownLatch(1)
    val successes = new java.util.concurrent.atomic.AtomicInteger(0)
    val writers = (1 to 8).map { writerIndex =>
      new Thread(() =>
        startGate.await()
        val outcome = put(storage, "race.txt", s"writer-$writerIndex", WriteMode.CreateNew)
        if outcome.isRight then successes.incrementAndGet(): Unit
      )
    }
    writers.foreach(_.start())
    startGate.countDown()
    writers.foreach(_.join())
    assertEquals(successes.get(), 1)
    assertEquals(storage.storedKeys, List("race.txt"))

  test("delete_! removes the file and is idempotent for one that is already gone"):
    val storage = new InMemoryFileStorage
    assertEquals(put(storage, "a.txt", "one"), Right(()))
    assertEquals(storage.delete_!(fileAt("a.txt")), Right(()))
    assertEquals(storage.delete_!(fileAt("a.txt")), Right(()))
    assertEquals(storage.storedKeys, Nil)

  test("listUploads_! answers the keys under the upload prefix and nothing beside it"):
    val storage = new InMemoryFileStorage
    List(
      "marcel-uploads/0190a1b2-c3d4-7e5f-8a9b-0c1d2e3f4a5b/b.png",
      "marcel-uploads/a.png",
      "marcel-uploads-old/c.png"
    ).foreach(key => assertEquals(put(storage, key, "x"), Right(()), key))
    assertEquals(
      storage.listUploads_!,
      Right(
        List("marcel-uploads/0190a1b2-c3d4-7e5f-8a9b-0c1d2e3f4a5b/b.png", "marcel-uploads/a.png")
      )
    )

  test("url uses the same public prefix shape the local backend serves"):
    assertEquals(
      new InMemoryFileStorage().url(fileAt("uploads/x.png")),
      "/__marcel/files/content/uploads/x.png"
    )

  test("stored bytes are copied, so a caller mutating its array cannot rewrite the store"):
    val storage = new InMemoryFileStorage
    val bytes = "one".getBytes(UTF_8)
    assertEquals(storage.put_!(fileAt("a.txt"), bytes, None, WriteMode.Replace), Right(()))
    bytes(0) = 'X'.toByte
    assertEquals(storage.readString_!(fileAt("a.txt")), Right("one"))
