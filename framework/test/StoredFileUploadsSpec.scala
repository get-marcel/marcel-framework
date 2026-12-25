package marcel.test

import cats.effect.IO
import io.circe.Json
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.handlers.*
import marcel.effects.{
  IdempotentWriteEffect,
  InMemoryFileStorage,
  PortFailure,
  ReadEffect,
  S3FileStorage,
  S3FileStorageConfig,
  TestOnlyEffectCapabilities
}
import marcel.effects.FileStorageBackend.{WriteError, WriteMode}
import marcel.runtime.files.StoredFileUploads
import munit.CatsEffectSuite
import org.http4s.MediaType

import java.time.Instant
import java.util.UUID
import java.util.concurrent.atomic.AtomicInteger

class StoredFileUploadsSpec extends CatsEffectSuite:

  private val profile = EntityName("profile")
  private val fileFields = StoredFileUploads.FileFields.of(
    List(
      EntityDef[Json](
        name = profile,
        fields = Map(
          "avatar" -> FieldDef.File(required = false),
          "note" -> FieldDef.Str(required = false)
        )
      )
    )
  )
  private val png = FileContent("avatar.png", Some("image/png"), Vector[Byte](1, 2, 3))
  private val pdf = FileContent("nota", Some("application/pdf"), Vector[Byte](4, 5))

  private def avatarDraft(file: StoredFileRef): EventDraft =
    EventDraft.EntityCreated(profile, Map("avatar" -> Json.fromString(StoredFileRef.keyOf(file))))

  private def declared(ledger: StoredFileUploads.Ledger, contents: FileContent*): List[FileUpload] =
    ledger
      .evaluate(contents.toList.map(StoredFileRef.upload))(_ => Nil)
      .fold(refusal => fail(s"expected the declarations, got $refusal"), identity)

  private def withLedger[A](use: StoredFileUploads.Ledger => IO[A]): IO[A] =
    StoredFileUploads.Ledger.scoped(StoredFileUploads.InFlight(), fileFields)(use)

  private def inLedger[A](use: StoredFileUploads.Ledger => A): A =
    withLedger(ledger => IO(use(ledger))).unsafeRunSync()(using munitIORuntime)

  private def keyOf(content: FileContent): String =
    StoredFileRef.keyOf(inLedger(declared(_, content)).head.file)

  private def errorCode(result: Either[StoredFileUploads.Refusal, ?]): String =
    result.fold(
      refusal => OperationError.code(refusal.toOperationError),
      value => fail(s"expected a refusal, got $value")
    )

  private def written(
      result: Either[StoredFileUploads.Refusal, List[EventDraft]]
  ): List[EventDraft] =
    result.fold(failure => fail(s"expected the uploads to be written, got $failure"), identity)

  private def avatarBatch(upload: FileUpload): List[EventDraft] =
    List(upload.draft, avatarDraft(upload.file))

  test("an upload's key is a UUIDv7 directory under the upload prefix holding its file name"):
    val key = keyOf(png)
    val (prefix, id, name) = key.split('/') match
      case Array(prefix, id, name) => (prefix, id, name)
      case _ => fail(s"not a three-segment key: $key")
    assertEquals((prefix, name), ("marcel-uploads", "avatar.png"))
    assertEquals(UUID.fromString(id).version(), 7)
    assertNotEquals(keyOf(png), key)

  test("the key keeps the declared type's extension for any known type"):
    assert(keyOf(pdf).endsWith("/nota.pdf"), keyOf(pdf))
    List(
      FileContent("logo.svg", Some("image/svg+xml"), Vector.empty),
      FileContent("x", Some("text/html"), Vector.empty),
      FileContent(
        "x",
        Some("application/vnd.openxmlformats-officedocument.wordprocessingml.document"),
        Vector.empty
      ),
      FileContent("x", Some("application/zip"), Vector.empty)
    ).foreach { content =>
      val extension = keyOf(content).split('.').last
      assertEquals(
        MediaType.forExtension(extension).map(found => s"${found.mainType}/${found.subType}"),
        content.mediaType,
        content.toString
      )
    }

  private val names = List(
    FileContent("avatar.png", Some("image/png"), Vector.empty) -> "avatar.png",
    FileContent("nota fiscal 2026.pdf", Some("application/pdf"), Vector.empty) ->
      "nota fiscal 2026.pdf",
    FileContent("Relatório (final)_v2-b.txt", None, Vector.empty) -> "Relatório (final)_v2-b.txt",
    FileContent("Ac\u0327a\u0303o.txt", None, Vector.empty) -> "A\u00e7\u00e3o.txt",
    FileContent("../../etc/passwd", None, Vector.empty) -> "etcpasswd",
    FileContent("C:\\fotos\\ana.jpg", Some("image/jpeg"), Vector.empty) -> "Cfotosana.jpg",
    FileContent("50% off #1.png", None, Vector.empty) -> "50 off 1.png",
    FileContent("tab\tand\u0000nul.txt", None, Vector.empty) -> "tabandnul.txt",
    FileContent("  .env  ", None, Vector.empty) -> "env",
    FileContent("..", None, Vector.empty) -> "file",
    FileContent(".", Some("application/pdf"), Vector.empty) -> "file.pdf",
    FileContent("", Some("image/png"), Vector.empty) -> "file.png",
    FileContent("%#?", None, Vector.empty) -> "file",
    FileContent("relatorio", Some("application/pdf"), Vector.empty) -> "relatorio.pdf",
    FileContent("Scan.JPG", Some("image/jpeg"), Vector.empty) -> "Scan.JPG",
    FileContent("photo.jpg", Some("image/png"), Vector.empty) -> "photo.jpg",
    FileContent("notas.final", Some("application/pdf"), Vector.empty) -> "notas.final.pdf",
    FileContent("notes.txt", Some("not a type"), Vector.empty) -> "notes.txt",
    FileContent("data.parquet", None, Vector.empty) -> "data.parquet",
    FileContent("scan", Some("application/x-unregistered"), Vector.empty) -> "scan",
    FileContent("a" * 200 + ".pdf", Some("application/pdf"), Vector.empty) -> ("a" * 124 + ".pdf"),
    FileContent("ç" * 100 + ".png", None, Vector.empty) -> ("ç" * 62 + ".png"),
    FileContent("b" * 100 + " " + "c" * 100, None, Vector.empty) -> ("b" * 100 + " " + "c" * 27),
    FileContent("d" * 127 + " e", None, Vector.empty) -> ("d" * 127),
    FileContent("f" * 120 + ".g" + "h" * 20, None, Vector.empty) -> ("f" * 120 + ".g" + "h" * 6),
    FileContent("e#\u0301.txt", None, Vector.empty) -> "\u00e9.txt",
    FileContent("A#\u030A.txt", None, Vector.empty) -> "\u00c5.txt",
    FileContent("\u1100#\u1161.txt", None, Vector.empty) -> "\uac00.txt",
    FileContent("a\u200Db.txt", None, Vector.empty) -> "ab.txt",
    FileContent("a" * 123 + "q\u0301.txt", None, Vector.empty) -> ("a" * 123 + ".txt"),
    FileContent("x" + "\u0301" * 100 + ".txt", None, Vector.empty) -> "file.txt",
    FileContent("gravacao.wav", Some("audio/wav"), Vector.empty) -> "gravacao.wav",
    FileContent("dados.xml", Some("text/xml"), Vector.empty) -> "dados.xml",
    FileContent("arquivo.zip", Some("application/octet-stream"), Vector.empty) -> "arquivo.zip",
    FileContent("dados", Some("application/octet-stream"), Vector.empty) -> "dados",
    FileContent("vendas.csv", Some("application/vnd.ms-excel"), Vector.empty) -> "vendas.csv"
  )

  private def nameOf(content: FileContent): String =
    StoredFileUploads.UploadKey.Name.of(content).toString

  test("an upload's file name keeps a recognisable name and drops what a key cannot hold"):
    assertEquals(
      names.map((content, _) => nameOf(content)),
      names.map((_, name) => name)
    )

  private def assertNameRoundTrips(content: FileContent): Unit =
    val name = StoredFileUploads.UploadKey.Name.of(content)
    assertEquals(nameOf(content.copy(fileName = name.toString)), name.toString, content.toString)
    val minted = StoredFileUploads.UploadKey.minted(name)
    assertEquals(StoredFileUploads.UploadKey.parse(minted.path), Some(minted), content.toString)

  test("a file name maps to itself, and a key minted with it parses back"):
    names.foreach((content, _) => assertNameRoundTrips(content))

  test("any file name, however it mixes marks, dropped characters and length, round-trips"):
    val alphabet = Vector("e", "A", " ", ".", "#", "\u0301", "\u030A", "\u0327", "\u200D") ++
      Vector("\u1100", "\u1161", "\u11A8", "\u212B", "\u0344", "\u00e7", "\uD83D\uDE00", "-")
    val types = Vector(None, Some("image/png"), Some("application/pdf"), Some("text/xml"))
    val short = (1 to 3).iterator.flatMap(length =>
      Iterator
        .fill(length)(alphabet)
        .foldLeft(Iterator(""))((prefixes, letters) =>
          prefixes.flatMap(prefix => letters.iterator.map(prefix + _))
        )
    )
    val random = scala.util.Random(528)
    val long = Iterator.fill(400)(
      Iterator.fill(60 + random.nextInt(140))(alphabet(random.nextInt(alphabet.size))).mkString
    )
    val everyCodePoint = Iterator
      .range(0, Character.MAX_CODE_POINT + 1)
      .filter(Character.isDefined)
      .map(codePoint => s"e${Character.toString(codePoint)}\u0301.txt")
    (short ++ long ++ everyCodePoint).zipWithIndex.foreach((fileName, index) =>
      assertNameRoundTrips(FileContent(fileName, types(index % types.size), Vector.empty))
    )

  test("an upload key parses back from its path and dates itself by its UUIDv7"):
    val key = keyOf(png)
    val parsed = StoredFileUploads.UploadKey.parse(key)
    assertEquals(parsed.map(found => (found.path, found.name.toString)), Some((key, "avatar.png")))
    val dated = StoredFileUploads.UploadKey.parse(
      "marcel-uploads/0190a1b2-c3d4-7e5f-8a9b-0c1d2e3f4a5b/nota fiscal.pdf"
    )
    assertEquals(dated.map(_.uploadedAt), Some(Instant.ofEpochMilli(0x0190a1b2c3d4L)))

  test("a path that is not exactly an upload key does not parse"):
    val id = "0190a1b2-c3d4-7e5f-8a9b-0c1d2e3f4a5b"
    List(
      s"other/$id/photo.png",
      s"marcel-uploads-old/$id/photo.png",
      s"marcel-uploads/$id.png",
      s"marcel-uploads/$id",
      s"marcel-uploads/$id/",
      s"marcel-uploads/$id/nested/photo.png",
      s"marcel-uploads/${id.toUpperCase}/photo.png",
      s"marcel-uploads/$id/.photo.png.123.tmp",
      s"marcel-uploads/$id/photo #1.png",
      s"marcel-uploads/$id/photo.png ",
      s"marcel-uploads/$id/Ac\u0327a\u0303o.txt",
      s"marcel-uploads/$id/${"a" * 129}",
      "marcel-uploads/0190a1b2-c3d4-7e5f-0a9b-0c1d2e3f4a5b/photo.png",
      s"marcel-uploads/${UUID.randomUUID()}/photo.png",
      "marcel-uploads/photo.png",
      "marcel-uploads/"
    ).foreach(path => assertEquals(StoredFileUploads.UploadKey.parse(path), None, path))

  test("upload outside a handler evaluation throws"):
    val thrown = intercept[IllegalStateException](StoredFileRef.upload(png))
    assert(thrown.getMessage.contains("StoredFileRef.upload runs only while"), thrown.getMessage)

  test("perform writes each upload at its key and returns the batch without upload drafts"):
    val storage = new InMemoryFileStorage
    withLedger { ledger =>
      val uploads = declared(ledger, png, pdf)
      ledger.perform(uploads.flatMap(avatarBatch), Some(storage)).map { result =>
        assertEquals(written(result), uploads.map(upload => avatarDraft(upload.file)))
        assertEquals(
          uploads.map(upload => storage.bytesOf(upload.file)),
          List(Some(png.bytes), Some(pdf.bytes))
        )
      }
    }

  test("a batch without uploads is left as it is and writes nothing"):
    val storage = new InMemoryFileStorage
    val drafts = List(
      EventDraft.EntityCreated(profile, Map("note" -> Json.fromString(keyOf(png))))
    )
    withLedger(_.perform(drafts, Some(storage))).map { result =>
      assertEquals(written(result), drafts)
      assertEquals(storage.storedKeys, Nil)
    }

  test("a re-evaluation reuses the earlier evaluation's key and rewrites its own file"):
    val storage = new InMemoryFileStorage
    withLedger { ledger =>
      val earlier = declared(ledger, png).head
      for
        _ <- ledger.perform(avatarBatch(earlier), Some(storage))
        later = declared(ledger, png.copy(bytes = Vector[Byte](7))).head
        second <- ledger.perform(avatarBatch(later), Some(storage))
      yield
        assertEquals(later.file, earlier.file)
        assertEquals(written(second), List(avatarDraft(earlier.file)))
        assertEquals(storage.storedKeys, List(StoredFileRef.keyOf(earlier.file)))
        assertEquals(storage.bytesOf(earlier.file), Some(Vector[Byte](7)))
    }

  test("a re-evaluation that changes only the declared type rewrites the file with that type"):
    val storage = S3FileStorage(StubS3Client(), S3FileStorageConfig(bucket = "b"))
    val latin = FileContent("notes.txt", Some("text/plain; charset=iso-8859-1"), Vector[Byte](104))
    withLedger { ledger =>
      val earlier = declared(ledger, latin).head
      for
        _ <- ledger.perform(avatarBatch(earlier), Some(storage))
        later = declared(ledger, latin.copy(mediaType = Some("text/plain; charset=utf-8"))).head
        _ <- ledger.perform(avatarBatch(later), Some(storage))
      yield
        given ReadEffect = TestOnlyEffectCapabilities.readEffect
        assertEquals(later.file, earlier.file)
        assertEquals(
          storage.readStored_!(later.file).map(_.mediaType),
          Right(MediaType.text.plain.withExtensions(Map("charset" -> "utf-8")))
        )
    }

  test("a re-evaluation whose upload changes its file name takes a new key"):
    val (earlier, later) = inLedger(ledger =>
      (
        declared(ledger, FileContent("a.jpg", Some("image/jpeg"), Vector[Byte](1))).head,
        declared(ledger, png).head
      )
    )
    assertNotEquals(later.file, earlier.file)
    assert(StoredFileRef.keyOf(later.file).endsWith("/avatar.png"))

  test("a first write never replaces a file already stored at the key"):
    val storage = new InMemoryFileStorage
    val upload = inLedger(declared(_, png)).head
    given IdempotentWriteEffect = TestOnlyEffectCapabilities.idempotentWrite
    for
      _ <- IO(storage.put_!(upload.file, Array[Byte](9), None, WriteMode.Replace))
      result <- withLedger(_.perform(avatarBatch(upload), Some(storage)))
    yield
      assertEquals(errorCode(result), FrameworkErrors.FileUploadFailed)
      assertEquals(storage.bytesOf(upload.file), Some(Vector[Byte](9)))

  test("a batch returning an upload another evaluation declared is refused"):
    val other = inLedger(declared(_, png)).head
    val result = inLedger(_.evaluate(avatarBatch(other))(identity))
    assertEquals(errorCode(result), FrameworkErrors.FileUploadNotPerformed)

  test("a batch storing a declared file without its upload draft is refused"):
    val result = inLedger(_.evaluate {
      val avatar = StoredFileRef.upload(png)
      List(avatarDraft(avatar.file))
    }(identity))
    assertEquals(errorCode(result), FrameworkErrors.FileUploadNotPerformed)

  test("a batch that stores a declared file in no entity file field is refused"):
    def refused(keep: StoredFileRef => EventDraft) =
      errorCode(inLedger(_.evaluate {
        val avatar = StoredFileRef.upload(png)
        List(avatar.draft, keep(avatar.file))
      }(identity)))
    val key = (file: StoredFileRef) => Json.fromString(StoredFileRef.keyOf(file))
    assertEquals(
      List(
        refused(file => EventDraft.EntityCreated(profile, Map("note" -> key(file)))),
        refused(file => EventDraft.AppEventProduced("shared", key(file), Nil)),
        refused(file => EventDraft.DelayedEmissionAfter(List(avatarDraft(file)), delayMs = 1L))
      ),
      List.fill(3)(FrameworkErrors.FileUploadNotPerformed)
    )
    val updated = inLedger(_.evaluate {
      val avatar = StoredFileRef.upload(png)
      List(
        avatar.draft,
        EventDraft.FieldUpdated(profile, Ref("p-1"), Map("avatar" -> key(avatar.file)))
      )
    }(identity))
    assert(updated.isRight, s"a field update storing the file is accepted: $updated")

  test("an upload nested in a scheduled batch is refused"):
    val result = inLedger(_.evaluate {
      val avatar = StoredFileRef.upload(png)
      List(EventDraft.DelayedEmissionAfter(avatarBatch(avatar), delayMs = 1L))
    }(identity))
    assertEquals(errorCode(result), FrameworkErrors.FileUploadNotPerformed)

  test("an evaluation that declares an upload and returns no batch is accepted"):
    val result = inLedger(_.evaluate {
      val _ = StoredFileRef.upload(png)
      "rejected"
    }(_ => Nil))
    assertEquals(result, Right("rejected"))

  test("perform refuses with FILE_STORAGE_MISSING when the app has no file storage"):
    withLedger(ledger => ledger.perform(avatarBatch(declared(ledger, png).head), None))
      .map(result => assertEquals(errorCode(result), FrameworkErrors.FileStorageMissing))

  test("perform refuses with FILE_UPLOAD_FAILED and the backend's detail after three tries"):
    val storage = FlakyStorage(PortFailure.NotSent("offline"), failures = 3)
    withLedger(ledger => ledger.perform(avatarBatch(declared(ledger, png).head), Some(storage)))
      .map { result =>
        assertEquals(errorCode(result), FrameworkErrors.FileUploadFailed)
        assertEquals(
          result.left.toOption.flatMap(refusal => OperationError.detail(refusal.toOperationError)),
          Some("NotSent(offline)")
        )
        assertEquals(storage.puts.get(), 3)
      }

  test("perform retries a write that may succeed and stores the file on a later try"):
    val storage = FlakyStorage(PortFailure.OutcomeUnknown("timeout"), failures = 2)
    withLedger { ledger =>
      val upload = declared(ledger, png).head
      ledger.perform(avatarBatch(upload), Some(storage)).map { result =>
        assertEquals(written(result), List(avatarDraft(upload.file)))
        assertEquals(
          (storage.puts.get(), storage.bytesOf(upload.file)),
          (3, Some(png.bytes))
        )
      }
    }

  test("perform does not retry a write the backend refused for good"):
    val storage = FlakyStorage(PortFailure.Known(WriteError.AlreadyExists), failures = 1)
    withLedger(ledger => ledger.perform(avatarBatch(declared(ledger, png).head), Some(storage)))
      .map { result =>
        assertEquals(errorCode(result), FrameworkErrors.FileUploadFailed)
        assertEquals(storage.puts.get(), 1)
      }

  test("committable strips uploads only when the ledger wrote each with the same bytes"):
    val storage = new InMemoryFileStorage
    withLedger { ledger =>
      val earlier = declared(ledger, png).head
      for _ <- ledger.perform(avatarBatch(earlier), Some(storage))
      yield
        assertEquals(
          ledger.committable(avatarBatch(earlier)),
          Some(List(avatarDraft(earlier.file)))
        )
        val changed = declared(ledger, png.copy(bytes = Vector[Byte](9))).head
        assertEquals(ledger.committable(avatarBatch(changed)), None)
    }

  private def lockedRound(
      ledger: StoredFileUploads.Ledger,
      upload: FileUpload
  ): StoredFileUploads.LockedRound[Either[StoredFileUploads.Refusal, List[EventDraft]]] =
    ledger.committable(avatarBatch(upload)) match
      case Some(committed) => StoredFileUploads.LockedRound.Done(Right(committed))
      case None =>
        StoredFileUploads.LockedRound.Unwritten(
          avatarBatch(upload),
          refusal => IO.pure(Left(refusal))
        )

  test("converge writes a locked round's unwritten uploads between rounds until it commits"):
    val storage = new InMemoryFileStorage
    withLedger { ledger =>
      val locked = IO(lockedRound(ledger, declared(ledger, png).head))
      ledger.converge(Some(storage))(locked)
    }.map { result =>
      val committed = result.fold(refusal => fail(s"expected a commit, got $refusal"), identity)
      val keys = committed.collect { case EventDraft.EntityCreated(_, data, _) => data("avatar") }
      assertEquals(keys.flatMap(_.asString), storage.storedKeys)
    }

  test("converge gives up with FILE_UPLOAD_CONFLICT when every locked round changes its bytes"):
    val storage = new InMemoryFileStorage
    val rounds = AtomicInteger(0)
    withLedger { ledger =>
      val locked = IO {
        val bytes = Vector(rounds.incrementAndGet().toByte)
        lockedRound(ledger, declared(ledger, png.copy(bytes = bytes)).head)
      }
      ledger.converge(Some(storage))(locked)
    }.map { result =>
      assertEquals(result, Left(StoredFileUploads.Refusal.Conflict))
      assertEquals(storage.storedKeys.size, 1, "every round rewrites the one key it owns")
    }

  test("unperformedErrors names an upload that reaches an append, and nothing else"):
    val uploaded = inLedger(declared(_, png)).head
    List(
      List(uploaded.draft),
      List(EventDraft.DelayedEmissionAfter(List(uploaded.draft), delayMs = 1L))
    ).foreach { drafts =>
      assertEquals(
        StoredFileUploads.unperformedErrors(drafts).map(OperationError.code(_)),
        List(FrameworkErrors.FileUploadNotPerformed),
        drafts.toString
      )
    }
    assertEquals(StoredFileUploads.unperformedErrors(List(avatarDraft(uploaded.file))), Nil)

  test("a command args type that carries a StoredFileRef anywhere does not compile"):
    List(
      compiletime.testing.typeCheckErrors(
        "summon[marcel.codec.SensitiveArgFields[StoredFileUploadsSpec.ArgsWithFiles]]"
      ),
      compiletime.testing.typeCheckErrors(
        "summon[marcel.codec.SensitiveArgFields[StoredFileUploadsSpec.ArgsWithEnum]]"
      ),
      compiletime.testing.typeCheckErrors(
        "summon[marcel.codec.SensitiveArgFields[StoredFileUploadsSpec.ArgsWithSealed]]"
      ),
      compiletime.testing.typeCheckErrors(
        "summon[marcel.codec.SensitiveArgFields[StoredFileUploadsSpec.SumArgs]]"
      ),
      compiletime.testing.typeCheckErrors(
        "summon[marcel.codec.SensitiveArgFields[StoredFileUploadsSpec.ArgsWithOpaque]]"
      ),
      compiletime.testing.typeCheckErrors(
        "summon[marcel.codec.SensitiveArgFields[StoredFileUploadsSpec.ArgsWithPlainClass]]"
      ),
      compiletime.testing.typeCheckErrors(
        "summon[marcel.codec.SensitiveArgFields[StoredFileUploadsSpec.ArgsWithArray]]"
      ),
      compiletime.testing.typeCheckErrors(
        "summon[marcel.codec.SensitiveArgFields[StoredFileUploadsSpec.ArgsWithUnion]]"
      )
    ).zipWithIndex.foreach((errors, index) =>
      assert(errors.exists(_.message.contains("carries a StoredFileRef")), s"$index: $errors")
    )
    List(
      compiletime.testing.typeCheckErrors(
        "summon[marcel.codec.SensitiveArgFields[StoredFileUploadsSpec.ArgsWithContent]]"
      ),
      compiletime.testing.typeCheckErrors(
        "summon[marcel.codec.SensitiveArgFields[StoredFileUploadsSpec.ArgsWithProfileRef]]"
      ),
      compiletime.testing.typeCheckErrors(
        "summon[marcel.codec.SensitiveArgFields[StoredFileUploadsSpec.ArgsWithTaggedId]]"
      )
    ).foreach(errors => assertEquals(errors.map(_.message), Nil))

  private final class FlakyStorage(failure: PortFailure[WriteError], failures: Int)
      extends ForwardingFileStorage:
    val puts = AtomicInteger(0)
    override private[marcel] def put_!(
        file: StoredFileRef,
        bytes: Array[Byte],
        contentType: Option[MediaType],
        mode: WriteMode
    )(using IdempotentWriteEffect): Either[PortFailure[WriteError], Unit] =
      if puts.incrementAndGet() <= failures then Left(failure)
      else files.put_!(file, bytes, contentType, mode)

object StoredFileUploadsSpec:
  final case class Attachment(label: String, file: StoredFileRef)
  final case class ArgsWithFiles(note: String, attachments: List[Attachment])

  enum Picked:
    case Existing(file: StoredFileRef)
    case Missing
  final case class ArgsWithEnum(note: String, picked: Picked)

  sealed trait Source
  final case class Kept(file: Option[StoredFileRef]) extends Source
  case object Absent extends Source
  final case class ArgsWithSealed(source: Source)

  enum SumArgs:
    case Replace(file: StoredFileRef)
    case Clear

  opaque type Receipt = StoredFileRef
  final case class ArgsWithOpaque(receipt: Receipt)

  final case class ArgsWithContent(note: String, picture: FileContent)

  final case class Profile(name: String, avatar: Option[StoredFileRef])
  final case class ArgsWithProfileRef(profile: RefTo[Profile], picture: FileContent)

  final case class TaggedId[E](value: String)
  final case class ArgsWithTaggedId(id: TaggedId[Profile])

  final class PlainAttachment(val file: StoredFileRef)
  final case class ArgsWithPlainClass(note: String, attachments: List[PlainAttachment])
  final case class ArgsWithArray(files: Array[StoredFileRef])
  final case class ArgsWithUnion(file: StoredFileRef | Int)
