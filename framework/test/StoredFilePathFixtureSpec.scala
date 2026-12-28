package marcel.test.storedfilepath

import java.nio.file.{Files, Path}
import java.time.{Instant, LocalDate}

import cats.effect.IO
import io.circe.Json
import io.circe.parser.decode
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.policy.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.test.rowsInMemory
import marcel.codec.Codecs.given
import marcel.effects.TestOnlyEffectCapabilities.given
import marcel.effects.{CommandPortRegistry, FileStorageError, LocalFileStorage, PortFailure}
import munit.CatsEffectSuite

final case class Member(
    id: RefTo[Member],
    createdAt: Instant,
    updatedAt: Instant,
    name: String,
    avatarPath: Option[StoredFileRef],
    receiptKey: Option[StoredFileRef]
) extends Entity[Member] derives MarcelCodec, MarcelEntity

object Member extends MarcelEntityCompanion[Member]

type MemberSchema = Tuple1[Member]

object RepairAvatarPaths extends Migration[MemberSchema]:
  val date = LocalDate.of(2026, 11, 13)
  val slug = "repair_avatar_paths"
  override val schemaEvolutions: List[SchemaEvolution] = List(
    evolutionFor[Member]
      .custom(data =>
        data.get("avatarPath").flatMap(_.asString) match
          case Some(path) if path.trim.isEmpty => data.updated("avatarPath", Json.Null)
          case Some(path) =>
            data.updated("avatarPath", Json.fromString(Path.of(path.trim).normalize().toString))
          case None => data
      )
      .build
  )

class StoredFilePathFixtureSpec extends CatsEffectSuite:

  private val frozen: List[Event] =
    Files
      .readString(Path.of("framework/test/resources/stored-file-path-94.3.0.ndjson"))
      .linesIterator
      .filter(_.nonEmpty)
      .toList
      .map(line => decode[Event](line).fold(error => fail(s"$error: $line"), identity))

  private val ana = "01a1d3b9-6c9a-7bf3-9438-7db964596406"
  private val bia = "01a1d3b9-6cc7-7ad9-a5f0-ea633282d7ce"
  private val cia = "01a1d3b9-6d1c-7035-bc9a-f9cd3d7126d0"
  private val dan = "01a1d3b9-6d80-7b96-b9dc-e69f64de43d0"
  private val eva = "01a1d3b9-6de4-78c6-a22a-decf6af73422"
  private val fia = "01a1d3b9-6e48-7c85-93e3-81e5f4a2d9b0"
  private val gus = "01a1d3b9-6f10-7d5e-9f60-718293041526"

  private def storageAsWritten: LocalFileStorage =
    val root = Files.createTempDirectory("stored-file-path-files-")
    Files.createDirectories(root.resolve("user-content/avatars"))
    Files.write(root.resolve("user-content/avatars/ana.png"), Array[Byte](1, 2, 3))
    Files.write(root.resolve("user-content/avatars/bia.png"), Array[Byte](4, 5))
    Files.write(root.resolve("user-content/avatars/cia.png"), Array[Byte](6))
    Files.write(root.resolve("user-content/ dan.pdf"), Array[Byte](7, 8))
    Files.write(root.resolve("user-content/avatars/fia.png"), Array[Byte](9))
    Files.write(root.resolve("user-content/\u2003"), Array[Byte](10))
    LocalFileStorage(root)

  private def bootOn(migrations: List[Migration[?]]): IO[Either[Throwable, RawDb]] =
    for
      path <- IO(Files.createTempDirectory("stored-file-path-fixture-").resolve("app.db"))
      _ <- EventStore.appendTo(path)(frozen)
      booted <- Runtime
        .create(
          RuntimeOptions[Unit, Unit, Unit](
            appPublicUrl = AppPublicUrl.forScenarios,
            commandPorts = CommandPortRegistry(()),
            readPolicy = ReadPolicy.denyAll,
            authContextEncoder = io.circe.Encoder.encodeUnit,
            dbPath = path,
            entities = List(MarcelEntity.of[Member]),
            ports = (),
            migrations = migrations
          )
        )
        .use(_.state.map(rowsInMemory))
        .attempt
    yield booted

  private def member(db: RawDb, ref: String): Member =
    db.get(MarcelEntity.of[Member].name)
      .flatMap(_.get(Ref(ref)))
      .map(row => Json.fromFields(row).as[Member].fold(error => fail(error.toString), identity))
      .getOrElse(fail(s"no member $ref in $db"))

  test("after the repair every kept path reads and links the file put_! wrote"):
    val storage = storageAsWritten
    bootOn(List(RepairAvatarPaths)).map { booted =>
      val db = booted.fold(error => fail(s"boot failed: $error"), identity)
      val files =
        List(ana, bia, cia).map(member(db, _).avatarPath) :+ member(db, dan).receiptKey :+
          member(db, gus).avatarPath
      val kept = files.map(_.getOrElse(fail(s"a member lost its file: $files")))
      assertEquals(
        kept.map(StoredFileRef.keyOf),
        List("avatars/ana.png", "avatars/bia.png", "avatars/cia.png", " dan.pdf", "\u2003")
      )
      assertEquals(
        kept.map(storage.url),
        List(
          "/__marcel/files/content/avatars/ana.png",
          "/__marcel/files/content/avatars/bia.png",
          "/__marcel/files/content/avatars/cia.png",
          "/__marcel/files/content/%20dan.pdf",
          "/__marcel/files/content/%E2%80%83"
        )
      )
      assertEquals(
        kept.map(storage.read_!(_).map(_.toList)),
        List(List[Byte](1, 2, 3), List[Byte](4, 5), List[Byte](6), List[Byte](7, 8), List[Byte](10))
          .map(Right(_))
      )
      assertEquals(member(db, eva).avatarPath, None)
      assertEquals(member(db, fia).avatarPath, None)
    }

  test("boot refuses a stored path the reference decoder rejects until an evolution repairs it"):
    bootOn(Nil).map {
      case Left(refused) =>
        assert(refused.getMessage.contains(s"member/$bia"), refused.getMessage)
        assert(!refused.getMessage.contains(s"member/$ana"), refused.getMessage)
      case Right(db) => fail(s"boot accepted ./avatars//bia.png as a file reference: $db")
    }

  test("a kept argument the decoder accepts names no file until the repair rewrites it"):
    val keptArgument = frozen.collectFirst {
      case created: Event.EntityCreated if created.ref == Ref(cia) => created.data("avatarPath")
    }
    val file = keptArgument
      .flatMap(_.as[StoredFileRef].toOption)
      .getOrElse(fail(s"' avatars/cia.png' does not decode: $keptArgument"))
    assertEquals(storageAsWritten.read_!(file), Left(PortFailure.Known(FileStorageError.NotFound)))
