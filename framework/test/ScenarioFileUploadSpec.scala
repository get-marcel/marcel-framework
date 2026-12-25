package marcel.simulator

import java.time.Instant

import marcel.effects.{
  Clock,
  CommandPortRegistry,
  FileStorage,
  FileStorageError,
  ReadEffect,
  InMemoryFileStorage,
  PortFakes,
  PortFailure,
  SystemClock
}
import marcel.i18n.TestMessages
import marcel.boot.RuntimeOptions
import marcel.codec.MarcelCodec
import marcel.core.{CommandSpec, Entity, EventDraft, OperationError, RefTo}
import marcel.entity.{MarcelEntity, MarcelEntityCompanion, StoredFileRef, User, update}
import marcel.forms.FileContent
import marcel.handlers.CommandHandler
import marcel.policy.{AccessRule, ReadPolicy}
import marcel.read.TypedDb
import marcel.server.AppPublicUrl

final case class Portrait(
    id: RefTo[Portrait],
    createdAt: Instant,
    updatedAt: Instant,
    name: String,
    picture: Option[StoredFileRef]
) extends Entity[Portrait] derives MarcelCodec, MarcelEntity

object Portrait extends MarcelEntityCompanion[Portrait]

final case class NewPortrait(name: String, picture: Option[StoredFileRef]) derives MarcelCodec

final case class UploadPortraitCommand(name: String, picture: FileContent) derives MarcelCodec

object UploadPortraitCommand extends CommandSpec[Any, Unit, UploadPortraitCommand, User]:
  def access: AccessRule[Any, Unit, UploadPortraitCommand, User] =
    AccessRule.authenticated[Any, UploadPortraitCommand]
  def validate(args: UploadPortraitCommand, db: TypedDb[Any], clock: Clock): List[OperationError] =
    Nil
  def optimisticHint(args: UploadPortraitCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object UploadPortraitHandler
    extends CommandHandler[Any, Unit, PortraitPorts, UploadPortraitCommand, User](
      UploadPortraitCommand
    ):
  def handle(args: UploadPortraitCommand, proof: User, ports: PortraitPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    val picture = StoredFileRef.upload(args.picture)
    Right(List(picture.draft, Portrait.create(NewPortrait(args.name, Some(picture.file))).draft))

final case class SizePortraitCommand(portraitId: RefTo[Portrait]) derives MarcelCodec

object SizePortraitCommand extends CommandSpec[Any, Unit, SizePortraitCommand, User]:
  def access: AccessRule[Any, Unit, SizePortraitCommand, User] =
    AccessRule.authenticated[Any, SizePortraitCommand]
  def validate(args: SizePortraitCommand, db: TypedDb[Any], clock: Clock): List[OperationError] =
    Nil
  def optimisticHint(args: SizePortraitCommand, db: TypedDb[Any]): List[EventDraft] = Nil

object SizePortraitHandler
    extends CommandHandler[Any, Unit, PortraitPorts, SizePortraitCommand, User](
      SizePortraitCommand
    ):
  def handle(args: SizePortraitCommand, proof: User, ports: PortraitPorts)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    val missing = OperationError.Form("NO_PICTURE", TestMessages.text("No picture to size."))
    for
      portrait <- db.view[Portrait].find(args.portraitId).toRight(missing)
      picture <- portrait.picture.toRight(missing)
      bytes <- ports.fileStorage.read_!(picture).left.map(_ => missing)
    yield List(portrait.update(_.copy(name = s"${portrait.name} (${bytes.length} bytes)")).draft)

object UnusedLiveStorage extends FileStorage:
  private def reached: Nothing = throw IllegalStateException("a scenario reached the Live storage")
  def read_!(file: StoredFileRef)(using
      ReadEffect
  ): Either[PortFailure[FileStorageError], Array[Byte]] =
    reached
  def url(file: StoredFileRef): String = reached

final class TwoByteStorage extends FileStorage:
  def read_!(file: StoredFileRef)(using
      ReadEffect
  ): Either[PortFailure[FileStorageError], Array[Byte]] = Right(Array[Byte](8, 9))
  def url(file: StoredFileRef): String = "/two-bytes"

final case class PortraitPorts(
    clock: Clock = SystemClock,
    fileStorage: FileStorage = UnusedLiveStorage
)

type PortraitSchema = Tuple1[Portrait]

object PortraitApp:
  val options: RuntimeOptions[Unit, PortraitPorts, PortraitPorts] =
    RuntimeOptions[Unit, PortraitPorts, PortraitPorts](
      dbPath = java.nio.file.Paths.get("scenario-portrait-unused.db"),
      entities = List(MarcelEntity.of[Portrait]),
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(PortraitPorts()),
      ports = PortraitPorts(),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = io.circe.Encoder.encodeUnit,
      handlers = List(UploadPortraitHandler, SizePortraitHandler)
    )

  def scenario = Scenario.ofOptions[PortraitSchema](options, PortFakes.forApp(PortraitPorts()))

class ScenarioFileUploadSpec extends munit.CatsEffectSuite:

  private val picture = FileContent("ana.png", Some("image/png"), Vector[Byte](1, 2, 3))

  test("a scenario's command uploads into the run's own file storage fake"):
    PortraitApp.scenario
      .register("ana@x.com", as = "ana")
      .command("ana", UploadPortraitCommand("Ana", picture), creates = "portrait".as[Portrait])
      .expect("the portrait points at a file holding the uploaded bytes")(world =>
        val file = world.entityFor("portrait").picture.getOrElse(fail("no picture stored"))
        assertEquals(world.ports.fileStorage.bytesOf(file), Some(picture.bytes))
      )
      .run()
      .void

  test("a later command reads the file an earlier command uploaded"):
    PortraitApp.scenario
      .register("ana@x.com", as = "ana")
      .command("ana", UploadPortraitCommand("Ana", picture), creates = "portrait".as[Portrait])
      .command("ana", SizePortraitCommand(ref("portrait")))
      .expect("the handler read the uploaded bytes")(world =>
        assertEquals(world.entityFor("portrait").name, "Ana (3 bytes)")
      )
      .run()
      .void

  test("a bound in-memory FileStorage receives the uploads its reads answer"):
    PortraitApp.scenario
      .withPort[FileStorage](new InMemoryFileStorage)
      .register("ana@x.com", as = "ana")
      .command("ana", UploadPortraitCommand("Ana", picture), creates = "portrait".as[Portrait])
      .command("ana", SizePortraitCommand(ref("portrait")))
      .expect("the handler and the test read the uploaded bytes from the bound storage")(world =>
        val file = world.entityFor("portrait").picture.getOrElse(fail("no picture stored"))
        assertEquals(world.entityFor("portrait").name, "Ana (3 bytes)")
        assertEquals(world.ports.fileStorage.bytesOf(file), Some(picture.bytes))
      )
      .run()
      .void

  test("a read-only FileStorage fake answers reads while uploads land in the simulator's storage"):
    PortraitApp.scenario
      .withPort[FileStorage](TwoByteStorage())
      .register("ana@x.com", as = "ana")
      .command("ana", UploadPortraitCommand("Ana", picture), creates = "portrait".as[Portrait])
      .command("ana", SizePortraitCommand(ref("portrait")))
      .expect("the upload committed and the handler read through the fake")(world =>
        assert(world.entityFor("portrait").picture.nonEmpty, "the upload stored no file")
        assertEquals(world.entityFor("portrait").name, "Ana (2 bytes)")
      )
      .run()
      .void
