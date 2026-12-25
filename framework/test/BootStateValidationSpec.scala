package marcel.test

import java.time.Instant

import cats.effect.IO
import io.circe.Json
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.rules.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.effects.CommandPortRegistry
import munit.CatsEffectSuite

import java.nio.file.{Files as JFiles, Path}
import scala.concurrent.duration.*
import marcel.i18n.TestMessages

class BootStateValidationSpec extends CatsEffectSuite:

  override val munitIOTimeout: Duration = 30.seconds

  case class Widget(
      id: RefTo[Widget],
      createdAt: Instant,
      updatedAt: Instant,
      name: String,
      active: Boolean
  ) extends Entity[Widget] derives MarcelCodec, MarcelEntity

  case class Schema(widgets: Widget)

  private def freshLog: IO[Path] =
    IO(JFiles.createTempFile("boot-state-validation-spec-", ".db"))

  private def opts(logPath: Path): RuntimeOptions[Unit, Unit, Unit] =
    RuntimeOptions[Unit, Unit, Unit](
      appPublicUrl = AppPublicUrl.forScenarios,
      commandPorts = CommandPortRegistry(()),
      readPolicy = ReadPolicy.denyAll,
      authContextEncoder = io.circe.Encoder.encodeUnit,
      dbPath = logPath,
      entities = marcel.entity.Schema.entitiesOf[Schema],
      ports = ()
    )

  private def seedWidget(logPath: Path, ref: String, name: String): IO[Unit] =
    val event: Event = Event.EntityCreated(
      EventEnvelope(EventId(ref), Instant.ofEpochMilli(1000L), TxnId("txn-" + ref), None),
      EntityName("widget"),
      Ref(ref),
      Map(
        "id" -> Json.fromString(ref),
        "createdAt" -> Json.fromLong(1000L),
        "updatedAt" -> Json.fromLong(1000L),
        "name" -> Json.fromString(name),
        "active" -> Json.fromBoolean(true)
      ),
      Version(1)
    )
    EventStore.open(logPath).use(_.append(List(event)).void)

  test("boot does not retroactively evaluate write-only constraints"):
    val constraint = WriteConstraint.on[Widget](
      ruleId = "new-widgets-only",
      code = "LEGACY_WIDGET_FORBIDDEN"
    )(_ =>
      WriteConstraint.reject(
        TestMessages.text("historical widgets would be rejected on a new append")
      )
    )
    for
      logPath <- freshLog
      _ <- seedWidget(logPath, ref = "w1", name = "legacy-but-decodable")
      names <- Runtime
        .create(opts(logPath).copy(writeConstraints = WriteConstraintSet(constraint)))
        .use(_.state)
        .map(_.get(EntityName("widget")).toList.flatMap(_.keys.map(_.value)))
    yield assertEquals(names, List("w1"))
