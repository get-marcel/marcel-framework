package marcel.test

import io.circe.{Encoder, Json}
import java.nio.file.{Files, Path}
import marcel.codec.*
import marcel.core.*
import marcel.entity.ShownRows
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.values.*
import marcel.effects.{Clock, SystemClock}
import munit.FunSuite

class YearWeekOperationSpec extends FunSuite:
  final case class Weeks(requiredWeek: YearWeek, optionalWeek: Option[YearWeek]) derives MarcelCodec

  private object Save extends CommandSpec[Any, Unit, Weeks, Unit]:
    def access: AccessRule[Any, Unit, Weeks, Unit] = AccessRule.public[Any, Weeks]
    def validate(args: Weeks, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Weeks, db: TypedDb[Any]): List[EventDraft] = Nil

  private object Handler extends CommandHandler[Any, Unit, Any, Weeks, Unit](Save):
    def handle(args: Weeks, proof: Unit, ports: Any)(using
        TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] = Right(Nil)

  private object Read extends QuerySpec[Any, Unit, Weeks, Unit, Weeks]:
    def access: AccessRule[Any, Unit, Weeks, Unit] = AccessRule.public[Any, Weeks]

  private object Reader extends ServerQueryHandler[Any, Unit, Any, Weeks, Unit, Weeks](Read):
    def run(args: Weeks, proof: Unit, ports: Any)(using
        TypedDb[Any]
    ): Either[OperationError, Weeks] = Right(args)

  test("the frozen old native packet round-trips through the new typed command and query"):
    val raw = Files.readString(Path.of("framework/test/fixtures/year-week-old-native-command.json"))
    val packet = io.circe.parser.parse(raw).fold(error => fail(error.message), identity)
    val decoded = summon[io.circe.Decoder[Weeks]]
      .decodeJson(packet)
      .fold(error => fail(error.message), identity)
    assertEquals(summon[Encoder[Weeks]].apply(decoded).noSpaces, packet.noSpaces)
    assertEquals(
      Handler.handleFromJson(
        TypedDb.detached(Map.empty),
        packet,
        None,
        (),
        SystemClock,
        (),
        RowReader.EveryRow,
        ShownRows.Unplaced
      ),
      Right(Nil)
    )
    assertEquals(
      Reader.runFromJsonErrors(TypedDb.detached(Map.empty), packet, None, (), ()),
      Right(packet)
    )

  test("command and query invalid weeks retain field identity and a translated message"):
    for (field, packet) <- List(
        "requiredWeek" -> Json
          .obj("requiredWeek" -> Json.fromString("2021-W53"), "optionalWeek" -> Json.Null),
        "optionalWeek" -> Json.obj(
          "requiredWeek" -> Json.fromString("2020-W53"),
          "optionalWeek" -> Json.fromString("abc")
        )
      )
    do
      val expected =
        List(OperationError.Field(field, YearWeek.Code, ValidationCode.InvalidWeek.message))
      assertEquals(
        Handler
          .handleFromJson(
            TypedDb.detached(Map.empty),
            packet,
            None,
            (),
            SystemClock,
            (),
            RowReader.EveryRow,
            ShownRows.Unplaced
          ),
        Left(expected)
      )
      assertEquals(
        Reader.runFromJsonErrors(TypedDb.detached(Map.empty), packet, None, (), ()),
        Left(expected)
      )
      FrameworkCatalog.assertRenders(
        OperationError.message(expected.head),
        "Enter a valid week",
        "Informe uma semana válida"
      )
