package marcel.test

import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.Clock
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import munit.FunSuite

import java.time.Instant

class ArgsSignatureSpec extends FunSuite:
  import ArgsSignatureSpec.*

  private def signatureOf(spec: CommandSpec[?, ?, ?, ?]): ArgsSignature =
    spec.sensitiveArgFields.signature

  test("the server and the browser give one command the same signature"):
    assertEquals(signatureOf(MoveShelf).asJson.noSpaces, "\"args-v1:a17326d939345cf7\"")

  test("two commands with other arguments have other signatures"):
    assertNotEquals(signatureOf(MoveShelf), signatureOf(MoveShelfWithNote))

object ArgsSignatureSpec:
  final case class Shelf(
      id: RefTo[Shelf],
      createdAt: Instant,
      updatedAt: Instant,
      label: String
  ) extends Entity[Shelf] derives MarcelCodec, MarcelEntity

  enum Side derives MarcelCodec:
    case Left, Right

  final case class MoveArgs(shelf: RefTo[Shelf], side: Side, tags: List[String]) derives MarcelCodec
  final case class NoteArgs(
      shelf: RefTo[Shelf],
      side: Side,
      tags: List[String],
      note: Option[String]
  ) derives MarcelCodec

  object MoveShelf extends CommandSpec[Any, Unit, MoveArgs, Unit]:
    def access: AccessRule[Any, Unit, MoveArgs, Unit] = AccessRule.public[Any, MoveArgs]
    def validate(args: MoveArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: MoveArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  object MoveShelfWithNote extends CommandSpec[Any, Unit, NoteArgs, Unit]:
    def access: AccessRule[Any, Unit, NoteArgs, Unit] = AccessRule.public[Any, NoteArgs]
    def validate(args: NoteArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: NoteArgs, db: TypedDb[Any]): List[EventDraft] = Nil
