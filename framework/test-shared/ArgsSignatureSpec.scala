package marcel.test

import io.circe.{Codec, Decoder, Encoder}
import marcel.codec.*
import marcel.core.*
import marcel.effects.Clock
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.SchemaFingerprint
import marcel.values.Email
import munit.FunSuite

import java.time.Instant

class ArgsSignatureSpec extends FunSuite:
  import ArgsSignatureSpec.*

  test("the server and the browser give one command the same signature"):
    assertEquals(MoveShelf.argsSignature, Some(ArgsSignature("args-v1:a17326d939345cf7")))

  test("two commands with other arguments have other signatures"):
    assertNotEquals(MoveShelf.argsSignature, MoveShelfWithNote.argsSignature)

  test("a command whose base class hides the arguments has no signature"):
    assertEquals(MoveShelfThroughBase.argsSignature, None)
    assertEquals(MoveShelfThroughWrapper.argsSignature, None)

  test("an opaque type does not hide the arguments"):
    assertNotEquals(ShareShelf.argsSignature, None)

  test("the signature sees the fields of a generic sum's cases"):
    assertEquals(
      SchemaFingerprint.compileTimeArgsShapeOf[Assign[Int]],
      Some(
        "applied:marcel.test.ArgsSignatureSpec$.Assign[type:scala.Int]" +
          "sum:marcel.test.ArgsSignatureSpec$.Assign[case:marcel.test.ArgsSignatureSpec$.Assign$.Nobody," +
          "product:marcel.test.ArgsSignatureSpec$.Assign$.Both{" +
          "left:ref:marcel.test.ArgsSignatureSpec$.Assign,right:ref:marcel.test.ArgsSignatureSpec$.Assign}," +
          "product:marcel.test.ArgsSignatureSpec$.Assign$.To{" +
          "note:type:java.lang.String,who:type:marcel.test.ArgsSignatureSpec$.Assign$.To.A}]"
      )
    )
    assertEquals(AssignShelf.argsSignature, Some(ArgsSignature("args-v1:b6a5e8002f5299e7")))

  test("a collection, an option or a reference counts by its name and its argument"):
    assertEquals(
      SchemaFingerprint.compileTimeArgsShapeOf[Option[List[RefTo[Shelf]]]],
      Some(
        "applied:scala.Option[applied:scala.collection.immutable.List[" +
          "applied:marcel.core.ids$package$.RefTo[marcel.test.ArgsSignatureSpec$.Shelf]]]"
      )
    )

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

  abstract class GenericSpec[A: Encoder: Decoder] extends CommandSpec[Any, Unit, A, Unit]:
    def access: AccessRule[Any, Unit, A, Unit] = AccessRule.public[Any, A]
    def validate(args: A, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: A, db: TypedDb[Any]): List[EventDraft] = Nil
  object MoveShelfThroughBase extends GenericSpec[MoveArgs]

  final case class Labeled[A](label: String, value: A) derives MarcelCodec
  abstract class LabeledSpec[A](using Encoder[Labeled[A]], Decoder[Labeled[A]])
      extends CommandSpec[Any, Unit, Labeled[A], Unit]:
    def access: AccessRule[Any, Unit, Labeled[A], Unit] = AccessRule.public[Any, Labeled[A]]
    def validate(args: Labeled[A], db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Labeled[A], db: TypedDb[Any]): List[EventDraft] = Nil
  object MoveShelfThroughWrapper extends LabeledSpec[MoveArgs]

  enum Assign[+A]:
    case To(who: A, note: String)
    case Both(left: Assign[A], right: Assign[A])
    case Nobody
  object Assign:
    given Codec[Assign[Int]] = Codec.AsObject.derived

  final case class AssignArgs(shelf: RefTo[Shelf], to: Assign[Int]) derives MarcelCodec
  object AssignShelf extends CommandSpec[Any, Unit, AssignArgs, Unit]:
    def access: AccessRule[Any, Unit, AssignArgs, Unit] = AccessRule.public[Any, AssignArgs]
    def validate(args: AssignArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: AssignArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  final case class ShareArgs(shelf: RefTo[Shelf], contact: Email) derives MarcelCodec
  object ShareShelf extends CommandSpec[Any, Unit, ShareArgs, Unit]:
    def access: AccessRule[Any, Unit, ShareArgs, Unit] = AccessRule.public[Any, ShareArgs]
    def validate(args: ShareArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: ShareArgs, db: TypedDb[Any]): List[EventDraft] = Nil
