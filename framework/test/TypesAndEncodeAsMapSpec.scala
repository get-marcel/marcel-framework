package marcel.test

import java.time.Instant

import io.circe.{Codec, Encoder, Json}
import io.circe.syntax.*
import marcel.core.*
import marcel.entity.ShownRows
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.effects.{Clock, SystemClock}
import marcel.i18n.{FrameworkCopy, Message}
import munit.FunSuite
import marcel.i18n.TestMessages

class TypesAndEncodeAsMapSpec extends FunSuite:

  // encodeAsMap

  final case class WithOption(name: String, nick: Option[String]) derives Codec.AsObject

  test("encodeAsMap: Option=None field is dropped from the map (absent-field semantics)") {
    val out = encodeAsMap(WithOption(name = "Alice", nick = None))
    assert(out.contains("name"))
    assert(!out.contains("nick"), s"expected 'nick' absent, got: $out")
  }

  test("encodeAsMap: Option=Some keeps the field with the encoded value") {
    val out = encodeAsMap(WithOption(name = "Alice", nick = Some("ali")))
    assertEquals(out.get("nick").flatMap(_.asString), Some("ali"))
  }

  test("encodeAsMap: explicit null in encoded JSON also dropped") {
    given Encoder[String] with
      def apply(s: String): Json = if s == "DROP" then Json.Null else Json.fromString(s)
    final case class Wrap(s: String)
    given Encoder[Wrap] = Encoder.AsObject.instance(w => io.circe.JsonObject("s" -> w.s.asJson))
    val out = encodeAsMap(Wrap("DROP"))
    assert(!out.contains("s"))
  }

  test("encodeAsMap: top-level non-object encoder yields empty map") {
    given Encoder[String] = Encoder.encodeString
    val out = encodeAsMap("just a string")
    assertEquals(out, Map.empty[String, Json])
  }

  // CommandHandler.handleFromJson

  final case class CmdArgs(name: String) derives Codec.AsObject

  private object HSpec extends CommandSpec[Any, Unit, CmdArgs, Unit]:
    override val name = CommandName("h")
    def access: AccessRule[Any, Unit, CmdArgs, Unit] = AccessRule.public[Any, CmdArgs]
    def validate(args: CmdArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: CmdArgs, db: TypedDb[Any]) =
      List(EventDraft.EntityCreated(EntityName("user"), Map("name" -> Json.fromString(args.name))))

  private object H extends CommandHandler[Any, Unit, Any, CmdArgs, Unit](HSpec):
    def handle(args: CmdArgs, proof: Unit, ports: Any)(using db: TypedDb[Any]) =
      Right(
        List(
          EventDraft.EntityCreated(EntityName("user"), Map("name" -> Json.fromString(args.name)))
        )
      )

  test("handleFromJson: valid args -> delegates to handle and returns Right") {
    val res =
      H.handleFromJson(
        TypedDb.detached(Map.empty: RawDb),
        Json.obj("name" -> "Alice".asJson),
        None,
        (),
        SystemClock,
        (),
        RowReader.EveryRow,
        ShownRows.Unplaced
      )
    res match
      case Right(drafts) => assertEquals(drafts.size, 1)
      case Left(err) => fail(s"expected Right, got $err")
  }

  test("handleFromJson: invalid args -> Left(List(code=INVALID_ARGS))") {
    // Missing required `name`
    val res =
      H.handleFromJson(
        TypedDb.detached(Map.empty: RawDb),
        Json.obj(),
        None,
        (),
        SystemClock,
        (),
        RowReader.EveryRow,
        ShownRows.Unplaced
      )
    res match
      case Left(errors) =>
        assertEquals(errors.map(OperationError.code), List("INVALID_ARGS"))
        assertEquals(
          errors.map(OperationError.detail(_).map(_.startsWith("invalid args"))),
          List(Some(true))
        )
      case Right(_) => fail("expected Left for invalid args")
  }

  // Event.envelope and Event.refOf for every kind

  private val testEnvelope = EventEnvelope(
    id = EventId("e-1"),
    t = Instant.EPOCH,
    txn = TxnId("txn"),
    causation = Some(CausationId("c"))
  )

  private val all: List[Event] = List(
    Event.EntityCreated(testEnvelope, EntityName("user"), Ref("u1"), Map.empty, Version(1)),
    Event.FieldUpdated(testEnvelope, EntityName("user"), Ref("u1"), Map.empty, Version(1)),
    Event.EntityDeleted(testEnvelope, EntityName("user"), Ref("u1"), Version(1)),
    Event.CommandInvoked(testEnvelope, CommandName("n"), Map.empty, None, ClientReqId("cri")),
    Event.CommandRejected(
      testEnvelope,
      CommandName("n"),
      Map.empty,
      None,
      List(OperationError.Form("R", TestMessages.text("r"))),
      ClientReqId("cri")
    )
  )

  test("Event.envelope: every kind exposes its envelope") {
    all.foreach(event => assertEquals(event.envelope, testEnvelope))
  }

  test("Event.refOf: entity kinds -> ref; others -> envelope.id") {
    val pairs = all.map(event => (event.getClass.getSimpleName, event.refOf))
    assertEquals(pairs(0)._2, Ref("u1")) // EntityCreated -> ref
    assertEquals(pairs(1)._2, Ref("u1")) // FieldUpdated -> ref
    assertEquals(pairs(2)._2, Ref("u1")) // EntityDeleted -> ref
    assertEquals(pairs(3)._2, Ref("e-1")) // CommandInvoked -> envelope.id
    assertEquals(pairs(4)._2, Ref("e-1")) // CommandRejected -> envelope.id
  }

  test("diagnosticLine: the code, the English message and the detail when present") {
    val withoutDetail = OperationError.Form("FULL", FrameworkCopy.actionRejected)
    val withDetail = OperationError.Field(
      "seats",
      "FULL",
      Message(FrameworkCopy.actionRejected),
      Some("capacity=3")
    )
    assertEquals(withoutDetail.diagnosticLine, "FULL: Action rejected.")
    assertEquals(withDetail.diagnosticLine, "FULL: Action rejected. (capacity=3)")
  }

  // EntityRecord.byRef helper

  test("EntityRecord.byRef: turns a list of EntityRecord[T] into Map[ref, T]") {
    val es = List(EntityRecord(Ref("a"), 1), EntityRecord(Ref("b"), 2))
    assertEquals(es.byRef, Map(Ref("a") -> 1, Ref("b") -> 2))
  }
