package marcel.test

import java.time.Instant

import io.circe.parser.decode
import io.circe.syntax.*
import io.circe.{DecodingFailure, Json}
import marcel.core.*
import marcel.entity.*
import marcel.codec.Codecs.given
import marcel.i18n.TestMessages
import marcel.transport.{CommandRequest, SeenArgument, SeenForm}
import munit.ScalaCheckSuite
import org.scalacheck.Prop.forAll
import org.scalacheck.{Arbitrary, Gen}

/** Pins the wire format of the JSONL log via:
  *
  *   - Property-based round-trip: decode(encode(event)) == Right(event) for arbitrary Events.
  *   - Backwards-compat: events without `version` decode with version=1 (founding promise that
  *     "logs JSONL persist between versions" — CLAUDE.md).
  *   - Causation `null` <-> `None` preserved.
  *   - Unknown `kind` rejected.
  *   - Golden JSONL file — every line round-trips byte-for-byte (after re-encoding via the
  *     production encoder). If a future change to the encoder reorders keys or renames a field, the
  *     golden test fails loudly.
  */
class CodecsSpec extends ScalaCheckSuite:

  // Generators for arbitrary Events

  private val nonEmptyStr: Gen[String] = Gen.alphaNumStr.suchThat(_.nonEmpty).map(_.take(20))

  /** Json values of arbitrary shape — but bounded depth so the property doesn't explode. Numbers go
    * through `Json.fromLong` so toLong succeeds on round-trip (Json.fromDoubleOrNull preserves
    * exact decimals only for representable doubles).
    */
  private def jsonGen(depth: Int): Gen[Json] =
    if depth <= 0 then
      Gen.oneOf(
        nonEmptyStr.map(Json.fromString),
        Gen.choose(-1000L, 1000L).map(Json.fromLong),
        Gen.const(Json.True),
        Gen.const(Json.False),
        Gen.const(Json.Null)
      )
    else
      Gen.frequency(
        4 -> Gen.oneOf(
          nonEmptyStr.map(Json.fromString),
          Gen.choose(-1000L, 1000L).map(Json.fromLong),
          Gen.const(Json.True),
          Gen.const(Json.False)
        ),
        1 -> Gen
          .listOfN(2, Gen.zip(nonEmptyStr, jsonGen(depth - 1)))
          .map(kvs => Json.fromFields(kvs))
      )

  private val dataMapGen: Gen[Map[String, Json]] =
    Gen
      .listOfN(3, Gen.zip(nonEmptyStr, jsonGen(2)))
      .map(_.toMap)

  private val envelopeGen: Gen[EventEnvelope] =
    for
      id <- Gen.uuid.map(_.toString).map(EventId(_))
      t <- Gen.choose(0L, Long.MaxValue / 4)
      txn <- Gen.uuid.map(_.toString).map(TxnId(_))
      causation <- Gen.option(Gen.uuid.map(_.toString).map(CausationId(_)))
    yield EventEnvelope(id, Instant.ofEpochMilli(t), txn, causation)

  private val versionGen: Gen[Version] = Gen.choose(1, 5).map(Version(_))

  private val eventGen: Gen[Event] = Gen.oneOf(
    for
      eventEnvelope <- envelopeGen
      entity <- nonEmptyStr.map(EntityName(_))
      ref <- nonEmptyStr.map(Ref(_))
      data <- dataMapGen
      v <- versionGen
    yield (Event.EntityCreated(eventEnvelope, entity, ref, data, v): Event),
    for
      eventEnvelope <- envelopeGen
      entity <- nonEmptyStr.map(EntityName(_))
      ref <- nonEmptyStr.map(Ref(_))
      data <- dataMapGen
      v <- versionGen
    yield (Event.FieldUpdated(eventEnvelope, entity, ref, data, v): Event),
    for
      eventEnvelope <- envelopeGen
      entity <- nonEmptyStr.map(EntityName(_))
      ref <- nonEmptyStr.map(Ref(_))
      v <- versionGen
    yield (Event.EntityDeleted(eventEnvelope, entity, ref, v): Event),
    for
      eventEnvelope <- envelopeGen
      name <- nonEmptyStr.map(CommandName(_))
      args <- dataMapGen
      actor <- Gen.option(nonEmptyStr.map(RefTo[User](_)))
      cri <- nonEmptyStr.map(ClientReqId(_))
    yield (Event.CommandInvoked(eventEnvelope, name, args, actor, cri): Event),
    for
      eventEnvelope <- envelopeGen
      name <- nonEmptyStr.map(CommandName(_))
      args <- dataMapGen
      actor <- Gen.option(nonEmptyStr.map(RefTo[User](_)))
      code <- nonEmptyStr
      message <- nonEmptyStr
      cri <- nonEmptyStr.map(ClientReqId(_))
    yield (
      Event.CommandRejected(
        eventEnvelope,
        name,
        args,
        actor,
        List(OperationError.Form(code, TestMessages.text(message))),
        cri
      ): Event
    )
  )

  given Arbitrary[Event] = Arbitrary(eventGen)

  // Round-trip

  property("decode(encode(event)) == Right(event) for any kind") {
    forAll { (event: Event) =>
      val encoded = event.asJson.noSpaces
      decode[Event](encoded) match
        case Right(round) => round == event
        case Left(_) => false
    }
  }

  property("envelope identity preserved (id, t, txn, causation)") {
    forAll { (event: Event) =>
      decode[Event](event.asJson.noSpaces) match
        case Right(round) => round.envelope == event.envelope
        case Left(_) => false
    }
  }

  // Backwards-compat: missing `version` defaults to 1

  test("entity.created without `version` decodes as version=1") {
    val raw = """{"kind":"entity.created","id":"a","t":0,"txn":"t","causation":null,
                |"entity":"user","ref":"u1","data":{"name":"Alice"}}""".stripMargin.replaceAll(
      "\\s+",
      ""
    )
    decode[Event](raw) match
      case Right(Event.EntityCreated(_, entity, ref, _, version))
          if entity == EntityName("user") && ref == Ref("u1") && version == Version(1) =>
        ()
      case other => fail(s"expected EntityCreated v1, got: $other")
  }

  test("field.updated without `version` decodes as version=1") {
    val raw = """{"kind":"field.updated","id":"a","t":0,"txn":"t","causation":null,
                |"entity":"user","ref":"u1","data":{"name":"X"}}""".stripMargin.replaceAll(
      "\\s+",
      ""
    )
    decode[Event](raw) match
      case Right(Event.FieldUpdated(_, entity, ref, _, version, _))
          if entity == EntityName("user") && ref == Ref("u1") && version == Version(1) =>
        ()
      case other => fail(s"expected FieldUpdated v1, got: $other")
  }

  test("entity.deleted without `version` decodes as version=1") {
    val raw = """{"kind":"entity.deleted","id":"a","t":0,"txn":"t","causation":null,
                |"entity":"user","ref":"u1"}""".stripMargin.replaceAll("\\s+", "")
    decode[Event](raw) match
      case Right(Event.EntityDeleted(_, entity, ref, version))
          if entity == EntityName("user") && ref == Ref("u1") && version == Version(1) =>
        ()
      case other => fail(s"expected EntityDeleted v1, got: $other")
  }

  // Causation null/None preservation

  test("causation: None -> Json.Null in encoded output") {
    val event: Event = Event.EntityCreated(
      EventEnvelope(EventId("a"), Instant.EPOCH, TxnId("t"), causation = None),
      EntityName("user"),
      Ref("u1"),
      Map.empty,
      Version(1)
    )
    val obj = event.asJson.asObject.get
    assertEquals(obj("causation"), Some(Json.Null))
  }

  test("causation: Some(\"x\") -> Json string in encoded output") {
    val event: Event = Event.EntityCreated(
      EventEnvelope(EventId("a"), Instant.EPOCH, TxnId("t"), causation = Some(CausationId("xyz"))),
      EntityName("user"),
      Ref("u1"),
      Map.empty,
      Version(1)
    )
    val obj = event.asJson.asObject.get
    assertEquals(obj("causation").flatMap(_.asString), Some("xyz"))
  }

  // Unknown kind

  test("unknown kind -> DecodingFailure") {
    val raw = """{"kind":"weird","id":"a","t":0,"txn":"t","causation":null}"""
    decode[Event](raw) match
      case Left(_: DecodingFailure) => ()
      case other => fail(s"expected DecodingFailure, got: $other")
  }

  test("missing kind -> DecodingFailure") {
    val raw = """{"id":"a","t":0,"txn":"t","causation":null}"""
    assert(decode[Event](raw).isLeft, "should fail without 'kind'")
  }

  test("command.rejected back-compat: old (reason, code) shape decodes as a single Form error") {
    // Pre-OperationError logs carried `reason: String` and `code: Option[String]`. The decoder must
    // translate those to a `List(OperationError.Form(code, reason))` so old logs replay cleanly.
    val raw =
      """{"kind":"command.rejected","id":"i","t":1,"txn":"x","causation":null,"name":"c","args":{},"actor":null,"reason":"empty","code":"EMPTY_NAME","clientReqId":"r"}"""
    decode[Event](raw) match
      case Right(Event.CommandRejected(_, name, _, None, errs, cri))
          if name == CommandName("c") && cri == ClientReqId("r") =>
        assertEquals(errs.size, 1)
        assertEquals(errs.head, OperationError.Form("EMPTY_NAME", TestMessages.text("empty")))
      case other => fail(s"expected CommandRejected, got $other")
  }

  test("command.rejected back-compat: missing code in old shape -> code='REJECTED'") {
    val raw =
      """{"kind":"command.rejected","id":"i","t":1,"txn":"x","causation":null,"name":"c","args":{},"actor":null,"reason":"nope","code":null,"clientReqId":"r"}"""
    decode[Event](raw) match
      case Right(
            Event.CommandRejected(
              _,
              _,
              _,
              _,
              List(OperationError.Form("REJECTED", message, _)),
              _
            )
          ) =>
        assertEquals(message, TestMessages.text("nope"))
      case other => fail(s"expected fallback Form(REJECTED, nope), got $other")
  }

  test("OperationError back-compat: a plain-string message decodes as a Message with that source"):
    // Dev logs written before `OperationError.message` became a `Message` carry `"message": "..."`.
    // The log is never rewritten, so replay must keep accepting the string form.
    val raw =
      """{"kind":"command.rejected","id":"i","t":1,"txn":"x","causation":null,"name":"c",""" +
        """"args":{},"actor":null,"errors":[{"kind":"form","code":"EMPTY_NAME",""" +
        """"message":"Name is required"}],"clientReqId":"r"}"""
    decode[Event](raw) match
      case Right(Event.CommandRejected(_, _, _, _, List(error), _)) =>
        assertEquals(
          error,
          OperationError.Form("EMPTY_NAME", TestMessages.text("Name is required"))
        )
      case other => fail(s"expected a CommandRejected with one Form error, got $other")

  test("OperationError back-compat: the string fallback covers every error kind"):
    val legacy = List(
      """{"kind":"field","field":"name","code":"C","message":"legacy"}""" ->
        OperationError.Field("name", "C", TestMessages.text("legacy")),
      """{"kind":"form","code":"C","message":"legacy"}""" ->
        OperationError.Form("C", TestMessages.text("legacy")),
      """{"kind":"reference","entity":"user","ref":"u1","code":"C","message":"legacy"}""" ->
        OperationError
          .Reference(
            EntityName("user"),
            Ref("u1"),
            "C",
            TestMessages.text("legacy")
          ),
      """{"kind":"permission","code":"C","message":"legacy"}""" ->
        OperationError.Permission("C", TestMessages.text("legacy")),
      """{"kind":"conflict","field":null,"code":"C","message":"legacy"}""" ->
        OperationError.Conflict(None, "C", TestMessages.text("legacy"))
    )
    legacy.foreach { (raw, expected) =>
      assertEquals(decode[OperationError](raw), Right(expected), raw)
    }

  test("a conflict travels with what changed, what was untouched and where it was read"):
    val error: OperationError = OperationError.Conflict(
      Some("limit"),
      "EDIT_CONFLICT",
      TestMessages.text("Changed"),
      facts = Some(
        ConflictFacts(
          Conflict.Kind.Changed,
          changes = List(
            ConflictFacts.Change("limit", seen = Some(Json.fromInt(10)), current = Json.Null),
            ConflictFacts.Change("note", seen = None, current = Json.fromString("new"))
          ),
          untouched = List(ConflictFacts.Untouched("color", Json.fromString("blue"))),
          compared = List("color", "limit"),
          at = EventId("e1")
        )
      )
    )
    assertEquals(decode[OperationError](error.asJson.noSpaces), Right(error))

  test("a command says what its form showed, and one from an older tab says nothing"):
    val request = CommandRequest(
      args = Json.obj(),
      clientReqId = "r1",
      seen = Some(
        SeenForm(
          Map("limit" -> SeenArgument(EventId("e1"), wasLeftAlone = true)),
          List(ClientReqId("r0"))
        )
      )
    )
    assertEquals(decode[CommandRequest](request.asJson.noSpaces), Right(request))
    val older = """{"args":{},"clientReqId":"r1"}"""
    assertEquals(decode[CommandRequest](older).map(_.seen), Right(None))

  test("only the latest commands of a tab count as its own"):
    val sent = (1 to SeenForm.MaxOwnCommands + 1).map(n => ClientReqId(s"r$n")).toList
    assertEquals(SeenForm(Map.empty, sent).recentOwnCommands, sent.tail)

  test("OperationError back-compat: an unknown kind with a string message keeps the message"):
    val raw = """{"kind":"whatever","code":"C","message":"legacy"}"""
    assertEquals(
      decode[OperationError](raw),
      Right(OperationError.Form("C", TestMessages.text("legacy")))
    )

  test("only the refusal codecs may decode a bare-string message"):
    val errors = scala.compiletime.testing.typeCheckErrors(
      """marcel.i18n.Message.decodeStoredField(io.circe.Json.fromString("free").hcursor)"""
    )
    assert(
      errors.exists(_.message.contains("Codecs.BareMessageAccess")),
      errors.map(_.message).mkString("\n")
    )
    assert(
      scala.compiletime.testing
        .typeCheckErrors("""new marcel.codec.Codecs.BareMessageAccess()""")
        .exists(_.message.contains("cannot be accessed"))
    )

  test("OperationError: a message that is neither a Message nor a string fails to decode"):
    assert(decode[OperationError]("""{"kind":"form","code":"C","message":42}""").isLeft)

  // Golden JSONL — wire format pinned line-by-line

  test("golden JSONL: every line decodes; re-encodes byte-for-byte") {
    val url = getClass.getResource("/golden-events-v0.jsonl")
    assert(url != null, "missing framework/test/resources/golden-events-v0.jsonl")
    val raw = scala.io.Source.fromURL(url, "UTF-8").mkString
    val lines = raw.split('\n').toList.filter(_.nonEmpty)
    assert(lines.size == 5, s"expected 5 golden lines, got ${lines.size}")

    lines.zipWithIndex.foreach { (line, i) =>
      decode[Event](line) match
        case Left(err) => fail(s"line $i did not decode: $err — $line")
        case Right(event) =>
          val reencoded = event.asJson.noSpaces
          assertEquals(
            reencoded,
            line,
            s"line $i did not round-trip byte-for-byte:\n  expected: $line\n  got:      $reencoded"
          )
    }
  }
