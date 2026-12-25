package marcel.test

import java.time.Instant

import cats.effect.IO
import io.circe.{Codec, Decoder, Encoder, Json}
import io.circe.parser.parse
import marcel.boot.*
import marcel.core.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.effects.{CommandPortRegistry, PresenceRegistry, PresenceSecret}
import marcel.effects.Clock
import munit.CatsEffectSuite

import java.nio.file.{Files as JFiles, Path}
import scala.jdk.CollectionConverters.*
import marcel.i18n.TestMessages

/** A secret-typed command arg (`PresenceSecret`, app-defined sensitive values) must be redacted
  * from the durable event log (`CommandInvoked.args` / `CommandRejected.args`) AND the
  * `effect-traces.jsonl` sidecar, while the handler still receives the REAL value and the
  * retry-dedup path stays consistent. Redaction is KEYED (`SensitiveRedaction`, an HMAC-derived
  * `<redacted:xxxx>`): a retry with the same real args recomputes the same placeholder (cache hit),
  * a retry with a DIFFERENT secret produces a different one (CLIENT_REQ_ID_CONFLICT), and neither
  * the trace's args nor its fingerprint carries anything derivable from the raw value without the
  * key. A codec that renames arg keys would defeat name-based redaction, so it is rejected
  * fail-closed.
  */
class SensitiveCommandArgsSpec extends CatsEffectSuite:

  // Process-global registry — clear before each test (and don't parallelize in one JVM).
  override def beforeEach(context: BeforeEach): Unit = PresenceRegistry.clear()

  // Valid ≥128-bit base64url secrets so `PresenceSecret.fromClient` accepts them.
  private val RealSecret: PresenceSecret =
    PresenceSecret.fromClient("A1b2C3d4E5f6G7h8I9j0Kk").toOption.get
  private val OtherSecret: PresenceSecret =
    PresenceSecret.fromClient("Zz9y8X7w6V5u4T3s2R1q0P").toOption.get
  private val Subject: String = "subj-1"

  //
  // The real `PresenceRegistrar.register_!` is generic (`[E]`), which EffectRewire cannot wrap — so
  // it is never traced. A monomorphic port with a `PresenceSecret` parameter is what exercises the
  // effect-macro redaction path (and matches any real sensitive-typed port method, e.g. a
  // sensitive-value-carrying port). Its impl writes the REAL secret into the global registry so we can
  // assert the handler received the real value.

  trait RoomPort:
    def register_!(secret: PresenceSecret, subject: String): Unit

  class RoomPortLive extends RoomPort:
    def register_!(secret: PresenceSecret, subject: String): Unit =
      PresenceRegistry.register(
        secret.value,
        subject,
        Instant.now()
      )

  case class PresenceFx(rooms: RoomPort = new RoomPortLive)

  // `room` is ordinary audit data; `secret` is a `PresenceSecret` → must never persist in clear.
  final case class JoinArgs(room: String, secret: PresenceSecret) derives Codec.AsObject

  private object JoinSpec extends CommandSpec[Any, Unit, JoinArgs, Unit]:
    override val name: CommandName = CommandName("join")
    def access: AccessRule[Any, Unit, JoinArgs, Unit] = AccessRule.public[Any, JoinArgs]
    def validate(args: JoinArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: JoinArgs, db: TypedDb[Any]) = Nil

  object Join extends CommandHandler[Any, Unit, PresenceFx, JoinArgs, Unit](JoinSpec):
    def handle(args: JoinArgs, proof: Unit, ports: PresenceFx)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      ports.rooms.register_!(args.secret, Subject)
      Right(Nil)

  // Same args shape, but always rejected in `validate` — the handler never runs, yet the
  // CommandRejected still persists the (redacted) args.
  private object RejectJoinSpec extends CommandSpec[Any, Unit, JoinArgs, Unit]:
    override val name: CommandName = CommandName("rejectJoin")
    def access: AccessRule[Any, Unit, JoinArgs, Unit] = AccessRule.public[Any, JoinArgs]
    def validate(args: JoinArgs, db: TypedDb[Any], clock: Clock) =
      List(OperationError.Form("NOPE", TestMessages.text("always rejected")))
    def optimisticHint(args: JoinArgs, db: TypedDb[Any]) = Nil

  object RejectJoin extends PureHandler[Any, Unit, JoinArgs](RejectJoinSpec)

  // No sensitive field: the persisted argsMap must be byte-identical to today's full encoding.
  final case class PlainArgs(room: String, note: String) derives Codec.AsObject

  private object PlainSpec extends CommandSpec[Any, Unit, PlainArgs, Unit]:
    override val name: CommandName = CommandName("plain")
    def access: AccessRule[Any, Unit, PlainArgs, Unit] = AccessRule.public[Any, PlainArgs]
    def validate(args: PlainArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: PlainArgs, db: TypedDb[Any]) = Nil

  object Plain extends PureHandler[Any, Unit, PlainArgs](PlainSpec)

  // A RENAMING codec: `secret` encoded under the wire key `api_secret`. Name-based redaction
  // cannot see it → the runtime must reject the command fail-closed, persisting NOTHING.
  final case class RenamedArgs(room: String, secret: PresenceSecret)
  object RenamedArgs:
    given Encoder[RenamedArgs] = Encoder.instance(a =>
      Json.obj(
        "room" -> Json.fromString(a.room),
        "api_secret" -> Encoder[PresenceSecret].apply(a.secret)
      )
    )
    given Decoder[RenamedArgs] = Decoder.instance(c =>
      for
        room <- c.get[String]("room")
        secret <- c.get[PresenceSecret]("api_secret")
      yield RenamedArgs(room, secret)
    )

  private object RenamedSpec extends CommandSpec[Any, Unit, RenamedArgs, Unit]:
    override val name: CommandName = CommandName("renamed")
    def access: AccessRule[Any, Unit, RenamedArgs, Unit] = AccessRule.public[Any, RenamedArgs]
    def validate(args: RenamedArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: RenamedArgs, db: TypedDb[Any]) = Nil

  object Renamed extends PureHandler[Any, Unit, RenamedArgs](RenamedSpec)

  // Option-wrapped fields: an optional secret is still sensitive (SensitiveValue[Option[T]]);
  // a `None` (absent after encodeAsMap's null-filtering) must not trip the fail-closed guard.
  final case class OptArgs(room: String, secret: Option[PresenceSecret], note: Option[String])
      derives Codec.AsObject

  private object OptSpec extends CommandSpec[Any, Unit, OptArgs, Unit]:
    override val name: CommandName = CommandName("opt")
    def access: AccessRule[Any, Unit, OptArgs, Unit] = AccessRule.public[Any, OptArgs]
    def validate(args: OptArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: OptArgs, db: TypedDb[Any]) = Nil

  object Opt extends PureHandler[Any, Unit, OptArgs](OptSpec)

  private def freshOpts: IO[RuntimeOptions[Unit, PresenceFx, Unit]] =
    IO(JFiles.createTempDirectory("sensitive-args-spec-").resolve("app.db")).map { p =>
      RuntimeOptions[Unit, PresenceFx, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(PresenceFx()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = p,
        entities = Nil,
        ports = (),
        handlers = List(Join, RejectJoin, Plain, Renamed, Opt)
      )
    }

  private def readTraces(logPath: Path): IO[List[Json]] =
    IO.blocking {
      val sidecar = logPath.resolveSibling("effect-traces.jsonl")
      if !JFiles.exists(sidecar) then Nil
      else
        JFiles
          .readAllLines(sidecar)
          .asScala
          .toList
          .filter(_.nonEmpty)
          .map(line => parse(line).fold(err => throw new RuntimeException(err.message), identity))
    }

  private def invokedArgs(events: List[Event]): Map[String, Json] =
    events
      .collectFirst { case ci: Event.CommandInvoked => ci.args }
      .getOrElse(fail(s"no CommandInvoked in $events"))

  /** Assert `j` is a keyed redaction placeholder (never the raw secret); return it for equality
    * comparisons across invocations.
    */
  private def assertRedactionPlaceholder(j: Option[Json]): String =
    val s = j.flatMap(_.asString).getOrElse(fail(s"expected a redacted string, got $j"))
    assert(s.startsWith("<redacted:") && s.endsWith(">"), s"not a redaction placeholder: $s")
    assert(!s.contains(RealSecret.value), "raw secret leaked into the placeholder")
    assert(!s.contains(OtherSecret.value), "raw secret leaked into the placeholder")
    s

  private def registerEntry(trace: Json): Json =
    trace.hcursor
      .downField("effects")
      .as[List[Json]]
      .getOrElse(Nil)
      .find(e => e.hcursor.get[String]("method").toOption.contains("register_!"))
      .getOrElse(fail(s"no register_! entry in $trace"))

  test("CommandInvoked.args redacts the secret key, keeps the rest, handler gets the real value") {
    for
      opts <- freshOpts
      events <- Runtime.create(opts).use { rt =>
        rt.invoke(Join, JoinArgs("lobby", RealSecret), clientReqId = ClientReqId("j1"))
      }
    yield
      val args = invokedArgs(events)
      assertEquals(args.get("room"), Some(Json.fromString("lobby")))
      val _ = assertRedactionPlaceholder(args.get("secret"))
      // Handler received the REAL secret → the global registry holds the real mapping.
      assertEquals(
        PresenceRegistry.claim(RealSecret.value, Instant.now()),
        Some(Subject)
      )
  }

  test("CommandRejected.args also redacts the secret key") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { rt =>
        rt.invoke(RejectJoin, JoinArgs("lobby", RealSecret), clientReqId = ClientReqId("r1"))
          .attempt
      }
      log <- EventStore.readAll(opts.dbPath)
    yield
      val rejected = log
        .collectFirst { case cr: Event.CommandRejected => cr }
        .getOrElse(fail(s"no CommandRejected in $log"))
      assertEquals(rejected.args.get("room"), Some(Json.fromString("lobby")))
      val _ = assertRedactionPlaceholder(rejected.args.get("secret"))
  }

  test(
    "retry with same clientReqId + same real args serves the cache (no CLIENT_REQ_ID_CONFLICT)"
  ) {
    for
      opts <- freshOpts
      results <- Runtime.create(opts).use { rt =>
        val args = JoinArgs("lobby", RealSecret)
        for
          first <- rt.invoke(Join, args, clientReqId = ClientReqId("dup"))
          second <- rt.invoke(Join, args, clientReqId = ClientReqId("dup")).attempt
        yield (first, second)
      }
    yield
      val (first, second) = results
      second match
        case Right(evts) =>
          assertEquals(invokedArgs(evts), invokedArgs(first), "cached commit replayed")
          val _ = assertRedactionPlaceholder(invokedArgs(evts).get("secret"))
        case Left(err) => fail(s"retry must serve the cache, got $err")
  }

  test("same clientReqId + DIFFERENT secret trips CLIENT_REQ_ID_CONFLICT (keyed placeholder)") {
    for
      opts <- freshOpts
      outcome <- Runtime.create(opts).use { rt =>
        for
          _ <- rt.invoke(Join, JoinArgs("lobby", RealSecret), clientReqId = ClientReqId("cf"))
          second <- rt
            .invoke(Join, JoinArgs("lobby", OtherSecret), clientReqId = ClientReqId("cf"))
            .attempt
        yield second
      }
    yield outcome match
      case Left(e: CommandRejectedError) =>
        assertEquals(e.errors.map(OperationError.code), List("CLIENT_REQ_ID_CONFLICT"))
        // The conflicting duplicate never ran: the second secret must NOT be registered.
        assertEquals(
          PresenceRegistry
            .claim(OtherSecret.value, Instant.now()),
          None
        )
      case other => fail(s"expected CLIENT_REQ_ID_CONFLICT, got $other")
  }

  test("renaming codec on a sensitive-args command is rejected fail-closed, nothing persisted") {
    for
      opts <- freshOpts
      outcome <- Runtime.create(opts).use { rt =>
        rt.invoke(Renamed, RenamedArgs("lobby", RealSecret), clientReqId = ClientReqId("rn1"))
          .attempt
      }
      log <- EventStore.readAll(opts.dbPath)
    yield
      outcome match
        case Left(e: CommandRejectedError) =>
          assertEquals(e.errors.map(OperationError.code), List("SENSITIVE_ARGS_CODEC_MISMATCH"))
        case other => fail(s"expected SENSITIVE_ARGS_CODEC_MISMATCH, got $other")
      // Fail-closed means fail-closed: no CommandInvoked, no CommandRejected — the encoded map
      // holds an unredactable secret, so NOTHING may reach the durable log.
      val persisted = log.collect {
        case ci: Event.CommandInvoked if ci.name == CommandName("renamed") => ci
        case cr: Event.CommandRejected if cr.name == CommandName("renamed") => cr
      }
      assertEquals(persisted, Nil)
  }

  test("Option fields: None (sensitive or not) does not trip the guard; Some(secret) redacts") {
    for
      opts <- freshOpts
      results <- Runtime.create(opts).use { rt =>
        for
          noneEvts <- rt.invoke(Opt, OptArgs("lobby", None, None), clientReqId = ClientReqId("o1"))
          someEvts <- rt.invoke(
            Opt,
            OptArgs("lobby", Some(RealSecret), Some("hi")),
            clientReqId = ClientReqId("o2")
          )
        yield (noneEvts, someEvts)
      }
    yield
      val (noneEvts, someEvts) = results
      // Nones encode to null and are dropped by encodeAsMap — absent keys never trip the guard.
      assertEquals(invokedArgs(noneEvts), Map("room" -> Json.fromString("lobby")))
      val someArgs = invokedArgs(someEvts)
      assertEquals(someArgs.get("room"), Some(Json.fromString("lobby")))
      assertEquals(someArgs.get("note"), Some(Json.fromString("hi")))
      val _ = assertRedactionPlaceholder(someArgs.get("secret"))
  }

  test("effect trace redacts the secret param (keyed form), keeps the subject visible") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { rt =>
        rt.invoke(Join, JoinArgs("lobby", RealSecret), clientReqId = ClientReqId("t1"))
      }
      traces <- readTraces(opts.dbPath)
      trace = traces match
        case List(t) => t
        case other => fail(s"expected exactly one trace line, got $other")
    yield
      val args = registerEntry(trace).hcursor
        .downField("args")
        .as[Json]
        .toOption
        .flatMap(_.asObject)
        .getOrElse(fail(s"no args object in $trace"))
      val _ = assertRedactionPlaceholder(args("secret"))
      assertEquals(args("subject"), Some(Json.fromString(Subject)), "subject stays visible")
  }

  test("trace placeholder is keyed: same secret → same placeholder, different → different") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { rt =>
        for
          _ <- rt.invoke(Join, JoinArgs("lobby", RealSecret), clientReqId = ClientReqId("f1"))
          _ <- rt.invoke(Join, JoinArgs("den", RealSecret), clientReqId = ClientReqId("f2"))
          _ <- rt.invoke(Join, JoinArgs("lobby", OtherSecret), clientReqId = ClientReqId("f3"))
        yield ()
      }
      traces <- readTraces(opts.dbPath)
    yield
      def placeholderFor(reqId: String): String =
        val trace = traces
          .find(_.hcursor.get[String]("clientReqId").toOption.contains(reqId))
          .getOrElse(fail(s"no trace line for $reqId in $traces"))
        assertRedactionPlaceholder(
          registerEntry(trace).hcursor.downField("args").downField("secret").as[Json].toOption
        )
      assertEquals(placeholderFor("f1"), placeholderFor("f2"), "same secret → same placeholder")
      assertNotEquals(
        placeholderFor("f1"),
        placeholderFor("f3"),
        "different secret → different placeholder"
      )
  }

  test("command with no sensitive field: argsMap is the full unredacted encoding (unchanged)") {
    for
      opts <- freshOpts
      events <- Runtime.create(opts).use { rt =>
        rt.invoke(Plain, PlainArgs("lobby", "hello"), clientReqId = ClientReqId("p1"))
      }
    yield
      val args = invokedArgs(events)
      assertEquals(
        args,
        Map("room" -> Json.fromString("lobby"), "note" -> Json.fromString("hello"))
      )
  }
