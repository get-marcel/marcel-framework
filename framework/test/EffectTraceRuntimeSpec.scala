package marcel.test

import cats.effect.IO
import io.circe.{Codec, Json}
import io.circe.parser.parse
import marcel.boot.*
import marcel.core.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.server.*
import marcel.effects.{Clock, CommandPortRegistry}
import munit.CatsEffectSuite

import java.nio.file.{Files as JFiles, Path}
import scala.jdk.CollectionConverters.*

/** End-to-end coverage of effect tracing through the runtime: a command whose handler calls `_!`
  * ports leaves one line in the `effect-traces.jsonl` sidecar, joined to the command log by the
  * `CommandInvoked`/`CommandRejected` event id; rejected-by-throw commands are traced too (that's
  * where the debugging value concentrates); empty journals and dedup replays write nothing.
  */
class EffectTraceRuntimeSpec extends CatsEffectSuite:

  trait Charger:
    def charge_!(amountCents: Int): String
    def explode_!(reason: String): String

  class ChargerLive extends Charger:
    def charge_!(amountCents: Int): String = s"ch_$amountCents"
    def explode_!(reason: String): String = throw new IllegalStateException(reason)

  case class TraceFx(charger: Charger = new ChargerLive)

  final case class ChargeArgs(amount: Int) derives Codec.AsObject

  private object ChargeSpec extends CommandSpec[Any, Unit, ChargeArgs, Unit]:
    override val name: CommandName = CommandName("charge")
    def access: AccessRule[Any, Unit, ChargeArgs, Unit] = AccessRule.public[Any, ChargeArgs]
    def validate(args: ChargeArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: ChargeArgs, db: TypedDb[Any]) = Nil

  object Charge extends CommandHandler[Any, Unit, TraceFx, ChargeArgs, Unit](ChargeSpec):
    def handle(args: ChargeArgs, proof: Unit, ports: TraceFx)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val _ = ports.charger.charge_!(args.amount)
      Right(Nil)

  private object ChargeThenExplodeSpec extends CommandSpec[Any, Unit, ChargeArgs, Unit]:
    override val name: CommandName = CommandName("chargeThenExplode")
    def access: AccessRule[Any, Unit, ChargeArgs, Unit] = AccessRule.public[Any, ChargeArgs]
    def validate(args: ChargeArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: ChargeArgs, db: TypedDb[Any]) = Nil

  /** First call succeeds, second throws — the trace must carry entry 0 `ok` + entry 1 `threw`. */
  object ChargeThenExplode
      extends CommandHandler[Any, Unit, TraceFx, ChargeArgs, Unit](
        ChargeThenExplodeSpec
      ):
    def handle(args: ChargeArgs, proof: Unit, ports: TraceFx)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      val _ = ports.charger.charge_!(args.amount)
      val _ = ports.charger.explode_!("kaboom")
      Right(Nil)

  private object NoEffectSpec extends CommandSpec[Any, Unit, ChargeArgs, Unit]:
    override val name: CommandName = CommandName("noEffect")
    def access: AccessRule[Any, Unit, ChargeArgs, Unit] = AccessRule.public[Any, ChargeArgs]
    def validate(args: ChargeArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: ChargeArgs, db: TypedDb[Any]) = Nil

  object NoEffect extends PureHandler[Any, Unit, ChargeArgs](NoEffectSpec)

  // One temp directory per runtime: the sidecar is a *sibling* of the log file, so tests sharing
  // a directory would share (and pollute) one effect-traces.jsonl.
  private def freshOpts: IO[RuntimeOptions[Unit, TraceFx, Unit]] =
    IO(JFiles.createTempDirectory("effect-trace-spec-").resolve("app.db")).map { p =>
      RuntimeOptions[Unit, TraceFx, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(TraceFx()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = p,
        entities = Nil,
        ports = (),
        handlers = List(Charge, ChargeThenExplode, NoEffect)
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

  private def field(json: Json, name: String): String =
    json.hcursor.get[String](name).fold(err => throw new RuntimeException(err.message), identity)

  test("invoked command with effects: one sidecar line joined to the CommandInvoked event id") {
    for
      opts <- freshOpts
      events <- Runtime.create(opts).use { runtime =>
        runtime.invoke(Charge, ChargeArgs(500), clientReqId = ClientReqId("req-ok"))
      }
      traces <- readTraces(opts.dbPath)
      trace = traces match
        case List(t) => t
        case other => fail(s"expected exactly one trace line, got $other")
    yield
      assertEquals(field(trace, "cmd"), "charge")
      assertEquals(field(trace, "outcome"), "invoked")
      assertEquals(field(trace, "clientReqId"), "req-ok")
      assertEquals(field(trace, "cmdEventId"), events.head.envelope.id.value)
      val ports = trace.hcursor.downField("effects").as[List[Json]].getOrElse(Nil)
      assertEquals(
        ports.map(e => field(e, "port") -> field(e, "method")),
        List("charger" -> "charge_!")
      )
      assertEquals(
        ports.head.asObject.map(_.keys.toList),
        Some(List("seq", "port", "method", "resultType", "ms", "args", "result", "outcome"))
      )
      assertEquals(field(ports.head, "outcome"), "ok")
      assertEquals(
        ports.head.hcursor.downField("args").as[Json].toOption,
        Some(Json.obj("amountCents" -> Json.fromInt(500)))
      )
      assertEquals(
        ports.head.hcursor.downField("result").as[String].toOption,
        Some("ch_500")
      )
  }

  test("handler that throws mid-second-call: CommandRejected persisted AND trace with ok+threw") {
    for
      opts <- freshOpts
      err <- Runtime.create(opts).use { runtime =>
        runtime
          .invoke(ChargeThenExplode, ChargeArgs(7), clientReqId = ClientReqId("req-boom"))
          .attempt
      }
      _ = err match
        case Left(e: CommandRejectedError) =>
          assertEquals(e.errors.map(OperationError.code), List("HANDLER_THREW"))
        case other => fail(s"expected CommandRejectedError, got $other")
      traces <- readTraces(opts.dbPath)
      trace = traces match
        case List(t) => t
        case other => fail(s"expected exactly one trace line, got $other")
    yield
      assertEquals(field(trace, "cmd"), "chargeThenExplode")
      assertEquals(field(trace, "outcome"), "rejected")
      val ports = trace.hcursor.downField("effects").as[List[Json]].getOrElse(Nil)
      assertEquals(ports.map(e => field(e, "outcome")), List("ok", "threw"))
      val error = ports(1).hcursor.downField("error")
      assertEquals(error.get[String]("class").toOption, Some("java.lang.IllegalStateException"))
      assertEquals(error.get[String]("message").toOption, Some("kaboom"))
  }

  test("PureHandler command: no trace line") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        runtime.invoke(NoEffect, ChargeArgs(1), clientReqId = ClientReqId("req-pure"))
      }
      traces <- readTraces(opts.dbPath)
    yield assertEquals(traces, Nil)
  }

  test("dedup replay by clientReqId writes no second trace line") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          _ <- runtime.invoke(Charge, ChargeArgs(9), clientReqId = ClientReqId("dup"))
          _ <- runtime.invoke(Charge, ChargeArgs(9), clientReqId = ClientReqId("dup"))
        yield ()
      }
      traces <- readTraces(opts.dbPath)
    yield assertEquals(traces.size, 1)
  }
