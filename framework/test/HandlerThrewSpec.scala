package marcel.test

import cats.effect.IO
import io.circe.{Codec, Encoder, Json}
import marcel.boot.*
import marcel.core.*
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.server.*
import marcel.effects.{Clock, CommandPortRegistry}

import java.nio.file.Files as JFiles
import munit.CatsEffectSuite

/** Defense-in-depth: handlers SHOULD return Either[OperationError, _] cleanly. If one throws anyway
  * — an agent slipping in `db.find(...).get`, an integer overflow, anything — the writer fiber must
  * convert that into a OperationError with code "HANDLER_THREW" instead of crashing the runtime.
  */
class HandlerThrewSpec extends CatsEffectSuite:

  final case class ExplodeArgs(message: String) derives Codec.AsObject

  private object ExplodeSpec extends CommandSpec[Any, Unit, ExplodeArgs, Unit]:
    override val name: CommandName = CommandName("explode")
    def access: AccessRule[Any, Unit, ExplodeArgs, Unit] = AccessRule.public[Any, ExplodeArgs]
    def validate(args: ExplodeArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: ExplodeArgs, db: TypedDb[Any]) = Nil

  /** Always throws inside `handle` — simulates an agent's accidental partial function. */
  object Explode extends CommandHandler[Any, Unit, Any, ExplodeArgs, Unit](ExplodeSpec):
    def handle(args: ExplodeArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      throw new NoSuchElementException(args.message)

  private object RecurseSpec extends CommandSpec[Any, Unit, ExplodeArgs, Unit]:
    override val name: CommandName = CommandName("recurse")
    def access: AccessRule[Any, Unit, ExplodeArgs, Unit] = AccessRule.public[Any, ExplodeArgs]
    def validate(args: ExplodeArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: ExplodeArgs, db: TypedDb[Any]) = Nil

  object Recurse extends CommandHandler[Any, Unit, Any, ExplodeArgs, Unit](RecurseSpec):
    def handle(args: ExplodeArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      Either.cond(
        EndlessRecursion.depth(0) < 0,
        Nil,
        OperationError.defect(DefectCode.MissingSecret, "")
      )

  private object MisconfiguredSpec extends CommandSpec[Any, Unit, ExplodeArgs, Unit]:
    override val name: CommandName = CommandName("misconfigured")
    def access: AccessRule[Any, Unit, ExplodeArgs, Unit] = AccessRule.public[Any, ExplodeArgs]
    def validate(args: ExplodeArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: ExplodeArgs, db: TypedDb[Any]) = Nil

  object Misconfigured extends CommandHandler[Any, Unit, Any, ExplodeArgs, Unit](MisconfiguredSpec):
    def handle(args: ExplodeArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      Left(OperationError.defect(DefectCode.MissingSecret, args.message))

  private object DenySpec extends CommandSpec[Any, Unit, ExplodeArgs, Unit]:
    override val name: CommandName = CommandName("deny")
    def access: AccessRule[Any, Unit, ExplodeArgs, Unit] = AccessRule.public[Any, ExplodeArgs]
    def validate(args: ExplodeArgs, db: TypedDb[Any], clock: Clock) = Nil
    def optimisticHint(args: ExplodeArgs, db: TypedDb[Any]) = Nil

  object Deny extends CommandHandler[Any, Unit, Any, ExplodeArgs, Unit](DenySpec):
    def handle(args: ExplodeArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      Left(OperationError.Permission(FrameworkErrors.MissingSecret, app.Copy.signIn))

  object Allow extends CommandHandler[Any, Unit, Any, ExplodeArgs, Unit](DenySpec):
    def handle(args: ExplodeArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] = Right(Nil)

  object RecursiveKey extends CommandHandler[Any, Unit, Any, ExplodeArgs, Unit](DenySpec):
    override def serializationKey(args: ExplodeArgs): Option[String] =
      Some(EndlessRecursion.depth(0).toString)
    def handle(args: ExplodeArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] = Right(Nil)

  private val thingDef = EntityDef[Json](
    name = EntityName("thing"),
    fields = Map("name" -> FieldDef.Str(required = true))
  )

  private def freshOpts: IO[RuntimeOptions[Unit, Unit, Unit]] =
    IO(JFiles.createTempFile("handler-threw-spec-", ".db")).map { p =>
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = p,
        entities = List(thingDef),
        ports = (),
        handlers = List(Explode, Recurse, Misconfigured, Deny)
      )
    }

  test("handler that throws is converted to OperationError(HANDLER_THREW), runtime stays alive") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          // The throw inside Explode.handle must surface as a CommandRejectedError
          // (the runtime's normal way of communicating OperationError to the caller),
          // NOT propagate as the original NoSuchElementException.
          err <- runtime
            .invoke(Explode, ExplodeArgs("kaboom"), clientReqId = ClientReqId("client-A"))
            .attempt
          rej <- err match
            case Left(e: CommandRejectedError) =>
              e.errors.headOption match
                case Some(ce) => IO.pure(ce)
                case None =>
                  IO.raiseError(new AssertionError("CommandRejectedError with no errors"))
            case Left(other) =>
              IO.raiseError(new AssertionError(s"expected CommandRejectedError, got $other"))
            case Right(events) =>
              IO.raiseError(new AssertionError(s"expected failure, got $events"))
          _ = assertEquals(OperationError.code(rej), "HANDLER_THREW")
          _ = assertEquals(
            OperationError.diagnosticLine(rej),
            "HANDLER_THREW: Handler 'explode' failed: NoSuchElementException: kaboom"
          )

          // Runtime is still healthy: we can issue another command afterwards.
          // (Will also be rejected since Explode is the only handler, but the
          // call must complete cleanly, not deadlock or crash.)
          _ <- runtime
            .invoke(Explode, ExplodeArgs("again"), clientReqId = ClientReqId("client-B"))
            .attempt
          // The rejection landed in the log as `command.rejected` for audit.
          db <- runtime.state
        yield assertEquals(db.getOrElse(EntityName("thing"), Map.empty).size, 0)
      }
    yield ()
  }

  test("endless recursion in a handler rejects its command, and the runtime goes on") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          rejected <- runtime
            .invoke(Recurse, ExplodeArgs("deep"), clientReqId = ClientReqId("client-A"))
            .attempt
          next <- runtime
            .invoke(Explode, ExplodeArgs("next"), clientReqId = ClientReqId("client-B"))
            .attempt
        yield
          assertEquals(
            defectLines(rejected),
            List(
              "HANDLER_THREW: Handler 'recurse' failed: AppCodeFailure: java.lang.StackOverflowError"
            )
          )
          assertEquals(
            defectLines(next),
            List("HANDLER_THREW: Handler 'explode' failed: NoSuchElementException: next")
          )
      }
    yield ()
  }

  test("endless recursion in a serialization key fails its command, typed or by name") {
    freshOpts.flatMap(opts =>
      Runtime.create(opts.copy(handlers = List(RecursiveKey))).use { runtime =>
        for
          typed <- runtime
            .invoke(RecursiveKey, ExplodeArgs("a"), clientReqId = ClientReqId("client-A"))
            .attempt
          named <- runtime
            .invokeByName(
              RecursiveKey.name,
              Json.obj("message" -> Json.fromString("b")),
              clientReqId = ClientReqId("client-B")
            )
            .attempt
        yield List(typed, named).foreach(outcome =>
          assertEquals(
            outcome.left.map(_.toString),
            Left("java.lang.StackOverflowError")
          )
        )
      }
    )
  }

  private def defectLines(outcome: Either[Throwable, Any]): List[String] = outcome match
    case Left(rejection: CommandRejectedError) =>
      rejection.errors.map(OperationError.diagnosticLine)
    case other => fail(s"expected a rejected command, got $other")

  test("handler throw lands on the runtime's incident ring") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          _ <- runtime
            .invoke(Explode, ExplodeArgs("kaboom"), clientReqId = ClientReqId("client-A"))
            .attempt
          (cursor, incidents) = runtime.incidents.since(0L)
          _ = assertEquals(incidents.map(i => (i.kind, i.name)), List(("handler", "explode")))
          _ = assert(
            incidents.head.message.contains("NoSuchElementException"),
            s"incident message should carry the exception class: ${incidents.head.message}"
          )
          _ = assert(
            incidents.head.detail.exists(_.nonEmpty),
            "incident should carry a stack detail"
          )
          // The dedupe/replay path (same clientReqId) serves the cached rejection WITHOUT
          // re-running the handler — no second incident.
          _ <- runtime
            .invoke(Explode, ExplodeArgs("kaboom"), clientReqId = ClientReqId("client-A"))
            .attempt
          _ = assertEquals(runtime.incidents.since(0L)._2.map(_.count), List(1))
          // A fresh invocation throws again and DEDUPES into the same entry under a new cursor.
          _ <- runtime
            .invoke(Explode, ExplodeArgs("kaboom"), clientReqId = ClientReqId("client-B"))
            .attempt
          (cursor2, after) = runtime.incidents.since(0L)
          _ = assertEquals(after.map(_.count), List(2))
          _ = assert(cursor2 > cursor, "dedupe re-mints under a fresh cursor")
        yield ()
      }
    yield ()
  }

  test("a returned defect lands on the incident ring with its diagnostic line") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          _ <- runtime
            .invoke(
              Misconfigured,
              ExplodeArgs("STRIPE_KEY is not set"),
              clientReqId = ClientReqId("client-A")
            )
            .attempt
          incidents = runtime.incidents.since(0L)._2
        yield assertEquals(
          incidents.map(incident => (incident.kind, incident.name, incident.message)),
          List(("defect", "misconfigured", "MISSING_SECRET: STRIPE_KEY is not set"))
        )
      }
    yield ()
  }

  test("arguments that are not a JSON object land on the incident ring as a defect") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          attempt <- runtime
            .invokeByName(DenySpec.name, Json.arr(), clientReqId = ClientReqId("not-an-object"))
            .attempt
          incidents = runtime.incidents.since(0L)._2
        yield
          attempt match
            case Left(CommandRejectedError(errors)) =>
              assertEquals(errors.map(OperationError.code), List("INVALID_ARGS"))
            case other => fail(s"expected CommandRejectedError, got $other")
          assertEquals(
            incidents.map(incident => (incident.kind, incident.name, incident.message)),
            List(
              (
                "defect",
                "deny",
                "INVALID_ARGS: invalid args: command arguments must be a JSON object"
              )
            )
          )
      }
    yield ()
  }

  test("a clientReqId reused for other arguments lands on the incident ring as a defect") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          _ <- runtime
            .invoke(Deny, ExplodeArgs("first"), clientReqId = ClientReqId("reused"))
            .attempt
          attempt <- runtime
            .invoke(Deny, ExplodeArgs("second"), clientReqId = ClientReqId("reused"))
            .attempt
          incidents = runtime.incidents.since(0L)._2
        yield
          attempt match
            case Left(CommandRejectedError(errors)) =>
              assertEquals(errors.map(OperationError.code), List("CLIENT_REQ_ID_CONFLICT"))
            case other => fail(s"expected CommandRejectedError, got $other")
          assertEquals(
            incidents.map(incident => (incident.kind, incident.name, incident.message)),
            List(
              (
                "defect",
                "deny",
                "CLIENT_REQ_ID_CONFLICT: clientReqId 'reused' was already used with a different " +
                  "command/args"
              )
            )
          )
      }
    yield ()
  }

  test("an app refusal with a defect's code replays its kind and copy after a restart") {
    def denied(runtime: Runtime[IO, Unit, Unit, Unit]): IO[List[OperationError]] =
      runtime
        .invokeByName(
          DenySpec.name,
          Encoder[ExplodeArgs].apply(ExplodeArgs("x")),
          clientReqId = ClientReqId("deny-1")
        )
        .attempt
        .flatMap {
          case Left(e: CommandRejectedError) => IO.pure(e.errors)
          case other =>
            IO.raiseError(new AssertionError(s"expected CommandRejectedError, got $other"))
        }
    val expected = List(OperationError.Permission(FrameworkErrors.MissingSecret, app.Copy.signIn))
    for
      opts <- freshOpts
      first <- Runtime.create(opts).use(denied)
      afterRestart <- Runtime.create(opts.copy(handlers = List(Allow))).use(denied)
    yield
      assertEquals(first, expected)
      assertEquals(afterRestart, expected)
  }

  test("rejected-by-throw is replayed deterministically by clientReqId") {
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          err1 <- runtime
            .invoke(Explode, ExplodeArgs("first"), clientReqId = ClientReqId("dup"))
            .attempt
          err2 <- runtime
            .invoke(Explode, ExplodeArgs("first"), clientReqId = ClientReqId("dup"))
            .attempt
          rej1 <- err1 match
            case Left(e: CommandRejectedError) => IO.pure(e.errors)
            case other =>
              IO.raiseError(new AssertionError(s"expected CommandRejectedError, got $other"))
          rej2 <- err2 match
            case Left(e: CommandRejectedError) => IO.pure(e.errors)
            case other =>
              IO.raiseError(new AssertionError(s"expected CommandRejectedError, got $other"))
          _ = assertEquals(rej1.map(OperationError.code), List("HANDLER_THREW"))
          _ = assertEquals(rej2.map(OperationError.code), List("HANDLER_THREW"))
          _ = assertEquals(rej1.map(OperationError.message), rej2.map(OperationError.message))
        yield ()
      }
    yield ()
  }
