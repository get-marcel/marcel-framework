package marcel.test

import cats.effect.IO
import io.circe.{Codec, Encoder, Json}
import marcel.boot.*
import marcel.core.*
import marcel.entity.ShownRows
import marcel.forms.*
import marcel.handlers.*
import marcel.policy.*
import marcel.read.*
import marcel.runtime.*
import marcel.server.*
import marcel.effects.{Clock, CommandPortRegistry, SystemClock}

import java.nio.file.Files as JFiles
import munit.CatsEffectSuite
import marcel.i18n.TestMessages

class CommandValidationRuntimeSpec extends CatsEffectSuite:

  final case class ValidatedArgs(name: String, capacity: Int) derives Codec.AsObject

  object ValidatedArgs:
    given MarcelValidator[ValidatedArgs] =
      MarcelValidator[ValidatedArgs] { value =>
        List(
          Option.when(value.name.trim.isEmpty)(
            ValidationError.Field("name", ValidationCode.MustBeNonEmpty)
          ),
          Option.when(value.capacity <= 0)(
            ValidationError.Field("capacity", ValidationCode.MustBePositive)
          )
        ).flatten
      }

  private object ValidatedSpec extends CommandSpec[Any, Unit, ValidatedArgs, Unit]:
    override val name: CommandName = CommandName("validated")
    def access: AccessRule[Any, Unit, ValidatedArgs, Unit] = AccessRule.public[Any, ValidatedArgs]
    def validate(args: ValidatedArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: ValidatedArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  private object ValidatedHandler
      extends CommandHandler[Any, Unit, Any, ValidatedArgs, Unit](ValidatedSpec):
    def handle(args: ValidatedArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      Right(Nil)

  // The skeleton's `Handler[A]` alias MUST declare `(using MarcelValidator[A])` and let it flow
  // to CommandHandler. That defers validator resolution to the concrete handler object, where
  // `A` is known and the args companion's custom given wins. Without the clause, the implicit
  // is resolved at the alias definition (with `A` abstract), binds the global no-op default,
  // and every command's custom validation is silently skipped server-side.
  private abstract class AliasHandler[A](s: CommandSpec[Any, Unit, A, Unit])(using
      MarcelValidator[A]
  ) extends CommandHandler[Any, Unit, Any, A, Unit](s)

  private object AliasValidatedHandler extends AliasHandler[ValidatedArgs](ValidatedSpec):
    def handle(args: ValidatedArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      Right(Nil)

  test("alias-style handler with forwarded validator still enforces the args validator"):
    val result = AliasValidatedHandler.handleOn(
      TypedDb.detached(Map.empty),
      ValidatedArgs(name = " ", capacity = 0),
      actor = None,
      ports = (),
      clock = SystemClock,
      authContext = (),
      reader = RowReader.EveryRow,
      shown = ShownRows.Unplaced
    )
    result match
      case Left(errors) =>
        assertEquals(errors.map(_.code), List("MUST_BE_NON_EMPTY", "MUST_BE_POSITIVE"))
      case Right(drafts) =>
        fail(s"expected the companion validator to reject the args, got $drafts")

  final case class InvalidWriteArgs() derives Codec.AsObject

  private object InvalidWriteSpec extends CommandSpec[Any, Unit, InvalidWriteArgs, Unit]:
    override val name: CommandName = CommandName("invalid_write")
    def access: AccessRule[Any, Unit, InvalidWriteArgs, Unit] =
      AccessRule.public[Any, InvalidWriteArgs]
    def validate(args: InvalidWriteArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: InvalidWriteArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  private object InvalidWriteHandler
      extends CommandHandler[Any, Unit, Any, InvalidWriteArgs, Unit](InvalidWriteSpec):
    def handle(args: InvalidWriteArgs, proof: Unit, ports: Any)(using
        db: TypedDb[Any]
    ): Either[OperationError, List[EventDraft]] =
      Right(
        List(
          EventDraft.EntityCreated(
            EntityName("thing"),
            Map("name" -> Json.fromString(""), "capacity" -> Json.fromInt(0))
          )
        )
      )

  final case class CapacityArgs(name: String) derives Codec.AsObject

  // A stateful business rule that lives ONLY in the spec's `validate` — the handler is a
  // pureHandler, so nothing else guards the write. This is the Phase A contract: the server
  // runs `validate` inside the lock, so a direct POST cannot bypass it.
  private object CapacityGuardedSpec extends CommandSpec[Any, Unit, CapacityArgs, Unit]:
    override val name: CommandName = CommandName("capacity_guarded")
    def access: AccessRule[Any, Unit, CapacityArgs, Unit] = AccessRule.public[Any, CapacityArgs]
    def validate(args: CapacityArgs, db: TypedDb[Any], clock: Clock): List[OperationError] =
      val current = db.rawDb.get(EntityName("thing")).map(_.size).getOrElse(0)
      if current >= 2 then
        List(OperationError.Form("CAPACITY_FULL", TestMessages.text("no more room")))
      else Nil
    def optimisticHint(args: CapacityArgs, db: TypedDb[Any]): List[EventDraft] =
      List(
        EventDraft.EntityCreated(
          EntityName("thing"),
          Map("name" -> Json.fromString(args.name), "capacity" -> Json.fromInt(1))
        )
      )

  private val CapacityGuardedHandler = pureHandler(CapacityGuardedSpec)

  private val thingDef = EntityDef[Json](
    name = EntityName("thing"),
    fields = Map(
      "name" -> FieldDef.Str(required = true),
      "capacity" -> FieldDef.Num(required = true, kind = NumberKind.Decimal)
    ),
    fieldConstraints = Map(
      "name" -> List(FieldConstraint.NonBlank),
      "capacity" -> List(FieldConstraint.Positive)
    )
  )

  private def freshOpts: IO[RuntimeOptions[Unit, Unit, Unit]] =
    IO(JFiles.createTempFile("command-validation-runtime-spec-", ".db")).map { p =>
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = ReadPolicy.denyAll,
        authContextEncoder = io.circe.Encoder.encodeUnit,
        dbPath = p,
        entities = List(thingDef),
        ports = (),
        handlers = List(ValidatedHandler, InvalidWriteHandler, CapacityGuardedHandler)
      )
    }

  test("runtime persists all command arg validation errors from invokeByName"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        val payload =
          Json.obj("name" -> Json.fromString("   "), "capacity" -> Json.fromInt(0))
        for
          attempt <- runtime
            .invokeByName(
              CommandName("validated"),
              payload,
              clientReqId = ClientReqId("client-invalid")
            )
            .attempt
          errors <- attempt match
            case Left(err: CommandRejectedError) => IO.pure(err.errors)
            case Left(other) =>
              IO.raiseError(new AssertionError(s"expected CommandRejectedError, got $other"))
            case Right(events) =>
              IO.raiseError(new AssertionError(s"expected rejection, got $events"))
        yield assertEquals(errors.map(_.code), List("MUST_BE_NON_EMPTY", "MUST_BE_POSITIVE"))
      }
    yield ()

  test("spec.validate runs server-side — direct invokeByName cannot bypass a stateful rule"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        def call(i: Int) = runtime.invokeByName(
          CommandName("capacity_guarded"),
          Json.obj("name" -> Json.fromString(s"thing-$i")),
          clientReqId = ClientReqId(s"cap-$i")
        )
        for
          _ <- call(1)
          _ <- call(2)
          attempt <- call(3).attempt
          errors <- attempt match
            case Left(err: CommandRejectedError) => IO.pure(err.errors)
            case Left(other) =>
              IO.raiseError(new AssertionError(s"expected CommandRejectedError, got $other"))
            case Right(events) =>
              IO.raiseError(new AssertionError(s"expected rejection, got $events"))
          db <- runtime.state
        yield
          assertEquals(errors.map(_.code), List("CAPACITY_FULL"))
          assertEquals(db.get(EntityName("thing")).map(_.size), Some(2))
      }
    yield ()

  test("runtime persists all writer field validation errors from handler drafts"):
    for
      opts <- freshOpts
      _ <- Runtime.create(opts).use { runtime =>
        for
          attempt <- runtime
            .invoke(
              InvalidWriteHandler,
              InvalidWriteArgs(),
              clientReqId = ClientReqId("client-invalid-write")
            )
            .attempt
          errors <- attempt match
            case Left(err: CommandRejectedError) => IO.pure(err.errors)
            case Left(other) =>
              IO.raiseError(new AssertionError(s"expected CommandRejectedError, got $other"))
            case Right(events) =>
              IO.raiseError(new AssertionError(s"expected rejection, got $events"))
        yield assertEquals(errors.map(_.code), List("MUST_BE_NON_EMPTY", "MUST_BE_POSITIVE"))
      }
    yield ()
