package marcel.test

import marcel.handlers.*
import munit.FunSuite

/** Lint C (compile-time): `MarcelApp[S, Ports, H]`'s handlers tuple must respect the framework's
  * naming convention.
  *
  *   - The args+spec class is `<X>Command` (e.g. `CreateItemCommand`).
  *   - The matching handler is `<X>Handler` (e.g. `CreateItemHandler`) — NOT `<X>CommandHandler`.
  *
  * The check fires when `MarcelApp[S, Ports, H]`'s `HandlersConvention[S, Ports, H]` summon
  * elaborates at the subclass site. Anonymous handlers (e.g. `pureHandler(spec)` results) are
  * exempt — the convention only applies to named handler classes/objects. Uniqueness falls out of
  * the naming rule itself (two distinct handlers for the same spec would need the same name).
  */
class HandlersConventionSpec extends FunSuite:

  test("rejects a handler whose spec class doesn't end in `Command`"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.handlers.*
      import marcel.policy.*
      import marcel.read.*
      import marcel.runtime.*
      import java.time.Instant

      case class Item(
          id: RefTo[Item],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives MarcelCodec, MarcelEntity

      case class Schema(items: Item)

      case class CreateItem(name: String) derives Codec.AsObject

      object CreateItem extends CommandSpec[Schema, Unit, CreateItem, Unit]:
        def validate(args: CreateItem, db: TypedDb[Schema], clock: marcel.effects.Clock) = Nil
        def optimisticHint(args: CreateItem, db: TypedDb[Schema]) = Nil
        def access: AccessRule[Schema, Unit, CreateItem, Unit] = AccessRule.public[Schema, CreateItem]

      object CreateItemHandler extends CommandHandler[Schema, Unit, Any, CreateItem, Unit](CreateItem):
        def handle(args: CreateItem, proof: Unit, ports: Any)(using db: TypedDb[Schema]) =
          Right(Nil)

      summon[HandlersConvention[Schema, Any, (CreateItemHandler.type *: EmptyTuple)]]
    """)
    assert(errors.nonEmpty, "expected the macro to reject a spec missing the Command suffix")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("must end in 'Command'"),
      s"error should mention the suffix rule, got: $msg"
    )
    assert(
      msg.contains("CreateItem"),
      s"error should name the offending spec, got: $msg"
    )

  test("rejects a handler whose name is `XxxCommandHandler` instead of `XxxHandler`"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.handlers.*
      import marcel.policy.*
      import marcel.read.*
      import marcel.runtime.*
      import java.time.Instant

      case class Item(
          id: RefTo[Item],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives MarcelCodec, MarcelEntity

      case class Schema(items: Item)

      case class CreateItemCommand(name: String) derives Codec.AsObject

      object CreateItemCommand extends CommandSpec[Schema, Unit, CreateItemCommand, Unit]:
        def validate(args: CreateItemCommand, db: TypedDb[Schema], clock: marcel.effects.Clock) = Nil
        def optimisticHint(args: CreateItemCommand, db: TypedDb[Schema]) = Nil
        def access: AccessRule[Schema, Unit, CreateItemCommand, Unit] =
          AccessRule.public[Schema, CreateItemCommand]

      object CreateItemCommandHandler
          extends CommandHandler[Schema, Unit, Any, CreateItemCommand, Unit](CreateItemCommand):
        def handle(args: CreateItemCommand, proof: Unit, ports: Any)(using db: TypedDb[Schema]) =
          Right(Nil)

      summon[HandlersConvention[Schema, Any, (CreateItemCommandHandler.type *: EmptyTuple)]]
    """)
    assert(errors.nonEmpty, "expected rejection of `CreateItemCommandHandler` shape")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("must be named 'CreateItemHandler'"),
      s"error should suggest the correct name, got: $msg"
    )
    assert(
      msg.contains("NOT '<X>CommandHandler'"),
      s"error should call out the wrong shape explicitly, got: $msg"
    )

  test("accepts a properly named handler tuple"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.handlers.*
      import marcel.policy.*
      import marcel.read.*
      import marcel.runtime.*
      import java.time.Instant

      case class Item(
          id: RefTo[Item],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) extends Entity[Item] derives MarcelCodec, MarcelEntity

      case class Schema(items: Item)

      case class CreateItemCommand(name: String) derives Codec.AsObject

      object CreateItemCommand extends CommandSpec[Schema, Unit, CreateItemCommand, Unit]:
        def validate(args: CreateItemCommand, db: TypedDb[Schema], clock: marcel.effects.Clock) = Nil
        def optimisticHint(args: CreateItemCommand, db: TypedDb[Schema]) = Nil
        def access: AccessRule[Schema, Unit, CreateItemCommand, Unit] =
          AccessRule.public[Schema, CreateItemCommand]

      object CreateItemHandler extends CommandHandler[Schema, Unit, Any, CreateItemCommand, Unit](CreateItemCommand):
        def handle(args: CreateItemCommand, proof: Unit, ports: Any)(using db: TypedDb[Schema]) =
          Right(Nil)

      summon[HandlersConvention[Schema, Any, (CreateItemHandler.type *: EmptyTuple)]]
    """)
    assert(
      errors.isEmpty,
      s"expected the macro to accept a conventional pair, got: ${errors.map(_.message).mkString("\n")}"
    )

  test("accepts an empty handler tuple via the empty given (no macro fired)"):
    // EmptyTuple is conventional by definition. The `given empty` short-circuits the macro.
    summon[HandlersConvention[Any, Any, EmptyTuple]]
    // No assertion needed — the summon compiling is the test.

  test("accepts a named PureHandler subclass"):
    // PureHandler is a named CommandHandler subclass with `final def handle`. The
    // handlers-convention macro should treat it like any other named handler — the
    // `<X>Command` + `<X>Handler` rule applies.
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.handlers.*
      import marcel.policy.*
      import marcel.read.*
      import marcel.runtime.*
      import java.time.Instant

      case class Item(
          id: RefTo[Item],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) extends Entity[Item] derives MarcelCodec, MarcelEntity

      case class Schema(items: Item)

      case class CreateItemCommand(name: String) derives Codec.AsObject

      object CreateItemCommand extends CommandSpec[Schema, Unit, CreateItemCommand, Unit]:
        def validate(args: CreateItemCommand, db: TypedDb[Schema], clock: marcel.effects.Clock) = Nil
        def optimisticHint(args: CreateItemCommand, db: TypedDb[Schema]) = Nil
        def access: AccessRule[Schema, Unit, CreateItemCommand, Unit] =
          AccessRule.public[Schema, CreateItemCommand]

      object CreateItemHandler extends PureHandler[Schema, Unit, CreateItemCommand](CreateItemCommand)

      summon[HandlersConvention[Schema, Any, (CreateItemHandler.type *: EmptyTuple)]]
    """)
    assert(
      errors.isEmpty,
      s"expected the macro to accept a named PureHandler, got: ${errors.map(_.message).mkString("\n")}"
    )

  test("rejects a misnamed PureHandler subclass"):
    // Misnaming a PureHandler should produce the same `<X>Command + <X>Handler` error
    // as misnaming a regular Handler — the naming rule doesn't care which subclass form
    // is used, only that the name pair matches.
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.handlers.*
      import marcel.policy.*
      import marcel.read.*
      import marcel.runtime.*
      import java.time.Instant

      case class Item(
          id: RefTo[Item],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) extends Entity[Item] derives MarcelCodec, MarcelEntity

      case class Schema(items: Item)

      case class CreateItemCommand(name: String) derives Codec.AsObject

      object CreateItemCommand extends CommandSpec[Schema, Unit, CreateItemCommand, Unit]:
        def validate(args: CreateItemCommand, db: TypedDb[Schema], clock: marcel.effects.Clock) = Nil
        def optimisticHint(args: CreateItemCommand, db: TypedDb[Schema]) = Nil
        def access: AccessRule[Schema, Unit, CreateItemCommand, Unit] =
          AccessRule.public[Schema, CreateItemCommand]

      object CreateItemCommandHandler
          extends PureHandler[Schema, Unit, CreateItemCommand](CreateItemCommand)

      summon[HandlersConvention[Schema, Any, (CreateItemCommandHandler.type *: EmptyTuple)]]
    """)
    assert(errors.nonEmpty, "expected rejection of misnamed PureHandler subclass")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("must be named 'CreateItemHandler'"),
      s"error should suggest the correct name, got: $msg"
    )
