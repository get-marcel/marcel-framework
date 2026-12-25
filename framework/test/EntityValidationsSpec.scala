package marcel.test

import munit.FunSuite

/** Compile-time error coverage for the new `MarcelEntity` macro validations introduced with the
  * entity-as-value API:
  *
  *   - every `derives MarcelEntity` case class must `extends Entity[Self]` (lets the framework
  *     reach `.id` generically and brings the `.update`/`.delete` extensions into scope);
  *   - the names `update` and `delete` are reserved on derived entities (collide with the
  *     framework's extension methods on `Entity[Self]`).
  *
  * Both checks run LAST in the macro so the per-field error messages tested by
  * `MarcelEntityDeriveSpec` still surface first when both classes of error apply.
  */
class EntityValidationsSpec extends FunSuite:

  test("rejects a `derives MarcelEntity` case class that does not extend Entity[Self]"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import java.time.Instant

      case class Foo(
          id: RefTo[Foo],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives MarcelCodec, MarcelEntity
    """)
    assert(errors.nonEmpty, "expected the macro to reject a case class missing extends Entity[Foo]")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("must extend Entity[Foo]"),
      s"error should pinpoint the missing marker trait, got: $msg"
    )
    assert(
      msg.contains("extends Entity[Foo]"),
      s"error should include a copy-pasteable hint, got: $msg"
    )
    assert(
      msg.contains("entity.update") && msg.contains("entity.delete"),
      s"error should explain what the marker unlocks, got: $msg"
    )

  test("rejects a case class that declares a method named `update` (reserved)"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import java.time.Instant

      case class Bar(
          id: RefTo[Bar],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) extends Entity[Bar] derives MarcelCodec, MarcelEntity:
        def update(suffix: String): Bar = this.copy(name = name + suffix)
    """)
    assert(errors.nonEmpty, "expected the macro to reject a method named 'update'")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("'update'") && msg.contains("collides"),
      s"error should call out the reserved-name collision, got: $msg"
    )
    assert(
      msg.contains("updateXxx"),
      s"error should suggest a rename, got: $msg"
    )

  test("rejects a case class that declares a method named `delete` (reserved)"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import java.time.Instant

      case class Baz(
          id: RefTo[Baz],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) extends Entity[Baz] derives MarcelCodec, MarcelEntity:
        def delete(actor: String): Baz = this
    """)
    assert(errors.nonEmpty, "expected the macro to reject a method named 'delete'")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("'delete'") && msg.contains("collides"),
      s"error should call out the reserved-name collision, got: $msg"
    )
    assert(
      msg.contains("deleteXxx"),
      s"error should suggest a rename, got: $msg"
    )

  test("specific per-field errors still fire BEFORE the extends Entity[Self] check"):
    // The new structural-trait check runs LAST in the macro so that the more actionable
    // field-level guidance (`must end in 'Id'`, missing accessors, etc.) surfaces first when
    // both classes of error apply. Lock the ordering: a case class that's BOTH missing the
    // marker AND has a bad ref-field shape should report the ref-field error, not the marker.
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import java.time.Instant

      case class Owner(
          id: RefTo[Owner],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives MarcelCodec, MarcelEntity

      case class Item(
          id: RefTo[Item],
          createdAt: Instant,
          updatedAt: Instant,
          owner: RefTo[Owner]
      ) derives MarcelCodec, MarcelEntity
    """)
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("must end in 'Id'"),
      s"the per-field suffix error must still surface (ordering invariant), got: $msg"
    )

  test("rejects derives Codec.AsObject + MarcelEntity when the entity carries an Instant field"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.core.*
      import marcel.entity.*
      import java.time.Instant

      case class LegacyBooking(
          id: RefTo[LegacyBooking],
          createdAt: Instant,
          updatedAt: Instant,
          scheduledAt: Instant
      ) extends Entity[LegacyBooking] derives Codec.AsObject, MarcelEntity
    """)
    assert(errors.nonEmpty, "expected the macro to reject Codec.AsObject + Instant field")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("Instant"),
      s"error should name the Instant field, got: $msg"
    )
    assert(
      msg.contains("MarcelCodec"),
      s"error should point at the MarcelCodec fix, got: $msg"
    )
    assert(
      msg.contains("scheduledAt"),
      s"error should list the offending field name, got: $msg"
    )

  test("rejects derives Codec.AsObject + MarcelEntity when entity has Option[Instant]"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.core.*
      import marcel.entity.*
      import java.time.Instant

      case class LegacyReservation(
          id: RefTo[LegacyReservation],
          createdAt: Instant,
          updatedAt: Instant,
          cancelledAt: Option[Instant]
      ) extends Entity[LegacyReservation] derives Codec.AsObject, MarcelEntity
    """)
    assert(errors.nonEmpty, "expected the macro to reject Codec.AsObject + Option[Instant]")
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("cancelledAt") && msg.contains("MarcelCodec"),
      s"error should name field + suggest MarcelCodec, got: $msg"
    )

  test("accepts derives MarcelCodec + MarcelEntity on an entity with Instant"):
    // Happy path: MarcelCodec satisfies the check. Sanity regression.
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import java.time.Instant

      case class OkBooking(
          id: RefTo[OkBooking],
          createdAt: Instant,
          updatedAt: Instant,
          scheduledAt: Instant
      ) extends Entity[OkBooking] derives MarcelCodec, MarcelEntity

      val _ = MarcelEntity.of[OkBooking]
    """)
    assert(errors.isEmpty, s"expected no errors with MarcelCodec, got: $errors")

  test("accepts a fully-formed entity with extends Entity[Self] and no reserved names"):
    // Sanity / regression: the macro must NOT false-positive on a well-formed entity. If this
    // ever fires errors, the macro broke a happy path.
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import io.circe.Codec
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import java.time.Instant

      case class Ok(
          id: RefTo[Ok],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) extends Entity[Ok] derives MarcelCodec, MarcelEntity

      val _ = MarcelEntity.of[Ok]
    """)
    assert(errors.isEmpty, s"expected no errors on a well-formed entity, got: $errors")
