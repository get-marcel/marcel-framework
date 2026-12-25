package marcel.test

import java.time.Instant

import io.circe.{Codec, Json}
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.evolution.*
import marcel.values.*
import munit.FunSuite

import java.time.LocalDate
import IntervalTestSupport.built

/** Covers the typed schema-evolution builder (`evolutionFor[E].addField/...`) and its macro-driven
  * compile-time type checks. Each typed step asserts an invariant against the CURRENT shape of
  * `E`'s case class:
  *
  *   - `addField`: field must exist on `E`; default's static type must be a subtype of the field
  *   - `removeField`: field must NOT exist on `E` (already deleted from the case class)
  *   - `renameField`: `from` gone, `to` present (both legs of the rename done in code)
  *   - `transformField`: field exists; lambda return type matches field type
  *
  * Positive tests assert the produced step. Negative tests use `typeCheckErrors` to assert a
  * compile error fires with a targeted message.
  */
class SchemaEvolutionMacroSpec extends FunSuite:

  enum Status derives Codec.AsObject:
    case Active, Archived

  case class Item(
      id: RefTo[Item],
      createdAt: Instant,
      updatedAt: Instant,
      name: String,
      priority: Int,
      status: Status
  ) extends Entity[Item] derives MarcelCodec, MarcelEntity

  test("addField appends an AddField step with the default encoded via the field's encoder"):
    val ev: SchemaEvolution = evolutionFor[Item].addField("name", "untitled").build
    assertEquals(ev.entity, EntityName("item"))
    assertEquals(ev.steps.size, 1)
    ev.steps.head match
      case SchemaEvolutionStep.AddField(n, d) =>
        assertEquals(n, "name")
        assertEquals(d, Json.fromString("untitled"))
      case other => fail(s"expected AddField, got $other")

  test("addField encodes a typed enum default via its derived Codec"):
    val ev: SchemaEvolution = evolutionFor[Item].addField("status", Status.Active).build
    ev.steps.head match
      case SchemaEvolutionStep.AddField(n, d) =>
        assertEquals(n, "status")
        // Status's derived Codec.AsObject encodes Active as a tagged object; we just check the
        // encoder is the one wired by the field's type — not the user's loose `Any` upcast.
        assert(d != Json.Null, s"default should be encoded, got Json.Null")
      case other => fail(s"expected AddField, got $other")

  case class Stay(
      id: RefTo[Stay],
      createdAt: Instant,
      updatedAt: Instant,
      nights: DateInterval.Inclusive
  ) extends Entity[Stay] derives MarcelCodec, MarcelEntity

  test("addField encodes an interval default in the interval's wire shape"):
    val nights =
      built(DateInterval.Inclusive.of(LocalDate.of(2026, 11, 1), LocalDate.of(2026, 11, 3)))
    val ev: SchemaEvolution = evolutionFor[Stay].addField("nights", nights).build
    assertEquals(
      ev.steps,
      List(
        SchemaEvolutionStep.AddField(
          "nights",
          Json.obj("start" -> Json.fromString("2026-11-01"), "end" -> Json.fromString("2026-11-04"))
        )
      )
    )

  test("addField rejects a field that doesn't exist on the case class"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.evolution.*
      import io.circe.Codec

      case class Foo(
          id: RefTo[Foo],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives MarcelCodec, MarcelEntity

      evolutionFor[Foo].addField("typoName", "x")
    """)
    assert(errors.nonEmpty, "expected compile error for nonexistent field")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("typoName"), s"error should mention the bad name; got: $msg")
    assert(msg.contains("Available fields"), s"error should list available fields; got: $msg")

  test("addField rejects a default whose type doesn't match the field's type"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.evolution.*
      import io.circe.Codec

      case class Foo(
          id: RefTo[Foo],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives MarcelCodec, MarcelEntity

      evolutionFor[Foo].addField("name", 42)
    """)
    assert(errors.nonEmpty, "expected compile error for type-mismatched default")
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("name"), s"error should reference the field; got: $msg")
    assert(
      msg.contains("default") || msg.contains("type"),
      s"error should explain the type mismatch; got: $msg"
    )

  test("removeField appends a RemoveField step when the name is absent from the case class"):
    val ev: SchemaEvolution = evolutionFor[Item].removeField("legacyField").build
    assertEquals(ev.steps.head, SchemaEvolutionStep.RemoveField("legacyField"))

  test("removeField rejects a field that still exists on the case class"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.evolution.*
      import io.circe.Codec

      case class Foo(
          id: RefTo[Foo],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives MarcelCodec, MarcelEntity

      evolutionFor[Foo].removeField("name")
    """)
    assert(errors.nonEmpty)
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("still exists"),
      s"error should say the field is still on the case class; got: $msg"
    )

  test("renameField appends a RenameField step when `from` is gone and `to` is present"):
    val ev: SchemaEvolution = evolutionFor[Item].renameField("oldName", "name").build
    assertEquals(ev.steps.head, SchemaEvolutionStep.RenameField("oldName", "name"))

  test("renameField rejects when `from` is still on the case class"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.evolution.*
      import io.circe.Codec

      case class Foo(
          id: RefTo[Foo],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives MarcelCodec, MarcelEntity

      evolutionFor[Foo].renameField("name", "title")
    """)
    assert(errors.nonEmpty)
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("source field") && msg.contains("still exists"),
      s"error should call out the source-field-still-present case; got: $msg"
    )

  test("renameField rejects when `to` is missing from the case class"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.evolution.*
      import io.circe.Codec

      case class Foo(
          id: RefTo[Foo],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives MarcelCodec, MarcelEntity

      evolutionFor[Foo].renameField("legacy", "missing")
    """)
    assert(errors.nonEmpty)
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("target field") && msg.contains("not found"),
      s"error should call out the missing-target-field case; got: $msg"
    )

  test("transformField appends a TransformField step with a working Json => Json adapter"):
    val ev: SchemaEvolution =
      evolutionFor[Item].transformField[String]("name", _.toUpperCase).build
    val stepFn = ev.steps.head match
      case SchemaEvolutionStep.TransformField(n, fn) =>
        assertEquals(n, "name")
        fn
      case other => sys.error(s"expected TransformField, got $other")
    // Round-trip the adapter on a sample value to prove decoders/encoders are wired right.
    assertEquals(stepFn(Json.fromString("hello")), Json.fromString("HELLO"))

  test("transformField adapter fails loudly when the stored value doesn't decode as OldT"):
    val ev: SchemaEvolution =
      evolutionFor[Item].transformField[Int]("priority", (n: Int) => n + 1).build
    val stepFn = ev.steps.head match
      case SchemaEvolutionStep.TransformField(_, fn) => fn
      case other => sys.error(s"expected TransformField, got $other")
    // A stored string can't decode as Int — silently passing it through would let
    // wrong-but-decodable values survive the migration unnoticed.
    val err = intercept[TransformFieldDecodeError](stepFn(Json.fromString("not-a-number")))
    assert(err.message.contains("Item"), s"message should name the entity; got: ${err.message}")
    assert(err.message.contains("priority"), s"message should name the field; got: ${err.message}")
    assert(err.message.contains("Int"), s"message should name OldT; got: ${err.message}")
    assert(
      err.message.contains("not-a-number"),
      s"message should carry the offending value; got: ${err.message}"
    )

  test("transformField rejects when the lambda's return type doesn't match the field's type"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.evolution.*
      import io.circe.Codec

      enum Status derives Codec.AsObject:
        case Active, Archived

      case class Foo(
          id: RefTo[Foo],
          createdAt: Instant,
          updatedAt: Instant,
          status: Status
      ) derives MarcelCodec, MarcelEntity

      // status: Status — returning Int is a type mismatch.
      evolutionFor[Foo].transformField[Status]("status", _.ordinal)
    """)
    assert(errors.nonEmpty)
    val msg = errors.map(_.message).mkString("\n")
    assert(
      msg.contains("status") && (msg.contains("transform returns") || msg.contains("type")),
      s"error should call out the return-type mismatch; got: $msg"
    )

  test("transformField rejects when the named field doesn't exist on the case class"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      import marcel.codec.*
      import marcel.core.*
      import marcel.entity.*
      import marcel.evolution.*
      import io.circe.Codec

      case class Foo(
          id: RefTo[Foo],
          createdAt: Instant,
          updatedAt: Instant,
          name: String
      ) derives MarcelCodec, MarcelEntity

      evolutionFor[Foo].transformField[String]("typoName", identity)
    """)
    assert(errors.nonEmpty)
    val msg = errors.map(_.message).mkString("\n")
    assert(msg.contains("typoName"), s"error should mention the bad name; got: $msg")

  test("custom appends a Custom step (untyped escape hatch)"):
    val ev: SchemaEvolution =
      evolutionFor[Item].custom(m => m.updated("annotation", Json.fromString("touched"))).build
    val out = ev.steps.head match
      case SchemaEvolutionStep.Custom(fn) =>
        fn(Map("name" -> Json.fromString("x")))
      case other => sys.error(s"expected Custom, got $other")
    assertEquals(out.get("annotation"), Some(Json.fromString("touched")))

  test("multiple steps chain in declaration order"):
    val ev: SchemaEvolution = evolutionFor[Item]
      .removeField("legacyA")
      .removeField("legacyB")
      .addField("name", "untitled")
      .build
    assertEquals(ev.entity, EntityName("item"))
    assertEquals(ev.steps.size, 3)
    assertEquals(ev.steps(0), SchemaEvolutionStep.RemoveField("legacyA"))
    assertEquals(ev.steps(1), SchemaEvolutionStep.RemoveField("legacyB"))
    assert(
      ev.steps(2).isInstanceOf[SchemaEvolutionStep.AddField],
      s"expected AddField as 3rd step, got ${ev.steps(2)}"
    )
