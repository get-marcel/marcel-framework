package marcel.test

import io.circe.{Codec, CursorOp, Decoder, DecodingFailure, Encoder, Json}
import marcel.core.*
import marcel.read.*
import marcel.schema.*
import munit.FunSuite

class StateDecodingSpec extends FunSuite:

  final case class User(name: String, age: Int) derives Codec.AsObject

  private val userDef: EntityDef[User] =
    EntityDef[User](EntityName("user"), Map.empty)

  private val defs: Map[EntityName, EntityDef[?]] =
    Map(userDef.name -> userDef)

  test("validateState passes when every row decodes"):
    val state: RawDb = Map(
      EntityName("user") -> Map(
        Ref("u1") -> Map("name" -> Json.fromString("Alice"), "age" -> Json.fromInt(30)),
        Ref("u2") -> Map("name" -> Json.fromString("Bob"), "age" -> Json.fromInt(25))
      )
    )

    assertEquals(StateDecoding.validateState(defs, state), Right(()))

  test("validateState reports rows that fail the entity decoder"):
    val state: RawDb = Map(
      EntityName("user") -> Map(
        Ref("ok") -> Map("name" -> Json.fromString("Alice"), "age" -> Json.fromInt(30)),
        Ref("broken") -> Map("name" -> Json.fromInt(123))
      )
    )

    StateDecoding.validateState(defs, state) match
      case Left(List(failure)) =>
        assertEquals(failure.entity, EntityName("user"))
        assertEquals(failure.ref, Ref("broken"))
        failure.cause match
          case UnstorableRecord.Undecodable(cause) =>
            assertEquals(CursorOp.opsToPath(cause.cause.history), ".name")
          case other => fail(s"expected a decode failure, got: $other")
      case other =>
        fail(s"expected exactly one decode failure, got: $other")

  test("validateState reports a row whose decoder or encoder throws"):
    val whole = Codec.from(Decoder[User], Encoder[User])
    def failures(decoder: Decoder[User], encoder: Encoder[User]) =
      val throwing = EntityDef[User](userDef.name, Map.empty)(using decoder, encoder)
      val alice = Map("name" -> Json.fromString("Alice"), "age" -> Json.fromInt(30))
      StateDecoding
        .validateState(Map(userDef.name -> throwing), Map(userDef.name -> Map(Ref("u1") -> alice)))
        .left
        .map(StateDecoding.formatFailures(_))
    assertEquals(
      failures(whole.map(_ => sys.error("no such name")), whole),
      Left("user/u1: the codec failed: java.lang.RuntimeException: no such name")
    )
    assertEquals(
      failures(whole, Encoder.instance(_ => sys.error("no such age"))),
      Left("user/u1: the codec failed: java.lang.RuntimeException: no such age")
    )

  test("formatFailures keeps boot errors readable"):
    def failure(entity: String, ref: String, reason: String) =
      StateDecodeFailure(
        EntityName(entity),
        Ref(ref),
        UnstorableRecord.Undecodable(QueryDecodeFailure(DecodingFailure(reason, Nil)))
      )
    val failures = List(
      failure("user", "u1", "missing age"),
      failure("user", "u2", "bad name"),
      failure("task", "t1", "bad dueAt")
    )

    val msg = StateDecoding.formatFailures(failures, maxShown = 2)
    assert(msg.contains("user/u1: ") && msg.contains("missing age"), msg)
    assert(msg.contains("user/u2: ") && msg.contains("bad name"), msg)
    assert(!msg.contains("bad dueAt"), msg)
    assert(msg.contains("and 1 more"), msg)
