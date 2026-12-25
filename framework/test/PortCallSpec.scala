package marcel.test

import io.circe.Json
import marcel.server.SensitiveRedaction
import marcel.effects.{CallArgument, PortCall}
import munit.FunSuite

import java.util.Date

class PortCallSpec extends FunSuite:

  private final case class Shipment(id: String, quantity: Int)

  test("an argument without an encoder displays as its toString"):
    assertEquals(
      CallArgument.fromToString("shipment", Shipment("s1", 2)),
      CallArgument("shipment", Json.fromString("Shipment(s1,2)"))
    )

  test("a value whose toString throws displays as an encoding failure"):
    val broken = new Object:
      override def toString: String = throw new IllegalStateException("boom")
    assertEquals(
      CallArgument.fromToString("broken", broken),
      CallArgument("broken", Json.fromString("<encoding-failed>"))
    )

  test("an encoded argument displays its encoding"):
    assertEquals(CallArgument.encoded("n", Json.fromInt(5)), CallArgument("n", Json.fromInt(5)))

  test("an encoder that throws leaves the display failed"):
    assertEquals(
      CallArgument.encoded("x", throw new RuntimeException("boom")),
      CallArgument("x", Json.fromString("<encoding-failed>"))
    )

  test("a redacted argument displays a keyed placeholder"):
    assertEquals(
      CallArgument.fromToString("password", "hunter22").redacted,
      CallArgument("password", SensitiveRedaction.redact(Json.fromString("hunter22")))
    )

  test("a call's trace arguments are its arguments' displays by name"):
    val call = PortCall(
      "archive",
      "store_!",
      "Int",
      List(
        CallArgument.encoded("n", Json.fromInt(1)),
        CallArgument.fromToString("at", new Date(1L))
      )
    )
    assertEquals(
      call.argsJson,
      Json.obj("n" -> Json.fromInt(1), "at" -> Json.fromString(new Date(1L).toString))
    )
