package marcel.test

import marcel.native.HttpOutcome
import marcel.write.WriteRefusalCode
import munit.FunSuite

class HttpOutcomeSpec extends FunSuite:
  test("only gateway statuses are transport failures"):
    assertEquals(
      List(200, 204, 401, 400, 404, 409, 500, 501, 502, 503, 504, 505, 519, 520, 524, 529, 530)
        .map(HttpOutcome.of(_, "")),
      List(
        HttpOutcome.Succeeded,
        HttpOutcome.Succeeded,
        HttpOutcome.Unauthorized,
        HttpOutcome.Answered,
        HttpOutcome.Answered,
        HttpOutcome.Answered,
        HttpOutcome.Answered,
        HttpOutcome.Answered,
        HttpOutcome.TransportFailed,
        HttpOutcome.TransportFailed,
        HttpOutcome.TransportFailed,
        HttpOutcome.Answered,
        HttpOutcome.Answered,
        HttpOutcome.TransportFailed,
        HttpOutcome.TransportFailed,
        HttpOutcome.TransportFailed,
        HttpOutcome.Answered
      )
    )

  test("a 503 carrying a write-refusal code is a refused write"):
    assertEquals(
      List("RELOADING", "STOPPING", "AWAITING_PROMOTION").map(code =>
        HttpOutcome.of(503, s"""{"error":"$code","message":"retry shortly"}""")
      ),
      List(
        HttpOutcome.WriteRefused(WriteRefusalCode.Reloading),
        HttpOutcome.WriteRefused(WriteRefusalCode.Stopping),
        HttpOutcome.WriteRefused(WriteRefusalCode.AwaitingPromotion)
      )
    )

  test("a 503 without a write-refusal code stays a transport failure"):
    assertEquals(
      List(
        "<!DOCTYPE html><html><body>Este app está indisponível no momento</body></html>",
        "",
        """{"error":"SOMETHING_ELSE"}"""
      ).map(HttpOutcome.of(503, _)),
      List(HttpOutcome.TransportFailed, HttpOutcome.TransportFailed, HttpOutcome.TransportFailed)
    )

  test("a write-refusal code on another status does not make it a refused write"):
    assertEquals(HttpOutcome.of(502, """{"error":"RELOADING"}"""), HttpOutcome.TransportFailed)

  test("a 504 carrying the unknown-outcome code is the app's answer, any other 504 is not"):
    assertEquals(
      List(
        """{"error":"OUTCOME_UNKNOWN"}""",
        "<html><body>Gateway Timeout</body></html>",
        """{"error":"RELOADING"}"""
      ).map(HttpOutcome.of(504, _)),
      List(
        HttpOutcome.WriteOutcomeUnknown,
        HttpOutcome.TransportFailed,
        HttpOutcome.TransportFailed
      )
    )
    assertEquals(
      HttpOutcome.of(503, """{"error":"OUTCOME_UNKNOWN"}"""),
      HttpOutcome.TransportFailed
    )
