package marcel.test

import io.circe.Json
import marcel.core.*
import marcel.effects.*
import marcel.jobs.EffectExecution
import munit.FunSuite

class EffectExecutionPayloadSpec extends FunSuite:
  test("decodes the tracked effect reference from the persisted payload"):
    assertEquals(
      EffectExecution.decodePayload(Json.obj("trackedEffectId" -> Json.fromString("effect-1"))),
      Right(EffectExecution(RefTo[TrackedEffect]("effect-1")))
    )

  test("rejects a malformed persisted payload"):
    assert(EffectExecution.decodePayload(Json.obj("trackedEffectId" -> Json.fromInt(1))).isLeft)
