package marcel.jobs

import io.circe.{DecodingFailure, Json}
import marcel.codec.*
import marcel.core.*
import marcel.effects.*

final case class EffectExecution(trackedEffectId: RefTo[TrackedEffect]) derives MarcelCodec

object EffectExecution:
  val jobType: String = BuiltInJobTypes.EffectExecution

  private[marcel] def decodePayload(payload: Json): Either[DecodingFailure, EffectExecution] =
    payload.as[EffectExecution]
