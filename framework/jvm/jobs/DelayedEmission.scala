package marcel.jobs

import io.circe.{Decoder, Encoder, Json}
import io.circe.syntax.*
import marcel.codec.*
import marcel.core.*
import marcel.read.*

final case class DelayedEmission(drafts: List[EventDraft])

object DelayedEmission:
  val jobType: String = BuiltInJobTypes.DelayedEmission

  given Encoder[DelayedEmission] = Encoder.instance { value =>
    import Codecs.given
    Json.obj("drafts" -> value.drafts.asJson)
  }

  given Decoder[DelayedEmission] = Decoder.instance { cursor =>
    import Codecs.given
    cursor.get[List[EventDraft]]("drafts").map(DelayedEmission.apply)
  }

final class DelayedEmissionJobHandler
    extends SingleStepJobHandler[Any, Any, DelayedEmission](
      DelayedEmission.jobType
    ):
  override private[marcel] def preservesPersistedSystemScope: Boolean = true
  override def retryPolicy: marcel.effects.RetryPolicy = marcel.effects.RetryPolicy.none

  def handle(job: DelayedEmission, ctx: JobCtx, ports: Any)(using
      db: TypedDb[Any],
      cap: marcel.effects.IdempotentWriteEffect
  ): Either[JobError, List[EventDraft]] =
    Right(job.drafts)
