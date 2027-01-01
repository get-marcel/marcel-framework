package marcel.transport

import marcel.codec.MarcelCodec
import marcel.core.{ClientReqId, EventId}

/** What a form field showed when the page filled it: the rows committed up to `at`, with what the
  * person's own commands in `own` wrote over them, whether or not they had been confirmed.
  */
private[marcel] final case class SeenPosition(at: EventId, own: List[ClientReqId])
    derives MarcelCodec
