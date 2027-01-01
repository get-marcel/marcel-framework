package marcel.entity

import marcel.codec.MarcelCodec
import marcel.core.EventId

import io.circe.Json

/** The plain arguments of a save checked against the rows stored at `at`. */
private[marcel] final case class ComparedArguments(
    at: EventId,
    names: List[String],
    // What the save uses for each argument the person left at an older value.
    newer: Map[String, Json]
) derives MarcelCodec
