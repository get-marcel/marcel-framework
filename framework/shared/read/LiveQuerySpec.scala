package marcel.read

import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.policy.*

import io.circe.{Decoder, Encoder, Json}

/** A read computed on the server from the full published state and kept current on every connection
  * that watches it. The wire name defaults to the spec's object name.
  */
trait LiveQuerySpec[-S, -AuthContext, A, +P, R](using
    val argsEncoder: Encoder[A],
    val argsDecoder: Decoder[A],
    val resultEncoder: Encoder[R],
    val resultDecoder: Decoder[R]
):
  def name: QueryName = QueryName(SpecName.of(this))

  def access: AccessRule[S, AuthContext, A, P]

  private[marcel] final def key(args: A): LiveQueryKey = LiveQueryKey.of(name, argsEncoder(args))

/** Identity of one watched live query: its name and its arguments as canonical JSON text, so the
  * same arguments in another field order are the same key.
  */
private[marcel] final case class LiveQueryKey private (name: QueryName, argsText: String)(
    val args: Json
)

private[marcel] object LiveQueryKey:
  def of(name: QueryName, args: Json): LiveQueryKey =
    new LiveQueryKey(name, AsyncPayloadFingerprint.canonicalText(args))(args)

  given Ordering[LiveQueryKey] = Ordering.by(key => (key.name.value, key.argsText))

  given Encoder[LiveQueryKey] =
    Encoder.forProduct2("name", "argsText")(key => (key.name, key.argsText))

  given Decoder[LiveQueryKey] =
    Decoder
      .forProduct2("name", "argsText")((name: QueryName, argsText: String) => (name, argsText))
      .emap((name, argsText) =>
        RequestJson
          .parse(argsText)
          .left
          .map(_ => "live query arguments are not JSON")
          .map(of(name, _))
      )

private[marcel] enum LiveQueryFailure derives EnumCodec:
  case Denied, Failed

private[marcel] enum LiveQueryOutcome derives MarcelCodec:
  case Ready(result: Json)
  case Failure(reason: LiveQueryFailure)

/** Live-query outcomes carried by one sync frame, at that frame's position. */
private[marcel] final case class LiveQueryResults(outcomes: Map[LiveQueryKey, LiveQueryOutcome])

private[marcel] object LiveQueryResults:
  val empty: LiveQueryResults = LiveQueryResults(Map.empty)

  private final case class Entry(key: LiveQueryKey, outcome: LiveQueryOutcome) derives MarcelCodec

  given Encoder[LiveQueryResults] =
    Encoder[List[Entry]].contramap(_.outcomes.toList.sortBy(_._1).map(Entry(_, _)))

  given Decoder[LiveQueryResults] =
    Decoder[List[Entry]].map(entries =>
      LiveQueryResults(entries.map(entry => entry.key -> entry.outcome).toMap)
    )
