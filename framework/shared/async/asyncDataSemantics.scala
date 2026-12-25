package marcel.async

import marcel.codec.*

import io.circe.{Codec, Decoder, Encoder, Json, JsonObject}
import scala.util.hashing.MurmurHash3

/** The instant at which an outbound effect's provider input becomes authoritative. Effects cannot
  * use latest-attempt semantics: changing an already-requested provider operation is a new intent.
  */
enum EffectDataMode derives MarcelCodec:
  case CapturedAtRequest
  case MaterializeOnceAtExecution

/** The instant at which a durable app job's execution input becomes authoritative. */
enum JobDataMode derives MarcelCodec:
  case CapturedAtRequest
  case MaterializeOnceAtExecution
  case LatestAtEachAttempt

/** Closed wire representation shared by effects, jobs, replay, and built-in jobs. */
enum PersistedAsyncDataMode:
  case CapturedAtRequest
  case MaterializeOnceAtExecution(preparedVersion: Int, schemaFingerprint: String)
  case LatestAtEachAttempt

  /** A built-in framework job's input, which the framework alone defines. */
  case BuiltInJob

object PersistedAsyncDataMode:
  // Persisted logs and older peers require this tag for BuiltInJob.
  private val BuiltInJobTag = "FrameworkCarrier"

  given MarcelCodec[PersistedAsyncDataMode] =
    val derived = MarcelCodec.derived[PersistedAsyncDataMode]
    val encoder = Encoder.AsObject.instance[PersistedAsyncDataMode] {
      case BuiltInJob => JsonObject(BuiltInJobTag -> Json.obj())
      case mode => derived.encodeObject(mode)
    }
    val decoder = Decoder.instance[PersistedAsyncDataMode](cursor =>
      if cursor.downField(BuiltInJobTag).succeeded then Right(BuiltInJob) else derived(cursor)
    )
    MarcelCodec.Impl(Codec.AsObject.from(decoder, encoder))

/** Pure preparation result. `Skip` is a successful decision not to cross the external boundary;
  * `Fail` is a known failure before that boundary is opened: an effect's known error, or a job's
  * reason.
  */
enum Preparation[+P, +Err]:
  case Ready(value: P)
  case Skip(reason: String)
  case Fail(error: Err)

/** A current-state guard can only allow or suppress captured work. It cannot smuggle newer values
  * into the provider payload.
  */
enum CurrentGuard derives MarcelCodec:
  case Proceed
  case Skip(reason: String)

/** One pure lazy-on-read step for a persisted prepared payload. The append-only log is never
  * rewritten; workers migrate in memory before decoding with the current prepared codec.
  */
final case class PreparedPayloadMigration(
    fromVersion: Int,
    fromSchemaFingerprint: String,
    toVersion: Int,
    toSchemaFingerprint: String,
    migrate: Json => Either[String, Json]
)

/** Runtime-erased codec retained by requested-work metadata. The public constructors still require
  * concrete `Encoder[P]` and `Decoder[P]`; erasure exists only so the generic worker can persist
  * and recover a prepared value without knowing every app type.
  */
private[marcel] final class PreparedCodec(
    val version: Int,
    val schemaFingerprint: String,
    val encode: Any => Json,
    val decode: Json => Either[io.circe.DecodingFailure, Any],
    val migrations: List[PreparedPayloadMigration]
):
  private val bySource =
    migrations.map(step => (step.fromVersion, step.fromSchemaFingerprint) -> step).toMap

  require(
    bySource.size == migrations.size,
    "prepared payload migrations must have a unique version/schema source"
  )
  migrations.foreach { step =>
    require(step.fromVersion > 0 && step.toVersion > step.fromVersion)
    require(step.fromSchemaFingerprint.trim.nonEmpty && step.toSchemaFingerprint.trim.nonEmpty)
  }

  def canRead(storedVersion: Int, storedSchemaFingerprint: String): Boolean =
    @annotation.tailrec
    def loop(current: (Int, String)): Boolean =
      if current == (version, schemaFingerprint) then true
      else
        bySource.get(current) match
          case None => false
          case Some(step) => loop((step.toVersion, step.toSchemaFingerprint))
    loop((storedVersion, storedSchemaFingerprint))

  def decodeVersioned(
      storedVersion: Int,
      storedSchemaFingerprint: String,
      json: Json
  ): Either[String, Any] =
    migrateToCurrent(storedVersion, storedSchemaFingerprint, json).flatMap(current =>
      decode(current).left.map(_.getMessage)
    )

  private def migrateToCurrent(
      storedVersion: Int,
      storedSchemaFingerprint: String,
      initial: Json
  ): Either[String, Json] =
    @annotation.tailrec
    def loop(
        currentVersion: Int,
        currentFingerprint: String,
        current: Either[String, Json]
    ): Either[String, Json] =
      current match
        case Left(error) => Left(error)
        case Right(json) if currentVersion == version && currentFingerprint == schemaFingerprint =>
          Right(json)
        case Right(json) =>
          bySource.get((currentVersion, currentFingerprint)) match
            case None =>
              Left(
                s"no prepared payload migration from $currentVersion/$currentFingerprint " +
                  s"to $version/$schemaFingerprint"
              )
            case Some(step) =>
              loop(
                step.toVersion,
                step.toSchemaFingerprint,
                step.migrate(json)
              )
    loop(storedVersion, storedSchemaFingerprint, Right(initial))

private[marcel] object PreparedCodec:
  def apply[P](
      version: Int,
      schemaFingerprint: String,
      migrations: List[PreparedPayloadMigration]
  )(using
      encoder: Encoder[P],
      decoder: Decoder[P]
  ): PreparedCodec =
    require(version > 0, s"preparedVersion must be positive, got $version")
    new PreparedCodec(
      version = version,
      schemaFingerprint = schemaFingerprint,
      encode = value => encoder(value.asInstanceOf[P]),
      decode = json => decoder.decodeJson(json).map(identity[Any]),
      migrations = migrations
    )

/** Cross-platform, order-stable fingerprint for persisted prepared JSON. The JSON printer sorts
  * object keys; MurmurHash keeps this usable from both JVM and Scala.js shared code.
  */
object AsyncPayloadFingerprint:
  private val printer = io.circe.Printer.noSpaces.copy(sortKeys = true)

  /** Compact JSON text with sorted object keys: equal values print to equal text. */
  private[marcel] def canonicalText(json: Json): String = printer.print(json)

  def apply(json: Json): String =
    val canonical = canonicalText(json)
    val high = MurmurHash3.stringHash(canonical, 0x41c64e6d)
    val low = MurmurHash3.stringHash(canonical, 0x9e3779b9)
    f"${high.toLong & 0xffffffffL}%08x${low.toLong & 0xffffffffL}%08x"
