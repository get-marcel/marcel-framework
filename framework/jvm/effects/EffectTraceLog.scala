package marcel.effects

import cats.effect.{IO, Resource}
import io.circe.{Codec, Json}
import io.circe.derivation.{Configuration, ConfiguredCodec}
import io.circe.syntax.*
import marcel.codec.EpochMillis
import marcel.core.{ClientReqId, CommandName, EventId, RefTo, TxnId}
import marcel.entity.User

import java.nio.ByteBuffer
import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files as JFiles, Path, StandardOpenOption}
import java.time.Instant
import scala.annotation.tailrec

private[marcel] enum EffectTraceOutcome:

  /** An evaluation committed the command's events. */
  case Invoked(commandEventId: EventId, transaction: TxnId)

  /** An evaluation committed the command's rejection. */
  case Rejected(commandEventId: EventId, transaction: TxnId)

  /** Another evaluation of the invocation, or another invocation of the request, committed. */
  case Superseded(evaluation: Int)

  /** The invocation ended with nothing committed: a webhook threw, the caller cancelled, or the
    * runtime refused to admit the commit.
    */
  case Aborted(evaluation: Int)

/** One line of an app's effect-trace file: a settled evaluation and its port calls. App Supervision
  * reads every framework version's lines with this type, so a change must keep decoding older lines
  * and keep writing lines an older App Supervision reads.
  */
private[marcel] enum EffectTraceRecord:
  case Invoked(
      formatVersion: Int,
      commandEventId: EventId,
      command: CommandName,
      clientReqId: ClientReqId,
      transaction: TxnId,
      actor: Option[RefTo[User]],
      at: Instant,
      effects: List[EffectTraceCall]
  )
  case Rejected(
      formatVersion: Int,
      commandEventId: EventId,
      command: CommandName,
      clientReqId: ClientReqId,
      transaction: TxnId,
      actor: Option[RefTo[User]],
      at: Instant,
      effects: List[EffectTraceCall]
  )
  case Superseded(
      formatVersion: Int,
      commandEventId: None.type,
      command: CommandName,
      clientReqId: ClientReqId,
      transaction: None.type,
      actor: Option[RefTo[User]],
      at: Instant,
      effects: List[EffectTraceCall],
      evaluation: Int
  )
  case Aborted(
      formatVersion: Int,
      commandEventId: None.type,
      command: CommandName,
      clientReqId: ClientReqId,
      transaction: None.type,
      actor: Option[RefTo[User]],
      at: Instant,
      effects: List[EffectTraceCall],
      evaluation: Int
  )

private[marcel] object EffectTraceRecord:
  import EffectTraceWire.given
  import EpochMillis.given

  private val FormatVersion = 1

  given Codec.AsObject[EffectTraceRecord] = ConfiguredCodec.derived

  def of(
      command: CommandName,
      clientReqId: ClientReqId,
      actor: Option[RefTo[User]],
      settled: SettledEvaluation
  ): EffectTraceRecord =
    val effects = settled.calls.map(traceCall)
    settled.outcome match
      case EffectTraceOutcome.Invoked(commandEventId, transaction) =>
        Invoked(
          FormatVersion,
          commandEventId,
          command,
          clientReqId,
          transaction,
          actor,
          settled.at,
          effects
        )
      case EffectTraceOutcome.Rejected(commandEventId, transaction) =>
        Rejected(
          FormatVersion,
          commandEventId,
          command,
          clientReqId,
          transaction,
          actor,
          settled.at,
          effects
        )
      case EffectTraceOutcome.Superseded(evaluation) =>
        Superseded(
          FormatVersion,
          None,
          command,
          clientReqId,
          None,
          actor,
          settled.at,
          effects,
          evaluation
        )
      case EffectTraceOutcome.Aborted(evaluation) =>
        Aborted(
          FormatVersion,
          None,
          command,
          clientReqId,
          None,
          actor,
          settled.at,
          effects,
          evaluation
        )

  private def traceCall(entry: JournalEntry): EffectTraceCall =
    val call = entry.call
    val resultType = Some(call.resultType)
    entry.outcome match
      case Right(result) =>
        EffectTraceCall.Ok(
          entry.seq,
          call.port,
          call.method,
          resultType,
          entry.durationMs,
          entry.argsJson,
          result
        )
      case Left(thrown) =>
        val error =
          EffectTraceCallError(thrown.getClass.getName, Option(thrown.getMessage).getOrElse(""))
        EffectTraceCall.Threw(
          entry.seq,
          call.port,
          call.method,
          resultType,
          entry.durationMs,
          entry.argsJson,
          error
        )

/** One port call of a traced evaluation. A missing or null `resultType` was not recorded. */
private[marcel] enum EffectTraceCall:
  case Ok(
      position: Int,
      port: String,
      method: String,
      resultType: Option[String],
      durationMs: Long,
      arguments: Json,
      result: Json
  )
  case Threw(
      position: Int,
      port: String,
      method: String,
      resultType: Option[String],
      durationMs: Long,
      arguments: Json,
      error: EffectTraceCallError
  )

private[marcel] object EffectTraceCall:
  import EffectTraceWire.given

  given Codec.AsObject[EffectTraceCall] = ConfiguredCodec.derived

private[marcel] final case class EffectTraceCallError(exceptionClass: String, message: String)

private[marcel] object EffectTraceCallError:
  import EffectTraceWire.given

  given Codec.AsObject[EffectTraceCallError] = ConfiguredCodec.derived

private object EffectTraceWire:
  given Configuration = Configuration.default
    .withDiscriminator("outcome")
    .withSnakeCaseConstructorNames
    .withTransformMemberNames {
      case "formatVersion" => "v"
      case "commandEventId" => "cmdEventId"
      case "command" => "cmd"
      case "transaction" => "txn"
      case "at" => "t"
      case "evaluation" => "round"
      case "position" => "seq"
      case "durationMs" => "ms"
      case "arguments" => "args"
      case "exceptionClass" => "class"
      case member => member
    }

/** One line of the effect-trace file and the byte offset where it starts. */
private[marcel] final case class EffectTraceLine(offset: Long, text: String) derives Codec.AsObject

/** How many lines a tail read returns: absent or below 1 reads `Default`, never above `Max`. */
private[marcel] final case class EffectTraceTailLimit private (lines: Int)

private[marcel] object EffectTraceTailLimit:
  val Default: Int = 50
  val Max: Int = 500

  def of(requested: Option[Int]): EffectTraceTailLimit =
    EffectTraceTailLimit(requested.filter(_ > 0).getOrElse(Default).min(Max))

/** The app's effect-trace file. Traces are best-effort observability, never event-log state. */
private[marcel] trait EffectTraceLog:
  def append(record: EffectTraceRecord): IO[Unit]

  /** Newest complete lines first, from at most the last `maxTailBytes` given to `open`. */
  def tail(limit: EffectTraceTailLimit): IO[List[EffectTraceLine]]

private[marcel] object EffectTraceLog:

  private val DefaultMaxTailBytes: Long = 8L * 1024 * 1024

  private val ChunkBytes: Long = 64L * 1024

  def open(path: Path, maxTailBytes: Long = DefaultMaxTailBytes): Resource[IO, EffectTraceLog] =
    Resource
      .make(
        IO.blocking {
          Option(path.getParent).foreach(JFiles.createDirectories(_))
          FileChannel.open(
            path,
            StandardOpenOption.CREATE,
            StandardOpenOption.WRITE,
            StandardOpenOption.APPEND
          )
        }
      )(ch => IO.blocking(ch.close()))
      .map { channel =>
        val writeLock = new Object
        new EffectTraceLog:
          def append(record: EffectTraceRecord): IO[Unit] =
            IO.blocking {
              val bytes = (record.asJson.noSpaces + "\n").getBytes(UTF_8)
              writeLock.synchronized {
                val _ = channel.write(ByteBuffer.wrap(bytes))
              }
            }.handleErrorWith(err =>
              IO.blocking(
                System.err.println(s"WARN: effect-trace append failed: ${err.getMessage}")
              )
            )

          def tail(limit: EffectTraceTailLimit): IO[List[EffectTraceLine]] =
            IO.blocking {
              val (start, bytes, isFirstLineWhole) = readTail(path, limit.lines, maxTailBytes)
              tailLines(bytes, start, isFirstLineWhole, limit.lines)
            }
      }

  private def readTail(path: Path, limit: Int, maxTailBytes: Long): (Long, Array[Byte], Boolean) =
    val channel = FileChannel.open(path, StandardOpenOption.READ)
    try
      val size = channel.size()
      @tailrec def readBack(
          start: Long,
          newlines: Int,
          chunks: List[Array[Byte]]
      ): (Long, List[Array[Byte]]) =
        val remainingBudget = maxTailBytes - (size - start)
        if start == 0 || newlines > limit || remainingBudget <= 0 then (start, chunks)
        else
          val length = ChunkBytes.min(start).min(remainingBudget).toInt
          val chunk = readAt(channel, start - length, length)
          readBack(start - length, newlines + chunk.count(_ == '\n'.toByte), chunk :: chunks)
      val (start, chunks) = readBack(size, 0, Nil)
      val isFirstLineWhole = start == 0 || readAt(channel, start - 1, 1).head == '\n'.toByte
      (start, Array.concat(chunks*), isFirstLineWhole)
    finally channel.close()

  private def readAt(channel: FileChannel, position: Long, length: Int): Array[Byte] =
    val buffer = ByteBuffer.allocate(length)
    while buffer.hasRemaining && channel.read(buffer, position + buffer.position()) >= 0 do ()
    buffer.array()

  private def tailLines(
      bytes: Array[Byte],
      start: Long,
      isFirstLineWhole: Boolean,
      limit: Int
  ): List[EffectTraceLine] =
    val lineEnds = bytes.indices.filter(bytes(_) == '\n'.toByte).toList
    val lines = (0 :: lineEnds.map(_ + 1))
      .zip(lineEnds)
      .map((from, end) => EffectTraceLine(start + from, new String(bytes, from, end - from, UTF_8)))
    val completeLines = if isFirstLineWhole then lines else lines.drop(1)
    completeLines.filter(_.text.nonEmpty).takeRight(limit).reverse
