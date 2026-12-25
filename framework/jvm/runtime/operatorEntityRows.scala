package marcel.runtime

import marcel.codec.*
import marcel.core.*
import marcel.read.*
import marcel.write.*

import java.nio.charset.StandardCharsets.UTF_8
import java.time.Instant
import java.util.Base64

import scala.util.Try

import cats.syntax.traverse.*
import io.circe.{Codec, Encoder}
import io.circe.parser.decode

private[marcel] final case class OperatorEntityRowPosition(updatedAt: Instant, ref: Ref)

private[marcel] object OperatorEntityRowPosition:
  import EpochMillis.given

  private val positionCodec: Codec.AsObject[OperatorEntityRowPosition] = Codec.AsObject.derived

  given Encoder[OperatorEntityRowPosition] = Encoder.encodeString.contramap(position =>
    Base64.getUrlEncoder.withoutPadding
      .encodeToString(positionCodec(position).noSpaces.getBytes(UTF_8))
  )

  def parse(cursor: String): Option[OperatorEntityRowPosition] =
    Try(Base64.getUrlDecoder.decode(cursor)).toOption.flatMap(positionBytes =>
      decode(String(positionBytes, UTF_8))(using positionCodec).toOption
    )

private[marcel] enum OperatorEntityRowsQueryError:
  case InvalidCursor

private[marcel] final case class OperatorEntityRowsQuery private (
    limit: Int,
    after: Option[OperatorEntityRowPosition]
)

private[marcel] object OperatorEntityRowsQuery:
  private val DefaultLimit = 100
  private val MaxLimit = 500

  def from(
      limit: Option[Int],
      cursor: Option[String]
  ): Either[OperatorEntityRowsQueryError, OperatorEntityRowsQuery] =
    cursor
      .traverse(
        OperatorEntityRowPosition.parse(_).toRight(OperatorEntityRowsQueryError.InvalidCursor)
      )
      .map(OperatorEntityRowsQuery(limit.filter(_ > 0).getOrElse(DefaultLimit).min(MaxLimit), _))

private[marcel] final case class OperatorEntityRow(ref: Ref, row: EntityInstance)
    derives Encoder.AsObject

private[marcel] final case class OperatorEntityRowsResponse(
    rows: List[OperatorEntityRow],
    total: Int,
    nextCursor: Option[OperatorEntityRowPosition]
) derives Encoder.AsObject

private[marcel] object OperatorEntityRowsResponse:
  private val lastChangedFirst: Ordering[OperatorEntityRowPosition] =
    Ordering.by[OperatorEntityRowPosition, (Instant, String)](position =>
      (position.updatedAt, position.ref.value)
    )(using Ordering.Tuple2(using newestFirst, Ordering.String))

  def window(
      entityRows: Map[Ref, EntityInstance],
      query: OperatorEntityRowsQuery
  ): OperatorEntityRowsResponse =
    val positionedRows = entityRows.toList
      .map((ref, row) => OperatorEntityRowPosition(lastChangedAt(row), ref) -> row)
      .sortBy((position, _) => position)(using lastChangedFirst)
    val rowsAfter = query.after.fold(positionedRows)(after =>
      positionedRows.dropWhile((position, _) => lastChangedFirst.lteq(position, after))
    )
    val (windowRows, laterRows) = rowsAfter.splitAt(query.limit)
    OperatorEntityRowsResponse(
      windowRows.map((position, row) => OperatorEntityRow(position.ref, row)),
      entityRows.size,
      if laterRows.isEmpty then None else windowRows.lastOption.map((position, _) => position)
    )

  private def lastChangedAt(row: EntityInstance): Instant =
    EntityTimestamps.decodeOrThrow(row).updatedAt.getOrElse(Instant.EPOCH)
