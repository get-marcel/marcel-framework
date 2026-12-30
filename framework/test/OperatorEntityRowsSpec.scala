package marcel.test

import java.nio.charset.StandardCharsets.UTF_8
import java.time.Instant
import java.util.Base64

import io.circe.Json
import io.circe.syntax.*
import marcel.codec.RequestJson
import marcel.core.*
import marcel.runtime.*
import munit.FunSuite

class OperatorEntityRowsSpec extends FunSuite:

  private def changedRow(createdAtMillis: Long, updatedAtMillis: Long): EntityInstance =
    Map(
      EntityRecord.CreatedAtField -> Json.fromLong(createdAtMillis),
      EntityRecord.UpdatedAtField -> Json.fromLong(updatedAtMillis),
      "title" -> s"changed at $updatedAtMillis".asJson
    )

  private def refsOf(response: OperatorEntityRowsResponse): List[String] =
    response.rows.map(_.ref.value)

  private def query(limit: Option[Int], cursor: Option[String] = None): OperatorEntityRowsQuery =
    OperatorEntityRowsQuery
      .from(limit, cursor)
      .fold(error => fail(s"query refused: $error"), identity)

  private def wireText(position: OperatorEntityRowPosition): String =
    position.asJson.asString.getOrElse(fail(s"position did not encode as text: ${position.asJson}"))

  private def readAll(
      entityRows: Map[Ref, EntityInstance],
      limit: Int
  ): List[OperatorEntityRowsResponse] =
    val first = OperatorEntityRowsResponse.window(entityRows, query(Some(limit)))
    List.unfold(Option(first))(_.map { response =>
      val next = response.nextCursor.map(position =>
        OperatorEntityRowsResponse.window(entityRows, query(Some(limit), Some(wireText(position))))
      )
      (response, next)
    })

  test("orders rows by last change, newest first, so an updated row leads") {
    val entityRows = Map(
      Ref("created-first-updated-last") -> changedRow(1L, 5L),
      Ref("created-second") -> changedRow(2L, 2L),
      Ref("created-third") -> changedRow(3L, 3L)
    )

    val response =
      OperatorEntityRowsResponse.window(entityRows, query(None))

    assertEquals(
      refsOf(response),
      List("created-first-updated-last", "created-third", "created-second")
    )
    assertEquals(response.rows.head.row, changedRow(1L, 5L))
  }

  test("orders rows changed at the same time by ref") {
    val entityRows = Map(
      Ref("zeta") -> changedRow(1L, 7L),
      Ref("alpha") -> changedRow(2L, 7L),
      Ref("mu") -> changedRow(3L, 7L),
      Ref("older") -> changedRow(1L, 6L)
    )

    val response =
      OperatorEntityRowsResponse.window(entityRows, query(None))

    assertEquals(refsOf(response), List("alpha", "mu", "zeta", "older"))
  }

  test("following the cursor reads every row exactly once and reports the total each time") {
    val entityRows = (1 to 7).map(index => Ref(s"row-$index") -> changedRow(index, index % 3)).toMap

    val windows = readAll(entityRows, limit = 3)

    assertEquals(
      windows.map(refsOf),
      List(List("row-2", "row-5", "row-1"), List("row-4", "row-7", "row-3"), List("row-6"))
    )
    assertEquals(windows.map(_.total), List(7, 7, 7))
    assertEquals(windows.map(_.nextCursor.isDefined), List(true, true, false))
  }

  test("a cursor keeps its position after its own row is deleted") {
    val entityRows = (1 to 5).map(index => Ref(s"row-$index") -> changedRow(index, index)).toMap
    val firstWindow = OperatorEntityRowsResponse.window(entityRows, query(Some(2)))
    val cursor = firstWindow.nextCursor.map(wireText)

    val nextWindow =
      OperatorEntityRowsResponse.window(entityRows - Ref("row-4"), query(Some(2), cursor))

    assertEquals(refsOf(firstWindow), List("row-5", "row-4"))
    assertEquals(refsOf(nextWindow), List("row-3", "row-2"))
    assertEquals(nextWindow.total, 4)
  }

  test("defaults a missing or non-positive limit to 100 and caps it at 500") {
    val entityRows =
      (1 to 600).map(index => Ref(f"row-$index%03d") -> changedRow(index, index)).toMap

    def windowSize(limit: Option[Int]): Int =
      OperatorEntityRowsResponse
        .window(entityRows, query(limit))
        .rows
        .size

    assertEquals(
      List(None, Some(0), Some(-3), Some(7), Some(1000)).map(windowSize),
      List(100, 100, 100, 7, 500)
    )
  }

  test("an empty entity reads one empty last window") {
    assertEquals(
      OperatorEntityRowsResponse.window(Map.empty, query(Some(20))),
      OperatorEntityRowsResponse(Nil, 0, None)
    )
  }

  test("refuses a cursor that is not text a response wrote") {
    val notAPosition =
      Base64.getUrlEncoder.withoutPadding.encodeToString("""{"page":2}""".getBytes(UTF_8))

    assertEquals(
      List("", "not base64!", notAPosition).map(text =>
        OperatorEntityRowsQuery.from(None, Some(text))
      ),
      List.fill(3)(Left(OperatorEntityRowsQueryError.InvalidCursor))
    )
  }

  test("reads a cursor nested up to the level limit and refuses one beyond it") {
    def cursorNested(levels: Int): String =
      val arrays = "[" * (levels - 1) + "]" * (levels - 1)
      Base64.getUrlEncoder.withoutPadding.encodeToString(
        s"""{"updatedAt":7,"ref":"task-1","extra":$arrays}""".getBytes(UTF_8)
      )

    assertEquals(
      query(None, Some(cursorNested(RequestJson.MaxLevels))).after,
      Some(OperatorEntityRowPosition(Instant.ofEpochMilli(7L), Ref("task-1")))
    )
    assertEquals(
      OperatorEntityRowsQuery.from(None, Some(cursorNested(RequestJson.MaxLevels + 1))),
      Left(OperatorEntityRowsQueryError.InvalidCursor)
    )
  }

  test("encodes rows in order with their refs, the total and a null cursor on the last window") {
    val response = OperatorEntityRowsResponse.window(
      Map(Ref("task-1") -> changedRow(1L, 2L)),
      query(None)
    )

    assertEquals(
      response.asJson,
      Json.obj(
        "rows" -> Json.arr(
          Json.obj("ref" -> "task-1".asJson, "row" -> changedRow(1L, 2L).asJson)
        ),
        "total" -> 1.asJson,
        "nextCursor" -> Json.Null
      )
    )
  }
