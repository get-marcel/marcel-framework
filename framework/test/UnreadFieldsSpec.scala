package marcel.test

import io.circe.Json
import io.circe.syntax.*
import marcel.handlers.UnreadFields
import munit.FunSuite

class UnreadFieldsSpec extends FunSuite:

  private def unread(sent: Json, read: Json): Option[String] = UnreadFields.firstIn(sent, read)

  test("arguments read whole lose nothing"):
    val args = Json.obj("title" -> "Bread".asJson, "tags" -> List("a", "b").asJson)
    assertEquals(unread(args, args), None)

  test("the first field that reading drops is named by its path"):
    val sent = Json.obj(
      "title" -> "Bread".asJson,
      "place" -> Json.obj("room" -> 1.asJson, "floor" -> 2.asJson),
      "old" -> true.asJson
    )
    val read = Json.obj("title" -> "Bread".asJson, "place" -> Json.obj("room" -> 1.asJson))
    assertEquals(unread(sent, read), Some("place.floor"))

  test("a null that reading drops carried nothing"):
    assertEquals(unread(Json.obj("old" -> Json.Null), Json.obj()), None)

  test("a value that reading normalizes, and a field that it adds, lose nothing"):
    val sent = Json.obj("email" -> " ADA@example.com".asJson, "day" -> Json.obj("y" -> 1.asJson))
    val read =
      Json.obj("email" -> "ada@example.com".asJson, "day" -> "0001".asJson, "new" -> Json.Null)
    assertEquals(unread(sent, read), None)

  test("a list may come back in another order"):
    def item(name: String) = Json.obj(name -> 1.asJson)
    assertEquals(unread(Json.arr(item("a"), item("b")), Json.arr(item("b"), item("a"))), None)

  test("a field that a list item loses is named by its position"):
    val sent = Json.obj("items" -> Json.arr(Json.obj("sku" -> 1.asJson, "gift" -> true.asJson)))
    val read = Json.obj("items" -> Json.arr(Json.obj("sku" -> 1.asJson)))
    assertEquals(unread(sent, read), Some("items[0].gift"))

  test("a set that merges repeated items loses nothing, and a shorter list does"):
    assertEquals(unread(List("a", "a").asJson, List("a").asJson), None)
    assertEquals(unread(Json.arr(Json.obj("a" -> 1.asJson)), Json.arr()), Some("[0]"))

  test("a long list whose items all lose a field is refused at the first one"):
    val sent = List.fill(50_000)(Json.obj("sku" -> 1.asJson, "gift" -> true.asJson)).asJson
    val read = List.fill(50_000)(Json.obj("sku" -> 1.asJson)).asJson
    assertEquals(unread(sent, read), Some("[0].gift"))

  test("an item moved far down a long list counts as lost"):
    val cards = List.fill(50_000)(Json.obj("card" -> 1.asJson))
    val transfer = Json.obj("transfer" -> 1.asJson)
    assertEquals(
      unread((transfer :: cards).asJson, (cards :+ transfer).asJson),
      Some("[0].transfer")
    )
