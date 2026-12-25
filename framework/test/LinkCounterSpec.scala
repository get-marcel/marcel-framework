package marcel.test

import io.circe.Json
import io.circe.syntax.*
import marcel.values.PositiveInt
import marcel.appaccess.LinkCounter
import munit.FunSuite

class LinkCounterSpec extends FunSuite:

  test("the first counter is 1 and next moves to the following issue"):
    assertEquals(LinkCounter.first.value.value, 1)
    assertEquals(LinkCounter.first.next.value.value, 2)
    assertEquals(LinkCounter.first.next.next, LinkCounter(PositiveInt.unsafe(3)))

  test("the codec round-trips a positive counter as a number"):
    val counter = LinkCounter.first.next
    assertEquals(counter.asJson, Json.fromInt(2))
    assertEquals(Json.fromInt(2).as[LinkCounter], Right(counter))

  test("the decoder rejects zero and negative counters"):
    List(0, -1).foreach(raw => assert(Json.fromInt(raw).as[LinkCounter].isLeft, raw.toString))
