package marcel.test

import marcel.core.ClientReqId
import marcel.runtime.CommandIdFilter
import munit.FunSuite

import java.util.UUID
import scala.util.Random

class CommandIdFilterSpec extends FunSuite:

  private val random = Random(793)
  private def ids(count: Int): List[ClientReqId] =
    List.fill(count)(ClientReqId(UUID(random.nextLong(), random.nextLong()).toString))

  test("an empty filter holds nothing"):
    assert(!CommandIdFilter().mayHold(ClientReqId("new")))

  test("every added id is held, however often the filter grows"):
    val added = ids(20_000)
    val filter = CommandIdFilter(firstCapacity = 10)
    added.foreach(filter.add)
    assertEquals(added.filterNot(filter.mayHold), Nil)

  test("fewer than 3% of ids that were not added seem held, among 300,000"):
    val filter = CommandIdFilter()
    ids(300_000).foreach(filter.add)
    val mistaken = ids(20_000).count(filter.mayHold)
    assert(mistaken < 600, s"$mistaken of 20000")

  test("an id is held as the log stores it, in UTF-8"):
    val filter = CommandIdFilter()
    filter.add(ClientReqId("a?"))
    assert(filter.mayHold(ClientReqId("a\ud800")))
    assert(!filter.mayHold(ClientReqId("a\u00e9")))

  test("ids added from several threads are all held"):
    val filter = CommandIdFilter(firstCapacity = 10)
    val shares = List.fill(4)(ids(5_000))
    val threads = shares.map(share => Thread(() => share.foreach(filter.add)))
    threads.foreach(_.start())
    threads.foreach(_.join())
    assertEquals(shares.flatten.filterNot(filter.mayHold), Nil)

  test("a capacity of zero is refused"):
    val _ = intercept[IllegalArgumentException](CommandIdFilter(0))
