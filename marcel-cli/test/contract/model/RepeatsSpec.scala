package marcel.cli.contract.model

class RepeatsSpec extends munit.FunSuite:
  test("keeps every later item sharing an earlier key, in order") {
    val words = List("apple", "avocado", "banana", "apricot", "blueberry", "cherry")
    assertEquals(Repeats.of(words)(_.head), List("avocado", "apricot", "blueberry"))
    assertEquals(Repeats.of(List("apple", "banana"))(_.head), Nil)
    assertEquals(Repeats.of(List.empty[String])(_.head), Nil)
  }
