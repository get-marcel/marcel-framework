package marcel.test

import marcel.core.Ref
import marcel.read.{latestWindowOrder, refOrder}

import munit.FunSuite

import java.time.Instant

class LatestWindowOrderSpec extends FunSuite:
  test("refs compare by code point, also past the first 65,536"):
    // In UTF-16 the surrogates of an emoji come before U+E000.
    val ordered = List("", "a", "ab", "b", "\u00E9", "\uE000", "\uD83D\uDE00", "\uD83D\uDE01")
      .map(Ref(_))
    assertEquals(ordered.reverse.sorted(using refOrder), ordered)
    assertEquals(refOrder.compare(Ref("a"), Ref("a")), 0)

  test("the latest window goes from the newest row on, and by ref among rows of one time"):
    val (older, newer) = (Instant.ofEpochMilli(1), Instant.ofEpochMilli(2))
    val ordered = List(newer -> Ref("b"), older -> Ref("a"), older -> Ref("c"))
    assertEquals(ordered.reverse.sorted(using latestWindowOrder), ordered)
