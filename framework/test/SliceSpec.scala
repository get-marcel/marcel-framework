package marcel.test

import marcel.read.{Slice, SliceOne}
import munit.FunSuite

/** `Slice` is the client-side "this partial entity's rows may not be here yet" type. `rowsOrEmpty`
  * is its documented escape hatch, and the one place where "still loading" and "genuinely empty"
  * deliberately collapse — so the collapse itself is what needs pinning.
  */
class SliceSpec extends FunSuite:

  test("rowsOrEmpty on a pending slice yields no rows"):
    assertEquals(Slice.Pending.rowsOrEmpty, Nil)

  test("rowsOrEmpty on a ready slice yields its rows in order"):
    assertEquals(Slice.Ready(List("a", "b", "c")).rowsOrEmpty, List("a", "b", "c"))

  test("rowsOrEmpty returns the very list the slice carries, without copying"):
    val rows = List("a", "b")
    assert(Slice.Ready(rows).rowsOrEmpty eq rows)

  test("a ready-but-empty slice is indistinguishable from a pending one through rowsOrEmpty"):
    // The documented hazard: prefer `fold` when a loading skeleton matters.
    assertEquals(Slice.Ready(Nil).rowsOrEmpty, Slice.Pending.rowsOrEmpty)
    assertEquals(Slice.Ready(Nil).isReady, true)
    assertEquals(Slice.Pending.isReady, false)

  test("rowsOrEmpty agrees with fold's ready branch"):
    val slice: Slice[String] = Slice.Ready(List("a"))
    assertEquals(slice.rowsOrEmpty, slice.fold(List.empty[String])(identity))

  test("rowsOrEmpty after map sees the mapped rows, and a mapped pending stays pending"):
    assertEquals(Slice.Ready(List(1, 2)).map(_ * 10).rowsOrEmpty, List(10, 20))
    assertEquals(Slice.Pending.map((n: Int) => n * 10).rowsOrEmpty, Nil)

  test("SliceOne.map maps a found value and keeps Pending and Absent"):
    assertEquals(SliceOne.Found(2).map(_ * 10), SliceOne.Found(20))
    assertEquals(SliceOne.Pending.map((n: Int) => n * 10), SliceOne.Pending)
    assertEquals(SliceOne.Absent.map((n: Int) => n * 10), SliceOne.Absent)
