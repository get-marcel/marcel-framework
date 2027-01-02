package marcel.test

import io.circe.syntax.*
import marcel.core.*
import marcel.read.*
import munit.FunSuite

import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}

class TrackedRowsSpec extends FunSuite:

  private val rows: Map[Ref, EntityInstance] =
    Map(Ref("a") -> Map("name" -> "Ana".asJson), Ref("b") -> Map("name" -> "Bia".asJson))

  /** The answer of `read`, the refs looked up, and if it read every row. */
  private def reported[A](read: TrackedRows => A): (A, Set[Ref], Boolean) =
    val refs = AtomicReference(Set.empty[Ref])
    val didReadEveryRow = AtomicBoolean(false)
    val result = read(
      TrackedRows(
        rows,
        ref =>
          val _ = refs.updateAndGet(_ + ref)
        ,
        () => didReadEveryRow.set(true)
      )
    )
    (result, refs.get, didReadEveryRow.get)

  test("a lookup reports its ref, found or not"):
    assertEquals(reported(_.get(Ref("a"))), (rows.get(Ref("a")), Set(Ref("a")), false))
    assertEquals(reported(_.contains(Ref("z"))), (false, Set(Ref("z")), false))
    val asked = Set(Ref("a"), Ref("z"))
    assertEquals(reported(_.absent(asked)), (Set(Ref("z")), asked, false))
    assertEquals(reported(EntityRows.absent(_, asked)), (Set(Ref("z")), asked, false))

  test("any other read answers as the rows do and reports every row"):
    val reads = List[Map[Ref, EntityInstance] => Any](
      _.toList,
      _.keySet,
      _.keysIterator.toList,
      _.values.toList,
      _.size,
      _.isEmpty,
      _.removed(Ref("a")),
      _.updated(Ref("c"), Map.empty)
    )
    reads.foreach(read => assertEquals(reported(read), (read(rows), Set.empty[Ref], true)))

  test("the rows for an answer about one ref come back as they are, reported as that lookup"):
    val (rowsReadAt, refs, didReadEveryRow) = reported(_.rowsReadAt(Ref("a")))
    assert(rowsReadAt eq rows)
    assertEquals((refs, didReadEveryRow), (Set(Ref("a")), false))

  test("the rows themselves come back as they are, reported as read whole"):
    val (everyRow, refs, didReadEveryRow) = reported(_.everyRow)
    assert(everyRow eq rows)
    assertEquals((refs, didReadEveryRow), (Set.empty[Ref], true))
