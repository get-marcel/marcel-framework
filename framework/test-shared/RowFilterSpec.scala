package marcel.test

import marcel.core.RefTo
import marcel.read.{RowCondition, RowFilter}
import marcel.values.Email

import munit.FunSuite

import java.time.{Instant, LocalDate}
import scala.compiletime.testing.typeCheckErrors

class RowFilterSpec extends FunSuite:
  import RowFilterSpec.*

  private def conditionOf(filter: RowFilter[Visit]): String = filter.condition.toString

  test("a filter keeps the test it was written as"):
    val filter = RowFilter.of[Visit](_.guests > 2)
    assert(filter.matches(visit.copy(guests = 3)))
    assert(!filter.matches(visit))

  test("comparisons name the stored field and the stored form of the value"):
    assertEquals(conditionOf(RowFilter.of(_.name == "Ana")), "name = \"Ana\"")
    assertEquals(conditionOf(RowFilter.of(_.name != "Ana")), "not name = \"Ana\"")
    assertEquals(conditionOf(RowFilter.of(_.guests >= 2)), "guests >= 2")
    assertEquals(conditionOf(RowFilter.of(2 < _.guests)), "guests > 2")
    assertEquals(
      conditionOf(RowFilter.of(_.startAt.isBefore(Instant.ofEpochMilli(5)))),
      "startAt < 5"
    )
    assertEquals(
      conditionOf(RowFilter.of(_.day.isAfter(LocalDate.of(2026, 12, 26)))),
      "day > \"2026-12-26\""
    )
    assertEquals(conditionOf(RowFilter.of(_.isConfirmed)), "isConfirmed = true")

  test("optional fields translate through absence"):
    assertEquals(conditionOf(RowFilter.of(_.hostId.isEmpty)), "hostId is absent")
    assertEquals(conditionOf(RowFilter.of(_.hostId.isDefined)), "hostId is present")
    assertEquals(conditionOf(RowFilter.of(_.hostId.contains(host))), "hostId = \"host-1\"")
    assertEquals(conditionOf(RowFilter.of(_.hostId == Some(host))), "hostId = \"host-1\"")
    assertEquals(
      conditionOf(RowFilter.of(_.email.exists(_.value == "a@b.co"))),
      "(email is present and email = \"a@b.co\")"
    )
    assertEquals(
      conditionOf(RowFilter.of(_.email.forall(_.value == "a@b.co"))),
      "(email is absent or email = \"a@b.co\")"
    )

  test("a set of values and a value read once per filter"):
    val names = Set("Ana")
    assertEquals(
      conditionOf(RowFilter.of(visit => names.contains(visit.name))),
      "name in [\"Ana\"]"
    )
    var reads = 0
    def guests: Int =
      reads += 1
      2
    val filter = RowFilter.of[Visit](_.guests == guests)
    assertEquals(reads, 0)
    assertEquals(
      List(filter.condition, filter.condition).map(_.toString).distinct,
      List("guests = 2")
    )
    assertEquals(reads, 1)

  test("a constant that decides the filter leaves the other side unevaluated"):
    val chosen: Option[String] = None
    assertEquals(
      RowFilter.of[Visit](visit => chosen.isEmpty || visit.name == chosen.get).condition,
      RowCondition.Constant(true)
    )
    assertEquals(
      RowFilter.of[Visit](visit => chosen.isDefined && visit.name == chosen.get).condition,
      RowCondition.Constant(false)
    )

  test("a filter the database cannot run does not compile, and says what to write"):
    def refused(errors: List[scala.compiletime.testing.Error], reason: String): Unit =
      assertEquals(errors.size, 1, errors.map(_.message))
      assert(errors.head.message.contains(reason), errors.head.message)
    refused(
      typeCheckErrors("RowFilter.of[RowFilterSpec.Visit](_.name.startsWith(\"A\"))"),
      "write `.all.filter(...)`"
    )
    refused(
      typeCheckErrors("RowFilter.of[RowFilterSpec.Visit](_.label == \"A\")"),
      "'_.label == \"A\"' cannot run in the database"
    )
    refused(
      typeCheckErrors("RowFilter.of[RowFilterSpec.Visit](_.tags == List(\"A\"))"),
      "stored as nested JSON"
    )
    refused(
      typeCheckErrors("RowFilter.of[RowFilterSpec.Visit](RowFilterSpec.isLarge)"),
      "Write this filter as a lambda"
    )

object RowFilterSpec:
  private val host = RefTo[Host]("host-1")
  private val visit = Visit(
    "Ana",
    2,
    Instant.EPOCH,
    LocalDate.of(2026, 12, 25),
    isConfirmed = false,
    hostId = None,
    email = None,
    tags = Nil
  )

  final class Host

  final case class Visit(
      name: String,
      guests: Int,
      startAt: Instant,
      day: LocalDate,
      isConfirmed: Boolean,
      hostId: Option[RefTo[Host]],
      email: Option[Email],
      tags: List[String]
  ):
    def label: String = s"$name ($guests)"

  val isLarge: Visit => Boolean = _.guests > 10
