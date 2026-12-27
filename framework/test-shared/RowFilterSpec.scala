package marcel.test

import marcel.codec.EnumCodec
import marcel.core.RefTo
import marcel.read.{Comparison, RowFilter}
import marcel.read.RowCondition.*
import marcel.read.StoredScalar.{Bool, Integer, Text}
import marcel.values.Email

import cats.data.NonEmptyList
import munit.FunSuite

import java.time.{Instant, LocalDate, LocalTime}
import scala.compiletime.testing.{typeCheckErrors, Error}

class RowFilterSpec extends FunSuite:
  import RowFilterSpec.*

  test("a filter keeps the test it was written as"):
    val filter = RowFilter.of[Visit](_.guests > 2)
    assert(filter(visit.copy(guests = 3)))
    assert(!filter(visit))

  test("comparisons name the stored field and the stored form of the value"):
    assertEquals(RowFilter.of[Visit](_.name == "Ana").condition, Equals("name", Text("Ana")))
    assertEquals(RowFilter.of[Visit](_.name != "Ana").condition, Not(Equals("name", Text("Ana"))))
    assertEquals(
      RowFilter.of[Visit](_.guests >= 2).condition,
      Compares("guests", Comparison.GreaterOrEqual, Integer(2))
    )
    assertEquals(
      RowFilter.of[Visit](2 < _.guests).condition,
      Compares("guests", Comparison.Greater, Integer(2))
    )
    assertEquals(
      RowFilter.of[Visit](_.startAt.isBefore(Instant.ofEpochMilli(5))).condition,
      Compares("startAt", Comparison.Less, Integer(5))
    )
    assertEquals(
      RowFilter.of[Visit](_.day.isAfter(LocalDate.of(2026, 12, 26))).condition,
      Compares("day", Comparison.Greater, Text("2026-12-26"))
    )
    assertEquals(
      RowFilter.of[Visit](_.priority == Priority.High).condition,
      Equals("priority", Text("High"))
    )
    assertEquals(RowFilter.of[Visit](_.isConfirmed).condition, Equals("isConfirmed", Bool(true)))

  test("optional fields translate through absence"):
    val hasHost = Equals("hostId", Text("host-1"))
    val hasEmail = Equals("email", Text("a@b.co"))
    assertEquals(RowFilter.of[Visit](_.hostId.isEmpty).condition, Absent("hostId"))
    assertEquals(RowFilter.of[Visit](_.hostId.isDefined).condition, Not(Absent("hostId")))
    assertEquals(RowFilter.of[Visit](_.hostId.contains(host)).condition, hasHost)
    assertEquals(RowFilter.of[Visit](_.hostId == Some(host)).condition, hasHost)
    assertEquals(
      RowFilter.of[Visit](_.email.exists(_.value == "a@b.co")).condition,
      And(Not(Absent("email")), hasEmail)
    )
    assertEquals(
      RowFilter.of[Visit](_.email.forall(_.value == "a@b.co")).condition,
      Or(Absent("email"), hasEmail)
    )

  test("a set of values"):
    val names = Set("Ana")
    assertEquals(
      RowFilter.of[Visit](visit => names.contains(visit.name)).condition,
      OneOf("name", NonEmptyList.one(Text("Ana")))
    )

  test("each condition reads the outside values again"):
    var guests = 2
    val filter = RowFilter.of[Visit](_.guests == guests)
    assertEquals(filter.condition, Equals("guests", Integer(2)))
    guests = 3
    assertEquals(filter.condition, Equals("guests", Integer(3)))
    assert(filter(visit.copy(guests = 3)))

  test("a constant that decides the filter leaves the other side unevaluated"):
    val chosen: Option[String] = None
    assertEquals(
      RowFilter.of[Visit](visit => chosen.isEmpty || visit.name == chosen.get).condition,
      Constant(true)
    )
    assertEquals(
      RowFilter.of[Visit](visit => !chosen.isDefined || visit.name == chosen.get).condition,
      Constant(true)
    )
    assertEquals(
      RowFilter.of[Visit](visit => chosen.isDefined && visit.name == chosen.get).condition,
      Constant(false)
    )
    assertEquals(
      RowFilter
        .of[Visit](visit => visit.isConfirmed && chosen.isDefined && visit.name == chosen.get)
        .condition,
      Constant(false)
    )
    assertEquals(
      RowFilter
        .of[Visit](visit => visit.isConfirmed || chosen.isEmpty || visit.name == chosen.get)
        .condition,
      Constant(true)
    )

  private def refused(errors: List[Error], reason: String): Unit =
    assertEquals(errors.size, 1, errors.map(_.message))
    assert(errors.head.message.contains(reason), errors.head.message)

  test("only numbers, instants and dates are ordered"):
    refused(
      typeCheckErrors(
        "RowFilter.of[RowFilterSpec.Visit](_.priority < RowFilterSpec.Priority.High)"
      ),
      "cannot run in the database"
    )
    refused(
      typeCheckErrors(
        "RowFilter.of[RowFilterSpec.Visit](_.priority.isBefore(RowFilterSpec.Priority.High))"
      ),
      "cannot run in the database"
    )
    refused(
      typeCheckErrors("RowFilter.of[RowFilterSpec.Visit](_.opensAt.isBefore(LocalTime.NOON))"),
      "cannot run in the database"
    )

  test("a range or a sorted set is refused with what to write"):
    refused(
      typeCheckErrors(
        "RowFilter.of[RowFilterSpec.Visit](visit => (0 to 1000000).contains(visit.guests))"
      ),
      "Compare the field with the ends of the range"
    )
    refused(
      typeCheckErrors(
        "RowFilter.of[RowFilterSpec.Visit](visit => (0L to 9L).contains(visit.durationMillis))"
      ),
      "Compare the field with the ends of the range"
    )
    refused(
      typeCheckErrors(
        "RowFilter.of[RowFilterSpec.Visit](visit => " +
          "scala.collection.immutable.TreeSet(\"a\").contains(visit.name))"
      ),
      "Write `.toList.contains(...)`"
    )

  test("a filter the database cannot run does not compile, and says what to write"):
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
    durationMillis = 0L,
    opensAt = LocalTime.NOON,
    priority = Priority.Low,
    hostId = None,
    email = None,
    tags = Nil
  )

  final class Host

  enum Priority derives EnumCodec:
    case Low, High

    def <(other: Priority): Boolean = ordinal < other.ordinal
    def isBefore(other: Priority): Boolean = this < other

  final case class Visit(
      name: String,
      guests: Int,
      startAt: Instant,
      day: LocalDate,
      isConfirmed: Boolean,
      durationMillis: Long,
      opensAt: LocalTime,
      priority: Priority,
      hostId: Option[RefTo[Host]],
      email: Option[Email],
      tags: List[String]
  ):
    def label: String = s"$name ($guests)"

  val isLarge: Visit => Boolean = _.guests > 10
