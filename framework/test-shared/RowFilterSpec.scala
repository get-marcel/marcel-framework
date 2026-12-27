package marcel.test

import marcel.codec.EnumCodec
import marcel.core.{FieldDef, RefTo}
import marcel.forms.{FieldConstraint, MarcelPrimitive}
import marcel.read.{Comparison, RowFilter}
import marcel.read.RowCondition.*
import marcel.read.StoredScalar.{Integer, Text}
import marcel.values.{Email, PositiveDuration}

import cats.data.NonEmptyList
import io.circe.Encoder
import munit.FunSuite

import java.time.{Instant, LocalDate, LocalTime}
import scala.collection.immutable.TreeSet
import scala.compiletime.testing.{typeCheckErrors, Error}
import scala.concurrent.duration.{DurationInt, FiniteDuration}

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
    assertEquals(RowFilter.of[Visit](_.isConfirmed).condition, Equals("isConfirmed", Integer(1)))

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

  private def refusedWhenBuilt(filter: RowFilter[Visit], reason: String): Unit =
    val error = intercept[IllegalArgumentException](filter.condition)
    assert(error.getMessage.contains(reason), error.getMessage)

  test("a range that its static type hides is refused when the condition is built"):
    val sizes: Seq[Int] = 1 to 1000000
    val durations: Seq[Long] = 0L to 9L
    val reason = "Compare the field with the ends of the range"
    refusedWhenBuilt(RowFilter.of(visit => sizes.contains(visit.guests)), reason)
    refusedWhenBuilt(RowFilter.of(visit => durations.contains(visit.durationMillis)), reason)

  test("a sorted set that its static type hides is refused when the condition is built"):
    val names: Set[String] = TreeSet("a")(using Ordering.by((text: String) => text.toLowerCase))
    val mutable: collection.Set[String] = collection.mutable.TreeSet("a")
    val hosts: Set[Option[RefTo[Host]]] =
      TreeSet(Option(host))(using Ordering.by((ref: Option[RefTo[Host]]) => ref.map(_.value)))
    val reason = "Write `.toList.contains(...)`"
    refusedWhenBuilt(RowFilter.of(visit => names.contains(visit.name)), reason)
    refusedWhenBuilt(RowFilter.of(visit => mutable.contains(visit.name)), reason)
    refusedWhenBuilt(RowFilter.of(visit => hosts.contains(visit.hostId)), reason)

  test("a comparison with null is refused with what to write"):
    List(
      typeCheckErrors("RowFilter.of[RowFilterSpec.Visit](_.name == null)"),
      typeCheckErrors("RowFilter.of[RowFilterSpec.Visit](_.name != null)"),
      typeCheckErrors("RowFilter.of[RowFilterSpec.Visit](null == _.name)"),
      typeCheckErrors("RowFilter.of[RowFilterSpec.Visit](_.hostId == null)"),
      typeCheckErrors("RowFilter.of[RowFilterSpec.Visit](_.hostId.contains(null))")
    ).foreach(refused(_, "is never null. Write `isEmpty`"))

  test("a duration compares through millis, not through value"):
    assertEquals(
      RowFilter.of[Visit](_.break.exists(_.millis > 5L)).condition,
      And(Not(Absent("break")), Compares("break", Comparison.Greater, Integer(5)))
    )
    refused(
      typeCheckErrors(
        "RowFilter.of[RowFilterSpec.Visit](_.break.exists(_.value > RowFilterSpec.pause))"
      ),
      "cannot run in the database"
    )

  test("a primitive of the app that is stored as nested JSON is a programmer error"):
    val error = intercept[IllegalArgumentException](
      RowFilter.of[Place](_.position == Position(1, 2)).condition
    )
    assert(error.getMessage.contains("JSON of type Array"), error.getMessage)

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
    break = None,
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
      break: Option[PositiveDuration],
      tags: List[String]
  ):
    def label: String = s"$name ($guests)"

  final case class Position(x: Int, y: Int)

  object Position:
    given Encoder[Position] =
      Encoder.encodeTuple2[Int, Int].contramap(position => (position.x, position.y))
    given MarcelPrimitive[Position] with
      def fieldDef(required: Boolean): FieldDef = FieldDef.Json(required)
      def constraints: List[FieldConstraint] = Nil

  final case class Place(position: Position)

  val pause: FiniteDuration = 5.minutes

  val isLarge: Visit => Boolean = _.guests > 10
