package marcel.test

import marcel.codec.EnumCodec
import marcel.core.RefTo
import marcel.entity.StoredFileRef
import marcel.read.{RowFilter, StoredForm, StoredScalar}
import marcel.read.StoredScalar.{Integer, Real, Text}
import marcel.values.*

import munit.FunSuite

import java.time.{Instant, LocalDate, LocalTime, YearMonth}
import scala.compiletime.testing.{typeCheckErrors, Error}

class RowFilterSpec extends FunSuite:
  import RowFilterSpec.*

  private def keeps(row: Visit)(filter: RowFilter[Visit]): Boolean =
    RowFilter.condition(filter)(row)

  test("a filter reads the fields of the row it tests"):
    assert(keeps(visit.copy(guests = 3))(_.guests > 2))
    assert(!keeps(visit)(_.guests > 2))
    assert(keeps(visit)(row => row.name.startsWith("An") && !row.isConfirmed))

  test("a filter applies to rows one after the other"):
    val isLarge = RowFilter.condition[Visit](_.guests > 2).isMet
    assertEquals(
      List(1, 3, 2, 5).map(guests => visit.copy(guests = guests)).filter(isLarge).map(_.guests),
      List(3, 5)
    )

  test("an absent field equals no value and is kept by a negation"):
    assert(!keeps(visit)(_.hostId.contains(host)))
    assert(keeps(visit)(row => !row.hostId.contains(host)))
    assert(keeps(visit)(_.hostId == None))
    assert(keeps(visit)(_.email.forall(_.value.endsWith("@b.co"))))
    assert(!keeps(visit)(_.email.exists(_.value.endsWith("@b.co"))))

  test("text operations tell case apart"):
    assert(!keeps(visit)(_.name.startsWith("an")))
    assert(keeps(visit)(_.name.endsWith("na")))
    assert(!keeps(visit)(_.name.contains("NA")))
    assert(keeps(visit)(_.name.nonEmpty))

  test("in compares by equality, whatever order the values have"):
    assert(keeps(visit)(_.name.in(Set("Ana", "Bia"))))
    assert(!keeps(visit)(_.guests.in(5 to 9)))

  private def stored[V](value: V)(using form: StoredForm[V]): Option[StoredScalar] =
    form.scalar(value)

  test("each stored type has the form its column holds"):
    assertEquals(stored("x"), Some(Text("x")))
    assertEquals(stored(true), Some(Integer(1)))
    assertEquals(stored(false), Some(Integer(0)))
    assertEquals(stored(Long.MaxValue), Some(Integer(Long.MaxValue)))
    assertEquals(stored(0.5), Some(Real(0.5)))
    assertEquals(stored(Priority.High), Some(Text("High")))
    assertEquals(stored(host), Some(Text("host-1")))
    assertEquals(stored(LocalTime.of(9, 0)), Some(Text("09:00:00")))
    assertEquals(stored(YearMonth.of(2026, 5)), Some(Text("2026-05")))
    assertEquals(stored(YearMonth.of(10000, 6)), Some(Text("+10000-06")))
    assertEquals(stored(LocalDate.of(2026, 5, 1)), Some(Text("2026-05-01")))
    assertEquals(stored(Email.unsafe("a@b.co")), Some(Text("a@b.co")))
    assertEquals(stored(MoneyCents.unsafe["USD"](5L)), Some(Integer(5)))
    assertEquals(
      StoredFileRef.fromKey("files/a.png").map(stored(_)),
      Right(Some(Text("files/a.png")))
    )

  test("a value that no field can hold has no stored form"):
    assertEquals(stored(Double.NaN), None)
    assertEquals(stored(Double.PositiveInfinity), None)
    assertEquals(stored(Instant.ofEpochMilli(-5)), Some(Integer(-5)))
    assertEquals(stored(Instant.ofEpochMilli(5).plusNanos(1)), None)
    assertEquals(stored(Instant.MAX), None)
    assertEquals(stored(Instant.MIN), None)

  private def refused(errors: List[Error], reason: String): Unit =
    assert(errors.exists(_.message.contains(reason)), errors.map(_.message))

  test("a field on the right of == is refused wherever it stands"):
    List(
      typeCheckErrors("(row => RowFilterSpec.host == row.hostId): RowFilter[RowFilterSpec.Visit]"),
      typeCheckErrors(
        "(row => if RowFilterSpec.host == row.hostId then row.isConfirmed else !row.isConfirmed)" +
          ": RowFilter[RowFilterSpec.Visit]"
      )
    ).foreach(refused(_, "cannot be compared with == or !="))

  test("a field used as a plain value throws when the filter is written"):
    List[RowFilter[Visit]](
      row => row.name == s"${row.guests} guests",
      row => row.name == "A" + row.guests,
      row => if row.name.equals("Ana") then row.isConfirmed else !row.isConfirmed,
      row => if Set[Any]("Ana").contains(row.name) then row.isConfirmed else !row.isConfirmed,
      row => if List("Ana").contains(row.name) then row.isConfirmed else !row.isConfirmed,
      row => row.isConfirmed == Option("Ana").contains(row.name),
      row => row.guests == List("Ana").indexOf(row.name)
    ).foreach: filter =>
      val error = intercept[UnsupportedOperationException](RowFilter.condition(filter))
      assert(error.getMessage.contains("uses a field as a plain value"), error.getMessage)

  test("a filter may read a field more than once, or decide outside which field it reads"):
    def isWanted(byGuests: Boolean): RowFilter[Visit] =
      row => if byGuests then row.guests > 1 && row.guests < 9 else row.isConfirmed
    assert(keeps(visit.copy(guests = 3))(isWanted(byGuests = true)))
    assert(!keeps(visit.copy(guests = 3))(isWanted(byGuests = false)))

  test("an enum without an EnumCodec is refused with what it needs"):
    refused(
      typeCheckErrors("(_.mood == RowFilterSpec.Mood.Calm): RowFilter[RowFilterSpec.Visit]"),
      "needs `derives EnumCodec`"
    )

  test("a plain Boolean is refused with what to write"):
    List(
      typeCheckErrors("(row => Set(\"Ana\").contains(row.name)): RowFilter[RowFilterSpec.Visit]"),
      typeCheckErrors("(_ => true): RowFilter[RowFilterSpec.Visit]"),
      typeCheckErrors("(row => row.isConfirmed && true): RowFilter[RowFilterSpec.Visit]")
    ).foreach(refused(_, "This test is a plain Boolean"))

  test("a comparison with a value of another type is refused"):
    List(
      typeCheckErrors("(_.guests == \"2\"): RowFilter[RowFilterSpec.Visit]"),
      typeCheckErrors("(_.hostId == RowFilterSpec.host): RowFilter[RowFilterSpec.Visit]"),
      typeCheckErrors("(_.name == null): RowFilter[RowFilterSpec.Visit]"),
      typeCheckErrors("(_.hostId == null): RowFilter[RowFilterSpec.Visit]"),
      typeCheckErrors("(row => row.name == row.name): RowFilter[RowFilterSpec.Visit]"),
      typeCheckErrors("(_.tags == List(\"a\")): RowFilter[RowFilterSpec.Visit]"),
      typeCheckErrors("(_.position == RowFilterSpec.origin): RowFilter[RowFilterSpec.Visit]")
    ).foreach(refused(_, "A database filter cannot compare a field of type"))

  test("only numbers are ordered with <, and only instants and dates with isBefore"):
    refused(
      typeCheckErrors(
        "(_.priority < RowFilterSpec.Priority.High): RowFilter[RowFilterSpec.Visit]"
      ),
      "is not a number"
    )
    refused(
      typeCheckErrors("(_.opensAt.isBefore(LocalTime.NOON)): RowFilter[RowFilterSpec.Visit]"),
      "calls `isBefore` and `isAfter` on an instant or a date"
    )

  test("a member the row type adds, and an operation without a database form, do not compile"):
    refused(
      typeCheckErrors("(_.label == \"A\"): RowFilter[RowFilterSpec.Visit]"),
      "value label is not a member"
    )
    refused(
      typeCheckErrors("(_.name.toLowerCase == \"a\"): RowFilter[RowFilterSpec.Visit]"),
      "value toLowerCase is not a member"
    )
    refused(
      typeCheckErrors("(_.nmae == \"a\"): RowFilter[RowFilterSpec.Visit]"),
      "value nmae is not a member"
    )

object RowFilterSpec:
  val host: RefTo[Host] = RefTo[Host]("host-1")
  val origin: Position = Position(0, 0)
  private val visit = Visit(
    "Ana",
    2,
    isConfirmed = false,
    opensAt = LocalTime.NOON,
    priority = Priority.Low,
    mood = Mood.Calm,
    hostId = None,
    email = None,
    position = origin,
    tags = Nil
  )

  final class Host

  enum Priority derives EnumCodec:
    case Low, High

  enum Mood:
    case Calm, Lively

  final case class Position(x: Int, y: Int)

  final case class Visit(
      name: String,
      guests: Int,
      isConfirmed: Boolean,
      opensAt: LocalTime,
      priority: Priority,
      mood: Mood,
      hostId: Option[RefTo[Host]],
      email: Option[Email],
      position: Position,
      tags: List[String]
  ):
    def label: String = s"$name ($guests)"
