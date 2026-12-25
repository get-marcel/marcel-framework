package marcel.ui

import java.time.{LocalDate, YearMonth}
import marcel.forms.{DateBounds, DateDraft, MonthBounds, MonthDraft, MonthWire}
import munit.FunSuite
import tyrian.{Event as HtmlEvent, *}
import tyrian.Html.{attribute, property}

class FeedbackDecisionsSpec extends FunSuite:

  private val refusingPattern = """pattern="(?!)""""

  test("required Date and Month text editors block whitespace while optional editors accept it"):
    val date = DateInput.State.empty.updated(DateInput.Event.Edited(DateDraft.Text("  ")))
    val month = MonthInput.State.empty.updated(MonthInput.Event.Edited(MonthDraft.Text("  ")))
    val requiredAttribute = List[Attr[Unit]](attribute("required", ""))
    val requiredProperty = List[Attr[Unit]](property("required", true))
    assert(
      DateInput(date, _ => (), "date", attrs = requiredAttribute).render.contains(refusingPattern)
    )
    assert(
      MonthInput(month, _ => (), "month", attrs = requiredProperty).render.contains(refusingPattern)
    )
    assert(!DateInput(date, _ => (), "date").render.contains(refusingPattern))
    assert(!MonthInput(month, _ => (), "month").render.contains(refusingPattern))

  test("Month keeps its text constraint after committing a value outside a nonnative bound"):
    val bounds = MonthBounds(max = Some(YearMonth.of(-1, 12)))
    val invalid = MonthInput.State.empty
      .updated(MonthInput.Event.Validated(MonthDraft.Text("2026-07")))
    val rendered = MonthInput(invalid, _ => (), "month", bounds = bounds).render
    assert(rendered.contains("""type="text""""), rendered)
    assert(rendered.contains(refusingPattern), rendered)
    val corrected = invalid.updated(MonthInput.Event.Validated(MonthDraft.Text("-0002-12")))
    val correctedHtml = MonthInput(corrected, _ => (), "month", bounds = bounds).render
    assert(correctedHtml.contains("""type="text""""), correctedHtml)
    assert(!correctedHtml.contains(refusingPattern), correctedHtml)

  test("Date and Month keep the native picker when a bound excludes no native value"):
    val zeroDay = DateBounds(min = Some(LocalDate.of(0, 6, 1)))
    val zeroMonth = MonthBounds(min = Some(YearMonth.of(0, 6)))
    assert(!DateDraft.isNativeRangeExcluded(zeroDay))
    assert(!MonthWire.isNativeRangeExcluded(zeroMonth))
    assert(DateDraft.isNativeRangeExcluded(DateBounds(max = Some(LocalDate.of(0, 12, 31)))))
    assert(DateDraft.isNativeRangeExcluded(DateBounds(min = Some(LocalDate.of(10000, 1, 1)))))
    assert(MonthWire.isNativeRangeExcluded(MonthBounds(max = Some(YearMonth.of(0, 12)))))
    assert(MonthWire.isNativeRangeExcluded(MonthBounds(min = Some(YearMonth.of(275760, 10)))))
    assert(!MonthWire.isNativeRangeExcluded(MonthBounds(min = Some(YearMonth.of(275760, 9)))))
    val date = DateInput(DateInput.State.empty, _ => (), "date", bounds = zeroDay).render
    assert(date.contains("""type="date""""), date)
    assert(!date.contains("min="), date)
    val month = MonthInput(MonthInput.State.empty, _ => (), "month", bounds = zeroMonth).render
    assert(month.contains("""type="month""""), month)
    assert(!month.contains("min="), month)

  test("the native-feedback wrap decision honors effective required and caller ownership"):
    val requiredAttr = List[Attr[Unit]](attribute("required", ""))
    assert(Internal.hasNativeFeedback(isRequired = true, Nil))
    assert(Internal.hasNativeFeedback(isRequired = false, requiredAttr))
    assert(!Internal.hasNativeFeedback(isRequired = false, Nil))
    val callerOwned = requiredAttr :+ HtmlEvent[Tyrian.Event, Unit]("invalid", _ => ())
    assert(!Internal.hasNativeFeedback(isRequired = true, callerOwned))

  test("the radio group speaker is the showing wrapper, else the first eligible, else the first"):
    final case class Owner(name: String, isShowing: Boolean, isEligible: Boolean)
    def speaker(owners: Owner*) =
      Internal.speakerOf[Owner](owners.toList, _.isShowing, _.isEligible).map(_.name)
    val barred = Owner("barred", isShowing = false, isEligible = false)
    val eligible = Owner("eligible", isShowing = false, isEligible = true)
    assertEquals(speaker(barred, eligible), Some("eligible"))
    assertEquals(speaker(barred), Some("barred"))
    assertEquals(speaker(eligible, barred.copy(isShowing = true)), Some("barred"))
    assertEquals(speaker(), None)

  test("a shown field error forces aria-invalid and appends its id to the caller's description"):
    val caller = List[Attr[Unit]](
      attribute("aria-invalid", "false"),
      attribute("aria-describedby", "help"),
      attribute("data-x", "kept")
    )
    assertEquals(Internal.withFieldError("code-error", hasError = false, caller), caller)
    assertEquals(
      Internal.withFieldError("code-error", hasError = true, caller),
      List[Attr[Unit]](
        attribute("data-x", "kept"),
        attribute("aria-invalid", "true"),
        attribute("aria-describedby", "help code-error")
      )
    )
    assertEquals(
      Internal.withFieldError("code-error", hasError = true, Nil),
      List[Attr[Unit]](
        attribute("aria-invalid", "true"),
        attribute("aria-describedby", "code-error")
      )
    )

  test("clearing native feedback removes only the alert's description token"):
    val original = Some("caller-hint\tother-error")
    val linked = Internal.linkedDescription(original, "native-alert", shouldLink = true)
    assertEquals(linked, Some("caller-hint other-error native-alert"))
    assertEquals(Internal.linkedDescription(linked, "native-alert", shouldLink = true), linked)
    assertEquals(
      Internal.linkedDescription(linked, "native-alert", shouldLink = false),
      Some("caller-hint other-error")
    )
    assertEquals(
      Internal.linkedDescription(original, "native-alert", shouldLink = false),
      original
    )
    assertEquals(
      Internal.linkedDescription(Some("native-alert"), "native-alert", shouldLink = false),
      None
    )
