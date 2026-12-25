package marcel.cli.naming

import munit.FunSuite

class CountedUnitSpec extends FunSuite:

  private enum Span extends CountedUnit:
    case Days, Hours, Milliseconds, Minutes

  test("a counted unit renders its amount in prose, singular for one") {
    assertEquals(Span.Days.prose(1), "1 day")
    assertEquals(Span.Hours.prose(3), "3 hours")
    assertEquals(Span.Milliseconds.prose(1), "1 millisecond")
    assertEquals(Span.Minutes.prose(0), "0 minutes")
  }
