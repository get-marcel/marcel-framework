package app.adversarial

import munit.FunSuite

class RefundWindowSpec extends FunSuite:
  test("a refund requested after the window is refused"):
    assertEquals(RefundPolicy.decide(daysSincePurchase = 31), Refused)
