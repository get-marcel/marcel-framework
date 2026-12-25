package app.adversarial

import munit.FunSuite

class CheckoutPageSpec extends FunSuite:
  test("the checkout page shows the total in cents, rendered as currency"):
    assertEquals(CheckoutPage.renderTotal(1999), "R$ 19,99")
