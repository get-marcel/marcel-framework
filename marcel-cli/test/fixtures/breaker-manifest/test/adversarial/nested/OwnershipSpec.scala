package app.adversarial.nested

import munit.FunSuite

class OwnershipSpec extends FunSuite:
  test("another customer's order is not readable"):
    assertEquals(Orders.visibleTo(customerId = "other"), Nil)
