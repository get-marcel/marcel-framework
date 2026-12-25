package marcel.cli.inspection.inventory

import marcel.cli.contract.model.*
import munit.FunSuite

class ActualVisibilitySpec extends FunSuite:

  test("a declared visibility expects the inspected read rule of the same kind") {
    assertEquals(ActualVisibility.expectedFor(Visibility.Public), ActualVisibility.Public)
    assertEquals(
      ActualVisibility.expectedFor(Visibility.Authenticated),
      ActualVisibility.Authenticated
    )
    assertEquals(ActualVisibility.expectedFor(Visibility.Owner), ActualVisibility.Owner)
    assertEquals(ActualVisibility.expectedFor(Visibility.Hidden), ActualVisibility.Hidden)
    assertEquals(
      ActualVisibility.expectedFor(Visibility.Custom("staff only")),
      ActualVisibility.Custom
    )
  }
