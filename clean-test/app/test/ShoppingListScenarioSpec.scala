//> using target.platform jvm

package app

import marcel.simulator.*
import marcel.values.*
import munit.CatsEffectSuite

import java.time.Instant

// marcel-contract-test: add-shopping-item
// marcel-contract-test: mark-shopping-item
// marcel-contract-test: remove-shopping-item
// marcel-contract-test: view-shopping-list
// marcel-contract-test: view-home
class ShoppingListScenarioSpec extends CatsEffectSuite:

  private def ownList = Scenario
    .of(AppMain, AppPorts.fakes)
    .startingAt(Instant.parse("2026-01-01T09:00:00Z"))
    .register("ana@example.com", as = "ana")
    .register("bia@example.com", as = "bia")
    .command(
      "ana",
      AddShoppingItemCommand(NonEmptyString.unsafe("Coffee")),
      creates = "coffee".as[ShoppingItem]
    )
    .commandExpecting(
      "bia",
      MarkShoppingItemCommand(ref("coffee"), isBought = true),
      expecting = ExpectedOutcome.Rejected
    )
    .commandExpecting(
      "bia",
      RemoveShoppingItemCommand(ref("coffee")),
      expecting = ExpectedOutcome.Rejected
    )
    .commandExpecting(
      Anonymous,
      AddShoppingItemCommand(NonEmptyString.unsafe("Tea")),
      expecting = ExpectedOutcome.Rejected
    )
    .command("ana", MarkShoppingItemCommand(ref("coffee"), isBought = true))
    .expect("the item is bought and only its owner sees it")(world =>
      assert(world.entityFor("coffee").isBought)
      assert(world.viewedBy("ana").canSee("coffee"))
      assert(!world.viewedBy("bia").canSee("coffee"))
      assertEquals(world.viewedBy(Anonymous).db.shoppingItems.all, Nil)
    )
    .command("ana", RemoveShoppingItemCommand(ref("coffee")))
    .expect("the list is empty again")(world => assertEquals(world.db.shoppingItems.all, Nil))

  test("a person keeps their own list"):
    ownList.run().map(trace => assertEquals(trace.createdRefs[ShoppingItem].size, 1))
