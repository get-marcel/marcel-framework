package marcel.cli.contract.rules

import cats.data.NonEmptyList
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import munit.FunSuite

final class DerivedNameConflictsSpec extends FunSuite:
  import ContractFixtures.DerivedNameShapes.*

  private def conflictsOf(entities: List[Entity], cases: List[UseCase]): List[DerivedNameConflict] =
    DerivedNameConflicts.conflicts(
      ContractFixtures.resolvedReferences(documentOf(entities, cases))
    )

  test("no conflict when the same name is derived twice for the same fields") {
    val city = ValueShape.ObjectOf(List(field("name", ValueShape.Text())))
    val entity = Entity(
      "order",
      "Order",
      "Order",
      "An order.",
      List(
        field("address", ValueShape.ObjectOf(List(field("city", city)))),
        field("addressCity", city)
      ),
      visibility = Visibility.Authenticated
    )
    assertEquals(conflictsOf(List(entity), Nil), Nil)
  }

  test("two positions deriving one name for different fields conflict") {
    val entity = Entity(
      "order",
      "Order",
      "Order",
      "An order.",
      List(
        field(
          "address",
          ValueShape.ObjectOf(
            List(field("city", ValueShape.ObjectOf(List(field("name", ValueShape.Text())))))
          )
        ),
        field(
          "addressCity",
          ValueShape.ObjectOf(List(field("code", ValueShape.Text())))
        )
      ),
      visibility = Visibility.Authenticated
    )
    val conflicts = conflictsOf(List(entity), Nil)
    assert(
      conflicts.exists {
        case DerivedNameConflict.Divergent("OrderAddressCity", _, _) => true
        case _ => false
      },
      conflicts
    )
  }

  test("a derived name that is already an entity, its New shape, or a use case ref conflicts") {
    val entity = Entity(
      "order",
      "Order",
      "Order",
      "An order.",
      List(field("line", ValueShape.ObjectOf(List(field("sku", ValueShape.Text()))))),
      visibility = Visibility.Authenticated
    )
    val collidingEntity =
      Entity(
        "order-line",
        "Order line",
        "OrderLine",
        "A line.",
        List(field("sku", ValueShape.Text())),
        visibility = Visibility.Authenticated
      )
    val conflicts = conflictsOf(List(entity, collidingEntity), Nil)
    assert(
      conflicts.exists {
        case DerivedNameConflict.Reserved("OrderLine", _, owner) => owner.contains("order-line")
        case _ => false
      },
      conflicts
    )

    val summary =
      query("OrderSummaryQuery", ValueShape.ObjectOf(List(field("total", ValueShape.Integer()))))
    val clashing = UseCase.Command(
      "other",
      "Other",
      "OrderSummaryResult",
      effects = NonEmptyList.one(Effect.EmitEvent("Happened"))
    )
    val queryConflicts = conflictsOf(Nil, List(summary, clashing))
    assert(
      queryConflicts.exists {
        case DerivedNameConflict.Reserved("OrderSummaryResult", _, _) => true
        case _ => false
      },
      queryConflicts
    )
  }

  test("one name derived twice compares a reference by its target's ref, not its id") {
    def order(innerOwner: String): Entity = Entity(
      "order",
      "Order",
      "Order",
      "An order.",
      List(
        field(
          "address",
          ValueShape.ObjectOf(
            List(
              field(
                "city",
                ValueShape.ObjectOf(List(field("owner", ValueShape.Reference(innerOwner))))
              )
            )
          )
        ),
        field(
          "addressCity",
          ValueShape.ObjectOf(List(field("owner", ValueShape.Reference("user"))))
        )
      ),
      visibility = Visibility.Authenticated
    )
    def referenced(id: String, ref: String): Entity =
      Entity(id, ref, ref, s"A $id.", visibility = Visibility.Authenticated)
    assertEquals(conflictsOf(List(order("account"), referenced("account", "User")), Nil), Nil)
    val conflicts = conflictsOf(List(order("customer"), referenced("customer", "Customer")), Nil)
    assert(
      conflicts.exists {
        case DerivedNameConflict.Divergent("OrderAddressCity", _, _) => true
        case _ => false
      },
      conflicts
    )
  }

  // Unsupported facets do not affect generated source conflicts.
  test("a facet the emitted type does not carry is not a conflict") {
    val entity = Entity(
      "order",
      "Order",
      "Order",
      "An order.",
      List(
        field(
          "line",
          ValueShape.ObjectOf(
            List(
              field(
                "item",
                ValueShape.ObjectOf(
                  List(field("price", ValueShape.Money(ContractFixtures.currency("BRL"))))
                )
              )
            )
          )
        ),
        field(
          "lineItem",
          ValueShape.ObjectOf(
            List(
              field("price", ValueShape.Money(ContractFixtures.currency("BRL"), minCents = Some(1)))
            )
          )
        )
      ),
      visibility = Visibility.Authenticated
    )
    assertEquals(conflictsOf(List(entity), Nil), Nil)
  }

  test("a derived name the skeleton or the framework owns is reserved") {
    val entity = Entity(
      "app",
      "App",
      "App",
      "An app.",
      List(
        field("main", ValueShape.ObjectOf(List(field("title", ValueShape.Text())))),
        field("scope", ValueShape.ObjectOf(List(field("label", ValueShape.Text()))))
      ),
      visibility = Visibility.Authenticated
    )
    val owners = conflictsOf(List(entity), Nil).collect {
      case DerivedNameConflict.Reserved(name, _, _) => name
    }
    assertEquals(owners.sorted, List("AppMain", "AppScope"))

    val framework = Entity(
      "event",
      "Event",
      "Event",
      "An event.",
      List(field("draft", ValueShape.ObjectOf(List(field("body", ValueShape.Text()))))),
      visibility = Visibility.Authenticated
    )
    assert(
      conflictsOf(List(framework), Nil).exists {
        case DerivedNameConflict.Reserved("EventDraft", _, _) => true
        case _ => false
      }
    )

    // App declarations can shadow generated spec aliases.
    val alias = Entity(
      "authed",
      "Authed",
      "Authed",
      "An authed thing.",
      List(field("query", ValueShape.ObjectOf(List(field("term", ValueShape.Text()))))),
      visibility = Visibility.Authenticated
    )
    assert(
      conflictsOf(List(alias), Nil).exists {
        case DerivedNameConflict.Reserved("AuthedQuery", _, _) => true
        case _ => false
      }
    )
    val liveAlias = alias.copy(fields =
      List(field("liveQuery", ValueShape.ObjectOf(List(field("term", ValueShape.Text())))))
    )
    assert(
      conflictsOf(List(liveAlias), Nil).exists {
        case DerivedNameConflict.Reserved("AuthedLiveQuery", _, _) => true
        case _ => false
      }
    )
    val liveSpec = alias.copy(
      ref = "LiveQuery",
      fields = List(field("spec", ValueShape.ObjectOf(List(field("term", ValueShape.Text())))))
    )
    assertEquals(
      conflictsOf(List(liveSpec), Nil).collect { case DerivedNameConflict.Reserved(name, _, _) =>
        name
      },
      List("LiveQuerySpec")
    )
  }

  test("a framework name scaffold never imports beside derived products is not reserved") {
    def withInterval(ref: String): Entity = Entity(
      ref.toLowerCase,
      ref,
      ref,
      s"A $ref.",
      List(field("interval", ValueShape.ObjectOf(List(field("label", ValueShape.Text()))))),
      visibility = Visibility.Authenticated
    )
    assertEquals(conflictsOf(List(withInterval("Date"), withInterval("DateTime")), Nil), Nil)
  }

  test("a clean contract has no conflicts") {
    val entity = Entity(
      "order",
      "Order",
      "Order",
      "An order.",
      List(field("address", ValueShape.ObjectOf(List(field("city", ValueShape.Text()))))),
      visibility = Visibility.Authenticated
    )
    val summary = query("OrderSummaryQuery", ValueShape.ListOf(slot))
    assertEquals(conflictsOf(List(entity), List(summary)), Nil)
  }
