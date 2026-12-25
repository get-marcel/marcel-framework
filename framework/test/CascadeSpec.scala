package marcel.test

import java.time.Instant

import cats.data.NonEmptyList
import io.circe.Json
import marcel.core.*
import marcel.entity.*
import marcel.entity.Cascade.{DerivedWrite, RestrictHit}
import munit.FunSuite

class CascadeSpec extends FunSuite:

  private def env(id: String): EventEnvelope =
    EventEnvelope(EventId(id), Instant.EPOCH, TxnId("txn"), None)

  private def deleted(entity: String, ref: String): Event =
    Event.EntityDeleted(env("d-" + ref), EntityName(entity), Ref(ref), Version(1))

  private def updated(entity: String, ref: String, data: Map[String, Json]): Event =
    Event.FieldUpdated(env("u-" + ref), EntityName(entity), Ref(ref), data, Version(1))

  private def refField(target: String, policy: OnDeleteRule, required: Boolean = true): FieldDef =
    FieldDef.Ref(required = required, entity = EntityName(target), onDelete = policy)

  private def entityDef(name: String, fields: (String, FieldDef)*): EntityDef[Json] =
    EntityDef[Json](name = EntityName(name), fields = fields.toMap)

  private def defsOf(eds: EntityDef[?]*): Map[EntityName, EntityDef[?]] =
    eds.map(d => d.name -> d).toMap

  private def stateOf(items: (String, String, Map[String, Json])*): RawDb =
    items.groupMap(_._1) { case (_, ref, data) => Ref(ref) -> data }.map { case (entName, pairs) =>
      EntityName(entName) -> pairs.toMap
    }

  private def derive(
      defs: Map[EntityName, EntityDef[?]],
      state: RawDb,
      events: List[Event]
  ): Either[RestrictHit, List[DerivedWrite]] =
    Cascade.derive(defs, Cascade.buildIndex(defs), state, events)

  private def delete(entity: String, ref: String): DerivedWrite =
    DerivedWrite.Delete(EntityName(entity), Ref(ref))

  private def nullify(entity: String, ref: String, field: String): DerivedWrite =
    DerivedWrite.Nullify(EntityName(entity), Ref(ref), field)

  private def restrictHit(
      target: String,
      targetRef: String,
      fromEntity: String,
      fieldName: String,
      firstReferrer: String,
      otherReferrers: String*
  ): RestrictHit =
    RestrictHit(
      EntityName(target),
      Ref(targetRef),
      EntityName(fromEntity),
      fieldName,
      NonEmptyList(Ref(firstReferrer), otherReferrers.toList.map(Ref(_)))
    )

  test("OnDeleteRule.defaultFor restricts a required ref and nullifies an optional one"):
    assertEquals(OnDeleteRule.defaultFor(required = true), OnDeleteRule.Restrict)
    assertEquals(OnDeleteRule.defaultFor(required = false), OnDeleteRule.Nullify)

  test("OnDeleteRule.wireName spells each rule in lower case"):
    assertEquals(
      OnDeleteRule.values.toList.map(OnDeleteRule.wireName),
      List("cascade", "restrict", "nullify")
    )

  // buildIndex

  test("buildIndex: keys by target entity; lists every referring (entity, field, policy)"):
    val orderDef = entityDef("order")
    val lineDef = entityDef(
      "line",
      "orderId" -> refField("order", OnDeleteRule.Cascade),
      "alt" -> refField("order", OnDeleteRule.Nullify, required = false)
    )
    val defs = defsOf(orderDef, lineDef)
    val idx = Cascade.buildIndex(defs)
    val ordersRefs = idx.getOrElse(EntityName("order"), Nil)
    assertEquals(ordersRefs.size, 2)
    val byField = ordersRefs.groupBy(_.fieldName)
    assertEquals(byField("orderId").head.onDelete, OnDeleteRule.Cascade)
    assertEquals(byField("alt").head.onDelete, OnDeleteRule.Nullify)

  test("buildIndex: entities without refs absent from the index"):
    val a = entityDef("a")
    val b = entityDef("b", "name" -> FieldDef.Str(required = false))
    val idx = Cascade.buildIndex(defsOf(a, b))
    assertEquals(idx, Map.empty[EntityName, List[Cascade.Referrer]])

  // Cascade

  test("cascade single-level: deleting parent derives a delete for each child"):
    val cartDef = entityDef("cart")
    val itemDef = entityDef("item", "cartId" -> refField("cart", OnDeleteRule.Cascade))
    val state = stateOf(
      ("cart", "c1", Map.empty),
      ("item", "i1", Map("cartId" -> Json.fromString("c1"))),
      ("item", "i2", Map("cartId" -> Json.fromString("c1"))),
      ("item", "iX", Map("cartId" -> Json.fromString("other")))
    )
    assertEquals(
      derive(defsOf(cartDef, itemDef), state, List(deleted("cart", "c1"))),
      Right(List(delete("item", "i1"), delete("item", "i2")))
    )

  test("cascade transitive: A → B → C → D derives deletes breadth first"):
    val a = entityDef("a")
    val b = entityDef("b", "aId" -> refField("a", OnDeleteRule.Cascade))
    val c = entityDef("c", "bId" -> refField("b", OnDeleteRule.Cascade))
    val d = entityDef("d", "cId" -> refField("c", OnDeleteRule.Cascade))
    val state = stateOf(
      ("a", "a1", Map.empty),
      ("b", "b1", Map("aId" -> Json.fromString("a1"))),
      ("b", "b2", Map("aId" -> Json.fromString("a1"))),
      ("c", "c1", Map("bId" -> Json.fromString("b1"))),
      ("c", "c2", Map("bId" -> Json.fromString("b2"))),
      ("d", "d1", Map("cId" -> Json.fromString("c1")))
    )
    assertEquals(
      derive(defsOf(a, b, c, d), state, List(deleted("a", "a1"))),
      Right(
        List(
          delete("b", "b1"),
          delete("b", "b2"),
          delete("c", "c1"),
          delete("c", "c2"),
          delete("d", "d1")
        )
      )
    )

  test("cascade fan-out: 25 children all derived in a single batch"):
    val parentDef = entityDef("parent")
    val childDef = entityDef("child", "parentId" -> refField("parent", OnDeleteRule.Cascade))
    val children = (1 to 25).map { i =>
      ("child", s"c$i", Map("parentId" -> Json.fromString("p1")))
    }
    val state = stateOf((Seq(("parent", "p1", Map.empty[String, Json])) ++ children)*)
    val writes = derive(defsOf(parentDef, childDef), state, List(deleted("parent", "p1")))
      .getOrElse(fail("expected the cascade to succeed"))
    assertEquals(writes.size, 25)
    assertEquals(writes.toSet, (1 to 25).map(i => delete("child", s"c$i")).toSet)

  // Restrict

  test("restrict (default for required): blocks the delete with the referrers it found"):
    val userDef = entityDef("user")
    val projDef = entityDef("project", "ownerId" -> refField("user", OnDeleteRule.Restrict))
    val state = stateOf(
      ("user", "u1", Map.empty),
      ("project", "p1", Map("ownerId" -> Json.fromString("u1")))
    )
    assertEquals(
      derive(defsOf(userDef, projDef), state, List(deleted("user", "u1"))),
      Left(restrictHit("user", "u1", "project", "ownerId", "p1"))
    )

  test("restrict: lists every referrer it counted"):
    val userDef = entityDef("user")
    val projDef = entityDef("project", "ownerId" -> refField("user", OnDeleteRule.Restrict))
    val state = stateOf(
      ("user", "u1", Map.empty),
      ("project", "p1", Map("ownerId" -> Json.fromString("u1"))),
      ("project", "p2", Map("ownerId" -> Json.fromString("u1")))
    )
    assertEquals(
      derive(defsOf(userDef, projDef), state, List(deleted("user", "u1"))),
      Left(restrictHit("user", "u1", "project", "ownerId", "p1", "p2"))
    )

  test("restrict: explicit policy on optional ref also blocks (overrides Nullify default)"):
    val u = entityDef("user")
    val p = entityDef(
      "project",
      "ownerId" -> refField("user", OnDeleteRule.Restrict, required = false)
    )
    val state = stateOf(
      ("user", "u1", Map.empty),
      ("project", "p1", Map("ownerId" -> Json.fromString("u1")))
    )
    assertEquals(
      derive(defsOf(u, p), state, List(deleted("user", "u1"))),
      Left(restrictHit("user", "u1", "project", "ownerId", "p1"))
    )

  test("restrict: no referrers → no derived writes"):
    val u = entityDef("user")
    val p = entityDef("project", "ownerId" -> refField("user", OnDeleteRule.Restrict))
    val state = stateOf(("user", "u1", Map.empty))
    assertEquals(derive(defsOf(u, p), state, List(deleted("user", "u1"))), Right(Nil))

  // Nullify

  test("nullify: each referrer gets a nullify of the referring field"):
    val u = entityDef("user")
    val t = entityDef(
      "task",
      "assigneeId" -> refField("user", OnDeleteRule.Nullify, required = false)
    )
    val state = stateOf(
      ("user", "u1", Map.empty),
      ("task", "t1", Map("assigneeId" -> Json.fromString("u1"))),
      ("task", "t2", Map("assigneeId" -> Json.fromString("u1"))),
      ("task", "tX", Map("assigneeId" -> Json.fromString("other")))
    )
    assertEquals(
      derive(defsOf(u, t), state, List(deleted("user", "u1"))),
      Right(List(nullify("task", "t1", "assigneeId"), nullify("task", "t2", "assigneeId")))
    )

  // Mixed policies, cycles, in-batch retargeting

  test("cycle: A↔B both cascade; a delete already in the batch is not derived again"):
    val a = entityDef("a", "bId" -> refField("b", OnDeleteRule.Cascade, required = false))
    val b = entityDef("b", "aId" -> refField("a", OnDeleteRule.Cascade, required = false))
    val state = stateOf(
      ("a", "a1", Map("bId" -> Json.fromString("b1"))),
      ("b", "b1", Map("aId" -> Json.fromString("a1")))
    )
    assertEquals(
      derive(defsOf(a, b), state, List(deleted("a", "a1"))),
      Right(List(delete("b", "b1")))
    )

  test("in-batch retargeting: FieldUpdated re-pointing referrer escapes cascade"):
    val parent = entityDef("parent")
    val child = entityDef("child", "parentId" -> refField("parent", OnDeleteRule.Cascade))
    val state = stateOf(
      ("parent", "p1", Map.empty),
      ("parent", "p2", Map.empty),
      ("child", "c1", Map("parentId" -> Json.fromString("p1"))),
      ("child", "c2", Map("parentId" -> Json.fromString("p1")))
    )
    val events = List(
      updated("child", "c1", Map("parentId" -> Json.fromString("p2"))),
      deleted("parent", "p1")
    )
    assertEquals(
      derive(defsOf(parent, child), state, events),
      Right(List(delete("child", "c2")))
    )

  test("delete already in batch: cascaded delete pointing back at original is not duplicated"):
    val a = entityDef("a")
    val b = entityDef("b", "aId" -> refField("a", OnDeleteRule.Cascade))
    val state = stateOf(
      ("a", "a1", Map.empty),
      ("b", "b1", Map("aId" -> Json.fromString("a1")))
    )
    val events = List(deleted("a", "a1"), deleted("b", "b1"))
    assertEquals(derive(defsOf(a, b), state, events), Right(Nil))

  test("multi-policy mix: parent cascades to child; child has optional ref to peer (nullify)"):
    val parent = entityDef("parent")
    val peer = entityDef("peer")
    val child = entityDef(
      "child",
      "parentId" -> refField("parent", OnDeleteRule.Cascade),
      "peerId" -> refField("peer", OnDeleteRule.Nullify, required = false)
    )
    val state = stateOf(
      ("parent", "p1", Map.empty),
      ("peer", "k1", Map.empty),
      (
        "child",
        "c1",
        Map(
          "parentId" -> Json.fromString("p1"),
          "peerId" -> Json.fromString("k1")
        )
      )
    )
    val events = List(deleted("peer", "k1"), deleted("parent", "p1"))
    assertEquals(
      derive(defsOf(parent, peer, child), state, events),
      Right(List(nullify("child", "c1", "peerId"), delete("child", "c1")))
    )

  test("cross-root: cascade works across logical groupings (no boot block)"):
    val billingOrder = entityDef("billing_order")
    val shippingLabel = entityDef(
      "shipping_label",
      "orderId" -> refField("billing_order", OnDeleteRule.Cascade)
    )
    val state = stateOf(
      ("billing_order", "o1", Map.empty),
      ("shipping_label", "s1", Map("orderId" -> Json.fromString("o1")))
    )
    assertEquals(
      derive(defsOf(billingOrder, shippingLabel), state, List(deleted("billing_order", "o1"))),
      Right(List(delete("shipping_label", "s1")))
    )

  test("restrict in same batch as a successful cascade fails the whole batch"):
    val parentA = entityDef("parentA")
    val parentB = entityDef("parentB")
    val childA = entityDef("childA", "aId" -> refField("parentA", OnDeleteRule.Cascade))
    val childB = entityDef("childB", "bId" -> refField("parentB", OnDeleteRule.Restrict))
    val state = stateOf(
      ("parentA", "a1", Map.empty),
      ("parentB", "b1", Map.empty),
      ("childA", "ca1", Map("aId" -> Json.fromString("a1"))),
      ("childB", "cb1", Map("bId" -> Json.fromString("b1")))
    )
    val events = List(deleted("parentA", "a1"), deleted("parentB", "b1"))
    assertEquals(
      derive(defsOf(parentA, parentB, childA, childB), state, events),
      Left(restrictHit("parentB", "b1", "childB", "bId", "cb1"))
    )

  test("expand: the original events, then each derived write stamped in order"):
    val cartDef = entityDef("cart")
    val itemDef = entityDef("item", "cartId" -> refField("cart", OnDeleteRule.Cascade))
    val defs = defsOf(cartDef, itemDef)
    val state = stateOf(
      ("cart", "c1", Map.empty),
      ("item", "i1", Map("cartId" -> Json.fromString("c1"))),
      ("item", "i2", Map("cartId" -> Json.fromString("c1")))
    )
    val original = deleted("cart", "c1")
    val expansion = Cascade.expand(defs, Cascade.buildIndex(defs), state, List(original)) {
      (write, index) => write.toEvent(env(s"stamp-$index"), Version(2))
    }
    assertEquals(
      expansion,
      Right(
        List(
          original,
          Event.EntityDeleted(env("stamp-0"), EntityName("item"), Ref("i1"), Version(2)),
          Event.EntityDeleted(env("stamp-1"), EntityName("item"), Ref("i2"), Version(2))
        )
      )
    )

  test("expand: a Restrict hit returns the hit without stamping anything"):
    val userDef = entityDef("user")
    val projDef = entityDef("project", "ownerId" -> refField("user", OnDeleteRule.Restrict))
    val defs = defsOf(userDef, projDef)
    val state = stateOf(
      ("user", "u1", Map.empty),
      ("project", "p1", Map("ownerId" -> Json.fromString("u1")))
    )
    val expansion =
      Cascade.expand(defs, Cascade.buildIndex(defs), state, List(deleted("user", "u1"))) {
        (write, _) => fail(s"stamp must not run on a Restrict hit, got $write")
      }
    assertEquals(expansion, Left(restrictHit("user", "u1", "project", "ownerId", "p1")))

  test("DerivedWrite.draft: a delete becomes EntityDeleted, a nullify a null FieldUpdated"):
    assertEquals(
      delete("item", "i1").draft,
      EventDraft.EntityDeleted(EntityName("item"), Ref("i1"))
    )
    assertEquals(
      nullify("task", "t1", "assigneeId").draft,
      EventDraft.FieldUpdated(EntityName("task"), Ref("t1"), Map("assigneeId" -> Json.Null))
    )

  test("DerivedWrite.toEvent: carries the given envelope and version"):
    val envelope = env("e-1")
    assertEquals(
      delete("item", "i1").toEvent(envelope, Version(3)),
      Event.EntityDeleted(envelope, EntityName("item"), Ref("i1"), Version(3))
    )
    assertEquals(
      nullify("task", "t1", "assigneeId").toEvent(envelope, Version(3)),
      Event.FieldUpdated(
        envelope,
        EntityName("task"),
        Ref("t1"),
        Map("assigneeId" -> Json.Null),
        Version(3),
        None
      )
    )

  test("RestrictHit.toOperationError: a REFS_EXIST refusal naming the single referrer"):
    val err = restrictHit("user", "u1", "project", "ownerId", "p1").toOperationError
    assertEquals(OperationError.code(err), "REFS_EXIST")
    assertEquals(
      OperationError.detail(err),
      Some("project.ownerId refs user/u1 from: [p1]")
    )
    err match
      case OperationError.Reference(entity, ref, _, _, _) =>
        assertEquals((entity, ref), (EntityName("user"), Ref("u1")))
      case other => fail(s"expected a Reference error, got $other")
    FrameworkCatalog.assertRenders(
      OperationError.message(err),
      "Cannot delete user u1: 1 project still references it through ownerId",
      "Não é possível excluir user u1: 1 project ainda aponta para ele(a) por ownerId"
    )

  test("RestrictHit.toOperationError: the message agrees with the referrer count"):
    val err = restrictHit("user", "u1", "project", "ownerId", "p1", "p2").toOperationError
    FrameworkCatalog.assertRenders(
      OperationError.message(err),
      "Cannot delete user u1: 2 project still reference it through ownerId",
      "Não é possível excluir user u1: 2 project ainda apontam para ele(a) por ownerId"
    )

  test("RestrictHit.toOperationError: the detail lists five referrers and counts the rest"):
    val others = (2 to 8).map(i => s"p$i")
    val err = restrictHit("user", "u1", "project", "ownerId", "p1", others*).toOperationError
    assertEquals(
      OperationError.detail(err),
      Some("project.ownerId refs user/u1 from: [p1, p2, p3, p4, p5] (+3 more)")
    )
