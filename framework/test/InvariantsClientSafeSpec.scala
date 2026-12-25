package marcel.test

import java.time.Instant

import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.read.*
import marcel.rules.*
import munit.FunSuite

/** Declaration-time algebra of invariants: the re-check triggers `dependsOn*` / `dependsOnAll`
  * attach, and the `clientSafe` projection that strips whatever the optimistic client cannot
  * soundly evaluate against a partially-synced working set.
  *
  * `InvariantsSpec` covers evaluation (`Invariants.validate`); this spec covers the shape of the
  * declarations that evaluation reads, because a dropped-too-eagerly (or kept-too-eagerly)
  * invariant is invisible there.
  */
class InvariantsClientSafeSpec extends FunSuite:

  case class Table(
      id: RefTo[Table],
      createdAt: Instant,
      updatedAt: Instant,
      capacity: Int
  ) extends Entity[Table] derives MarcelCodec, MarcelEntity

  case class Settings(
      id: RefTo[Settings],
      createdAt: Instant,
      updatedAt: Instant,
      maxSeatsPerTable: Int
  ) extends Entity[Settings] derives MarcelCodec, MarcelEntity

  case class Comment(
      id: RefTo[Comment],
      createdAt: Instant,
      updatedAt: Instant,
      body: String
  ) extends Entity[Comment] derives MarcelCodec, MarcelEntity

  case class Guest(
      id: RefTo[Guest],
      createdAt: Instant,
      updatedAt: Instant,
      tableId: Option[RefTo[Table]],
      commentId: Option[RefTo[Comment]],
      rsvp: String
  ) extends Entity[Guest] derives MarcelCodec, MarcelEntity:
    def table(using db: TypedDb[Any]): Option[Table] = tableId.flatMap(_.resolve)
    def comment(using db: TypedDb[Any]): Option[Comment] = commentId.flatMap(_.resolve)

  private val tableDef: EntityDef[Table] = MarcelEntity.of[Table]
  private val guestDef: EntityDef[Guest] = MarcelEntity.of[Guest]
  private val settingsDef: EntityDef[Settings] = MarcelEntity.of[Settings]
  private val commentDef: EntityDef[Comment] = MarcelEntity.of[Comment]

  /** Every entity fully synced to the client. */
  private val allBoundedDefs: Map[EntityName, EntityDef[?]] =
    List(tableDef, guestDef, settingsDef, commentDef).map(ed => ed.name -> ed).toMap

  /** Same schema, but `comment` is `@unbounded` — the client only ever holds slices of it. */
  private val commentPartialDefs: Map[EntityName, EntityDef[?]] =
    allBoundedDefs.updated(
      commentDef.name,
      EntityDef[Comment](commentDef.name, Map.empty, unbounded = true)
    )

  private def guestsPerTable: InvariantEntry[Guest] =
    Invariant.count[Guest](_.tableId).atMost((table, _) => table.capacity.toLong)

  private def confirmedGuests: InvariantEntry[Guest] =
    Invariant
      .count[Guest](_.tableId)
      .where(_.rsvp == "Confirmed")
      .atMost((table, _) => table.capacity.toLong)

  private def capacityIsPositive: InvariantEntry[Table] =
    Invariant.row[Table](app.Copy.tableNeedsGuest)((table, _) => table.capacity > 0)

  private def soleInvariant(entry: InvariantEntry[?]): CompiledInvariant[?] =
    entry.invariants match
      case one :: Nil => one
      case other => fail(s"expected exactly one compiled invariant, got ${other.size}")

  // dependsOnOptional

  test("dependsOnOptional declares a row dependency on the referenced entity"):
    val entry = guestsPerTable.dependsOnOptional(_.commentId)
    assertEquals(soleInvariant(entry).rowDeps.map(_.target), List(commentDef.name))

  test("dependsOnOptional leaves the global-recheck and parent triggers alone"):
    val entry = guestsPerTable.dependsOnOptional(_.commentId)
    assertEquals(soleInvariant(entry).recheckAllOn, Set.empty[EntityName])
    assertEquals(soleInvariant(entry).parentTrigger, Some(tableDef.name))

  test("two dependsOnOptional declarations accumulate as two dependencies"):
    val entry = guestsPerTable
      .dependsOnOptional(_.commentId)
      .dependsOnOptional(_.tableId)
    assertEquals(
      soleInvariant(entry).rowDeps.map(_.target),
      List(commentDef.name, tableDef.name)
    )

  test("dependsOnOptional reaches every compiled invariant the entry carries"):
    val entry = guestsPerTable.dependsOnOptional(_.commentId)
    assert(entry.invariants.nonEmpty)
    assert(entry.invariants.forall(_.rowDeps.map(_.target) == List(commentDef.name)))

  // dependsOnAll

  test("dependsOnAll registers a global recheck on the named entity"):
    val entry = guestsPerTable.dependsOnAll[Settings]
    assertEquals(soleInvariant(entry).recheckAllOn, Set(settingsDef.name))

  test("dependsOnAll does not add a row dependency"):
    val entry = guestsPerTable.dependsOnAll[Settings]
    assertEquals(soleInvariant(entry).rowDeps, Nil)

  test("dependsOnAll is idempotent for the same entity, since recheckAllOn is a set"):
    val entry = guestsPerTable.dependsOnAll[Settings].dependsOnAll[Settings]
    assertEquals(soleInvariant(entry).recheckAllOn, Set(settingsDef.name))

  test("dependsOnAll accumulates distinct entities"):
    val entry = guestsPerTable.dependsOnAll[Settings].dependsOnAll[Comment]
    assertEquals(soleInvariant(entry).recheckAllOn, Set(settingsDef.name, commentDef.name))

  test("dependsOnAll composes with dependsOnOptional without erasing it"):
    val entry = guestsPerTable.dependsOnOptional(_.commentId).dependsOnAll[Settings]
    assertEquals(soleInvariant(entry).rowDeps.map(_.target), List(commentDef.name))
    assertEquals(soleInvariant(entry).recheckAllOn, Set(settingsDef.name))

  // InvariantSet.clientSafe

  test("a schema with no unbounded entity returns the set unchanged, by identity"):
    val set = Invariants.unsafe(guestsPerTable.dependsOnAll[Settings])
    assert(InvariantSet.clientSafe(set, allBoundedDefs) eq set)

  test("an invariant with no partial dependency survives the projection"):
    val set = Invariants.unsafe(guestsPerTable)
    val projected = InvariantSet.clientSafe(set, commentPartialDefs)
    assertEquals(projected.entries.flatMap(_.invariants).size, 1)

  test("an invariant with a row dependency on a partial entity is dropped"):
    val set = Invariants.unsafe(guestsPerTable.dependsOnOptional(_.commentId))
    val projected = InvariantSet.clientSafe(set, commentPartialDefs)
    assertEquals(projected.entries.flatMap(_.invariants), Nil)

  test("a row dependency on a fully-synced entity does NOT cause a drop"):
    val set = Invariants.unsafe(guestsPerTable.dependsOnOptional(_.tableId))
    val projected = InvariantSet.clientSafe(set, commentPartialDefs)
    assertEquals(projected.entries.flatMap(_.invariants).size, 1)

  test("an invariant with a global recheck on a partial entity is dropped"):
    val set = Invariants.unsafe(guestsPerTable.dependsOnAll[Comment])
    val projected = InvariantSet.clientSafe(set, commentPartialDefs)
    assertEquals(projected.entries.flatMap(_.invariants), Nil)

  test("a global recheck on a fully-synced entity does NOT cause a drop"):
    val set = Invariants.unsafe(guestsPerTable.dependsOnAll[Settings])
    val projected = InvariantSet.clientSafe(set, commentPartialDefs)
    assertEquals(projected.entries.flatMap(_.invariants).size, 1)

  test("an invariant whose parent trigger is a partial entity is dropped"):
    // `count[Guest](_.tableId)` re-checks the group whenever the parent TABLE row changes; if the
    // client only holds slices of tables, that trigger can never fire reliably.
    val tablePartialDefs = allBoundedDefs.updated(
      tableDef.name,
      EntityDef[Table](tableDef.name, Map.empty, unbounded = true)
    )
    val set = Invariants.unsafe(guestsPerTable)
    val projected = InvariantSet.clientSafe(set, tablePartialDefs)
    assertEquals(projected.entries.flatMap(_.invariants), Nil)

  test("an entry whose OWN entity is partial is removed from the set entirely"):
    val guestPartialDefs = allBoundedDefs.updated(
      guestDef.name,
      EntityDef[Guest](guestDef.name, Map.empty, unbounded = true)
    )
    val set = Invariants.unsafe(guestsPerTable)
    assertEquals(InvariantSet.clientSafe(set, guestPartialDefs).entries, Nil)

  test("an entry emptied by the projection is kept as an empty entry, not deleted"):
    // The distinction matters: an emptied entry keeps the set's exhaustiveness shape, while a
    // removed entry means "this entity is not evaluable here at all".
    val set = Invariants.unsafe(guestsPerTable.dependsOnAll[Comment])
    val projected = InvariantSet.clientSafe(set, commentPartialDefs)
    assertEquals(projected.entries.size, 1)
    assertEquals(projected.entries.head.entity.name, guestDef.name)
    assertEquals(projected.entries.head.invariants, Nil)
    assertEquals(projected.isEmpty, true)

  test("the projection drops only the offending invariants, keeping their siblings"):
    val set = Invariants.unsafe(guestsPerTable, capacityIsPositive.dependsOnAll[Comment])
    val projected = InvariantSet.clientSafe(set, commentPartialDefs)
    assertEquals(projected.entries.size, 2)
    assertEquals(projected.entries.map(_.entity.name), List(guestDef.name, tableDef.name))
    assertEquals(projected.entries.map(_.invariants.size), List(1, 0))

  test("clientSafe never adds an invariant the full set did not declare"):
    val set = Invariants.unsafe(guestsPerTable, capacityIsPositive.dependsOnAll[Comment])
    val projected = InvariantSet.clientSafe(set, commentPartialDefs)
    assert(projected.entries.flatMap(_.invariants).size <= set.entries.flatMap(_.invariants).size)

  test("two entries on the SAME entity degrade instead of crashing when one is emptied"):
    // InvariantSet refuses an entity with several entries, one of them empty.
    val set = Invariants.unsafe(guestsPerTable, confirmedGuests.dependsOnAll[Comment])
    val projected = InvariantSet.clientSafe(set, commentPartialDefs)
    assertEquals(projected.entries.map(_.entity.name), List(guestDef.name))
    assertEquals(projected.entries.flatMap(_.invariants).size, 1)

  test("an entity whose every entry is emptied drops out rather than keeping empty siblings"):
    val set = Invariants.unsafe(
      guestsPerTable.dependsOnAll[Comment],
      confirmedGuests.dependsOnAll[Comment]
    )
    assertEquals(InvariantSet.clientSafe(set, commentPartialDefs).entries, Nil)

  test("the empty set projects to an empty set"):
    assertEquals(InvariantSet.clientSafe(InvariantSet.empty, commentPartialDefs).entries, Nil)
