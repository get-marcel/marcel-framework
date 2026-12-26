package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.core.*
import marcel.evolution.*
import marcel.write.*
import munit.FunSuite

class ProjectionFoldSpec extends FunSuite:

  private def env(id: String): EventEnvelope =
    EventEnvelope(id = EventId(id), t = Instant.EPOCH, txn = TxnId(s"txn-$id"), causation = None)

  private def created(entity: String, ref: String, name: String): Event =
    Event.EntityCreated(
      env(ref),
      EntityName(entity),
      Ref(ref),
      Map("name" -> Json.fromString(name)),
      Version(1)
    )

  private def updated(entity: String, ref: String, name: String): Event =
    Event.FieldUpdated(
      env(ref + "-u"),
      EntityName(entity),
      Ref(ref),
      Map("name" -> Json.fromString(name)),
      Version(1),
      None
    )

  private val sampleEvents: List[Event] =
    List(
      created("widget", "1", "alpha"),
      created("widget", "2", "beta"),
      updated("widget", "1", "alpha2"),
      created("gadget", "3", "gamma")
    )

  private val noDefs: Map[EntityName, EntityDef[?]] = Map.empty
  private val noMig: MigrationRegistry = MigrationRegistry.empty

  test("projectFrom(Map.empty, evs) == projectAll(evs)") {
    val viaFrom = Projection.projectFrom(Map.empty, sampleEvents, noDefs, noMig)
    val viaAll = Projection.projectAll(sampleEvents, noDefs, noMig)
    assertEquals(viaFrom, viaAll)
  }

  test("projectFrom(projectAll(prefix), tail) == projectAll(prefix ++ tail)") {
    for split <- List(0, 1, 2, 3, 4) do
      val (prefix, tail) = sampleEvents.splitAt(split)
      val base = Projection.projectAll(prefix, noDefs, noMig)
      val incremental = Projection.projectFrom(base, tail, noDefs, noMig)
      val full = Projection.projectAll(prefix ++ tail, noDefs, noMig)
      assertEquals(incremental, full, s"mismatch at split=$split")
  }
