package marcel.test

import marcel.core.{EntityDef, EntityName, FieldDef}
import marcel.entity.{MarcelEntity, User}
import marcel.runtime.Runtime
import munit.FunSuite

/** Covers `Runtime.mergedRuntimeEntities` / `Runtime.entityDefsByName` — the one place that decides
  * which definition a name resolves to. Replay verification, the HTTP routes' visibility defs and
  * the simulator's wire all read it, and they must not disagree.
  */
class RuntimeEntityMergeSpec extends FunSuite:

  private val userEntity: EntityName = MarcelEntity.of[User].name

  private def appDef(name: String): EntityDef[io.circe.Json] =
    EntityDef[io.circe.Json](
      name = EntityName(name),
      fields = Map("label" -> FieldDef.Str(required = true))
    )

  test("the framework's own entities are always present, app entities or not"):
    assertEquals(
      Runtime.mergedRuntimeEntities(Nil).map(_.name),
      Runtime.systemEntities.map(_.name)
    )

  test("app entities come after the system ones, in the order the app declared them"):
    assertEquals(
      Runtime.mergedRuntimeEntities(List(appDef("member"), appDef("invoice"))).map(_.name.value),
      Runtime.systemEntities.map(_.name.value) ++ List("member", "invoice")
    )

  test("an app entity that reuses a SYSTEM name never displaces the framework's definition"):
    val merged = Runtime.mergedRuntimeEntities(List(appDef(userEntity.value), appDef("member")))
    assertEquals(merged.count(_.name == userEntity), 1)
    assert(merged.exists(_ eq Runtime.systemEntities.find(_.name == userEntity).get))
    assertEquals(merged.map(_.name.value).filter(_ == "member"), List("member"))

  test("entityDefsByName keys the same merge, so a system name resolves to the system def"):
    val defs = Runtime.entityDefsByName(List(appDef(userEntity.value), appDef("member")))
    assertEquals(defs.get(userEntity), Runtime.systemEntities.find(_.name == userEntity))
    assertEquals(defs.get(EntityName("member")).map(_.name.value), Some("member"))
    assertEquals(defs.size, Runtime.systemEntities.size + 1)
