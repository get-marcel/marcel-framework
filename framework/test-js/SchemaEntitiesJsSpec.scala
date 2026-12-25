package marcel.test

import java.time.Instant

import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.{EntityPolicyRegistry, EntityRecordPolicy}
import munit.FunSuite

class SchemaEntitiesJsSpec extends FunSuite:

  case class Item(
      id: RefTo[Item],
      createdAt: Instant,
      updatedAt: Instant,
      name: String
  ) extends Entity[Item] derives MarcelCodec, MarcelEntity

  case class Account(
      id: RefTo[Account],
      createdAt: Instant,
      updatedAt: Instant,
      email: String
  ) extends Entity[Account] derives MarcelCodec, MarcelEntity

  type Schema = (items: Item, accounts: Account)

  test("a registry that does not match the schema fails when the list is read, not built"):
    val registryNamingAGhost = EntityPolicyRegistry.of(
      EntityRecordPolicy.currentState(EntityName("item")),
      EntityRecordPolicy.currentState(EntityName("account")),
      EntityRecordPolicy.currentState(EntityName("ghost"))
    )
    val witness = SchemaEntities.derived[Schema](using registryNamingAGhost)
    val firstRead = intercept[IllegalArgumentException](witness.list)
    val laterRead = intercept[IllegalArgumentException](witness.list)
    assert(firstRead.getMessage.contains("record policies for unknown entities: ghost"))
    assertEquals(laterRead.getMessage, firstRead.getMessage)
