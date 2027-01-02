package marcel.test

import io.circe.syntax.*
import marcel.appaccess.AdmittedUserMemory
import marcel.core.{EntityInstance, Ref, RefTo}
import marcel.entity.User
import marcel.policy.PermissionScopes
import marcel.values.Email
import munit.FunSuite

import java.time.Instant
import java.util.concurrent.atomic.AtomicInteger

class AdmittedUserMemorySpec extends FunSuite:

  private def rows(name: String): Map[Ref, EntityInstance] =
    Map(Ref(name) -> Map("name" -> name.asJson))

  private def user(name: String): User =
    User(
      RefTo(name),
      Instant.EPOCH,
      Instant.EPOCH,
      Email.unsafe(s"$name@example.com"),
      true,
      PermissionScopes.empty
    )

  private val users = rows("users")
  private val memberships = rows("memberships")

  private final class Asked(maxUsers: Int):
    private val memory = AdmittedUserMemory(maxUsers)
    private val reads = AtomicInteger(0)

    /** The answer, and if it was read again. */
    def find(
        name: String,
        answer: Option[User],
        users: Map[Ref, EntityInstance] = users,
        memberships: Map[Ref, EntityInstance] = memberships
    ): (Option[User], Boolean) =
      val before = reads.get
      val found = memory.getOrRead(RefTo(name), users, memberships) {
        reads.incrementAndGet()
        answer
      }
      (found, reads.get > before)

  test("the same rows answer again without a read, for a person who may act and one who may not"):
    val asked = Asked(maxUsers = 10)
    assertEquals(asked.find("ana", Some(user("ana"))), (Some(user("ana")), true))
    assertEquals(asked.find("bia", None), (None, true))
    assertEquals(asked.find("ana", None), (Some(user("ana")), false))
    assertEquals(asked.find("bia", Some(user("bia"))), (None, false))

  test("another version of either entity forgets everyone, even when its rows are equal"):
    List[Asked => (Option[User], Boolean)](
      _.find("ana", None, users = rows("users")),
      _.find("ana", None, memberships = rows("memberships"))
    ).foreach { findInNewVersion =>
      val asked = Asked(maxUsers = 10)
      val _ = asked.find("ana", Some(user("ana")))
      assertEquals(findInNewVersion(asked), (None, true))
    }

  test("people beyond the limit are read every time, and the ones remembered stay"):
    val asked = Asked(maxUsers = 1)
    val _ = asked.find("ana", Some(user("ana")))
    assertEquals(asked.find("bia", Some(user("bia"))), (Some(user("bia")), true))
    assertEquals(asked.find("bia", None), (None, true))
    assertEquals(asked.find("ana", None), (Some(user("ana")), false))
