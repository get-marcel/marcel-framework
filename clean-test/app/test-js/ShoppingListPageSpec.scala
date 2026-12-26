//> using target.platform scala-js

package app

import marcel.core.*
import marcel.entity.*
import marcel.page.*
import marcel.policy.*
import marcel.testkit.*
import marcel.ui.Input
import marcel.values.*
import munit.FunSuite

import java.time.Instant

class ShoppingListPageSpec extends FunSuite:

  private val empty: Db = TestDb.of[Schema]()
  private val ana: User = User(
    id = RefTo("ana"),
    createdAt = Instant.EPOCH,
    updatedAt = Instant.EPOCH,
    email = Email.unsafe("ana@example.com"),
    isActive = true,
    scopes = PermissionScopes.empty
  )
  private val authContext: AuthContext = AppAccess.buildAuthContext(Some(ana))(using empty)

  test("submitting an empty name shows an error and sends nothing"):
    val (model, effect) =
      ShoppingListPage.update(
        ShoppingListPage.init,
        empty,
        ana,
        authContext,
        ShoppingListPage.Msg.ItemSubmitted
      )
    assertEquals(effect, PageEffect.None)
    assert(model.newItem.errorsOf(_.name).nonEmpty)

  test("submitting a name sends one command and locks the form"):
    val (edited, _) =
      ShoppingListPage.update(
        ShoppingListPage.init,
        empty,
        ana,
        authContext,
        ShoppingListPage.Msg.NameEdited(Input.Observation("Coffee"))
      )
    val (model, effect) =
      ShoppingListPage.update(
        edited,
        empty,
        ana,
        authContext,
        ShoppingListPage.Msg.ItemSubmitted
      )
    effect match
      case cmd: PageEffect.Command[?, ?, ?] =>
        assertEquals(cmd.spec.name, CommandName("AddShoppingItemCommand"))
        assert(model.newItem.submitting)
      case other => fail(s"expected PageEffect.Command, got $other")
