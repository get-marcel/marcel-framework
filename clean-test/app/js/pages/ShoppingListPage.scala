//> using target.platform scala-js

package app

import marcel.core.*
import marcel.entity.*
import marcel.i18n.{t, tn}
import marcel.page.*
import marcel.ui.*
import tyrian.*
import tyrian.Html.*

// marcel-contract:start ShoppingListPage
// Generated from .studio/app-contract.json; local edits will be replaced.
// Use case: See my shopping list
// Intent: The person's own items, to add, check off and remove.
// Shows: Shopping item
// Triggers: Add an item, Mark an item as bought or not, Remove an item
// marcel-contract:end
object ShoppingListPage:

  case class Model(
      newItem: CommandFormHandle[Schema, AuthContext, AddShoppingItemCommand] =
        AddShoppingItemCommand.form.clearOnConfirm,
      mark: ActionHandle[Schema, AuthContext, MarkShoppingItemCommand] =
        MarkShoppingItemCommand.action,
      remove: ActionHandle[Schema, AuthContext, RemoveShoppingItemCommand] =
        RemoveShoppingItemCommand.action
  )
  val init: Model = Model()

  enum Msg:
    case NameEdited(observation: Input.Observation)
    case ItemSubmitted
    case ItemMarked(itemId: RefTo[ShoppingItem], isBought: Boolean)
    case ItemRemoved(itemId: RefTo[ShoppingItem])

  def update(
      model: Model,
      db: Db,
      user: User,
      authContext: AuthContext,
      msg: Msg
  ): (Model, PageEffect[Msg, Schema, AuthContext]) = msg match
    case Msg.NameEdited(observation) =>
      (model.copy(newItem = model.newItem.setInput(_.name, observation)), PageEffect.None)
    case Msg.ItemSubmitted =>
      val (form, effect) = model.newItem.submit(Some(user), db, authContext)
      (model.copy(newItem = form), effect)
    case Msg.ItemMarked(itemId, isBought) =>
      val (handle, effect) =
        model.mark.run(MarkShoppingItemCommand(itemId, isBought), Some(user), db, authContext)
      (model.copy(mark = handle), effect)
    case Msg.ItemRemoved(itemId) =>
      val (handle, effect) =
        model.remove.run(RemoveShoppingItemCommand(itemId), Some(user), db, authContext)
      (model.copy(remove = handle), effect)

  def view(model: Model, db: Db): Html[Msg] =
    val items = db.shoppingItems.all
    div(_class := "max-w-xl mx-auto px-6 py-16 space-y-6")(
      h1(_class := "text-display")(text(t(Copy.myShoppingList))),
      Html.form(_class := "flex gap-2", onSubmit(Msg.ItemSubmitted))(
        FormUi.input(
          model.newItem,
          _.name,
          placeholder = t(Copy.whatDoYouNeedToBuy),
          onInput = Msg.NameEdited(_)
        ),
        FormUi.submitButton(model.newItem, idle = t(Copy.addItem), busy = t(Copy.addingItem))
      ),
      FormUi.fieldErrors(model.newItem, _.name),
      FormUi.formErrors(model.newItem),
      p(_class := "text-body text-muted-foreground")(
        text(tn(items.count(!_.isBought), Copy.itemsLeftToBuy))
      ),
      ul(_class := "space-y-2")(items.map(itemRow)*)
    )

  private def itemRow(item: ShoppingItem): Html[Msg] =
    li(_class := "flex items-center justify-between")(
      label(_class := "flex items-center gap-2")(
        Checkbox(
          checked = item.isBought,
          onClick = Some(Msg.ItemMarked(item.id, !item.isBought))
        ),
        span(_class := (if item.isBought then "line-through" else ""))(text(item.name.value))
      ),
      Button(variant = ButtonVariant.Ghost, onClick = Some(Msg.ItemRemoved(item.id)))(
        text(t(Copy.removeItem))
      )
    )
