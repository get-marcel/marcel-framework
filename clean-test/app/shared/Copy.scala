package app

import marcel.i18n.*

/** The app's English source-copy manifest.
  *
  * Keep every user-facing sentence here; `t`, `tn`, `Message`, and `OperationError` accept these
  * definitions instead of raw English. Do not write Portuguese in source: `marcel i18n translate`
  * maintains the translation catalog from this manifest.
  *
  * `definitions` must remain the final field. Its macro requires every definition exactly once and
  * an `EnumCopy` for every stored enum.
  */
object Copy:
  val shoppingListTagline = copy("Your shopping list, on every device.")
  val openMyList = copy("Open my list")
  val createMyAccount = copy("Create my account")
  val signIn = copy("Sign in")
  val myShoppingList = copy("My shopping list")
  val whatDoYouNeedToBuy = copy("What do you need to buy?")
  val addItem = copy("Add item")
  val addingItem = copy("Adding item…")
  val removeItem = copy("Remove item")
  val itemsLeftToBuy = plural(one = "{n} item left to buy", other = "{n} items left to buy")

  val definitions = CopyCatalog.complete[Schema](
    shoppingListTagline,
    openMyList,
    createMyAccount,
    signIn,
    myShoppingList,
    whatDoYouNeedToBuy,
    addItem,
    addingItem,
    removeItem,
    itemsLeftToBuy
  )
