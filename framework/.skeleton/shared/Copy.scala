package app

import marcel.i18n.*

/** The app's English source-copy manifest.
  *
  * Keep every user-facing sentence here; `t`, `tn`, `Message`, and `OperationError` accept these
  * definitions instead of raw English. Do not write Portuguese in source: it goes in
  * `web/i18n/pt-BR.json`, whose entries `marcel i18n sync` creates from this manifest.
  *
  * `definitions` must remain the final field. Its macro requires every definition exactly once and
  * an `EnumCopy` for every stored enum.
  */
object Copy:
  val welcome = copy("Welcome!")
  val blankApp = copy("This is your blank app — nothing has been built yet.")
  val howToStart = copy(
    "To get started, tell the agent what you want the app to do. " +
      "The agent will ask whatever it needs and build it."
  )
  val examplesTitle = copy("A few examples to get started")
  val exampleBar = copy("\"I want to manage the orders for my bar\"")
  val exampleCleaning = copy("\"I need checklists for the cleaning crew\"")
  val exampleSignups = copy("\"I want to register sign-ups for an event\"")

  val definitions = CopyCatalog.complete[Schema](
    welcome,
    blankApp,
    howToStart,
    examplesTitle,
    exampleBar,
    exampleCleaning,
    exampleSignups
  )
