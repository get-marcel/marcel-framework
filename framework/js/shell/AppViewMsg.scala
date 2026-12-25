package marcel.shell

/** Typed messages emitted by the app-level view wrapper.
  *
  * Page messages retain the current page's navigation epoch when the shell lifts them; app messages
  * belong to the browser runtime and survive navigation.
  */
enum AppViewMsg[+PageMsg, +AppMsg]:
  case Page(msg: PageMsg)
  case App(msg: AppMsg)
