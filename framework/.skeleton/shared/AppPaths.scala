package app

/** The address of every page, shared by the route table (js/AppRoutes.scala) and the public pages
  * (shared/AppPublicPages.scala). Write each one as a `transparent inline def`: the compiler reads
  * the address through it to check the route table.
  */
object AppPaths:
  transparent inline def home = "/"
  // TODO: import marcel.routes.* and add addresses, e.g.:
  // transparent inline def itemDetail = "/items" / arg[RefTo[Item]]
