package marcel.runtime

/** The app's directory path; per-app browser storage keys must include it. */
private[marcel] object AppBasePath:

  def fromBaseUri(baseUri: String): String = new org.scalajs.dom.URL(baseUri).pathname

  def pagePath(pathname: String, basePath: String): Option[String] =
    if pathname.startsWith(basePath) then Some(pathname.drop(basePath.length))
    else Option.when(pathname + "/" == basePath)("")

  def appServedUrl(path: AppServedPath, basePath: String): String = basePath + path.relativeUrl

  // A def, so the module loads in Node.js tests that have no document.
  def current: String = fromBaseUri(org.scalajs.dom.window.document.baseURI)
