package marcel.runtime

import marcel.entity.*
import marcel.native.StoredFileRoute
import marcel.routes.*

private[marcel] opaque type AppServedPath = String

private[marcel] object AppServedPath:
  def of(page: NativePage): AppServedPath = page.path
  def ofFile(file: StoredFileRef): AppServedPath =
    StoredFileRoute.contentUrl(StoredFileRoute.Mount, StoredFileRef.keyOf(file))
  def of(url: InternalUrl): AppServedPath = Routes.splitPath(url.destination.path).mkString("/")

  extension (path: AppServedPath) def relativeUrl: String = path
