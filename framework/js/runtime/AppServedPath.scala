package marcel.runtime

import marcel.entity.*
import marcel.native.StoredFileRoute
import marcel.routes.*

private[marcel] opaque type AppServedPath = String

private[marcel] object AppServedPath:
  def of(page: NativePage): AppServedPath = page.path
  def ofFile(file: StoredFileRef): AppServedPath = StoredFileRoute.relativeUrl(file)
  def of(url: StaticUrl): AppServedPath = url.href
  def of(url: InternalUrl): AppServedPath = Routes.splitPath(url.destination.path).mkString("/")

  extension (path: AppServedPath) def relativeUrl: String = path
