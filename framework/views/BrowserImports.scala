package marcel.views

import cats.effect.IO
import marcel.entity.StoredFileRef
import marcel.i18n.{ClientI18nMacro, Messages}
import marcel.native.StoredFileRoute

import scala.scalajs.js

/** What only the browser build of a library offers and app views use. Compiling the views for the
  * server adds these names to every file, as `-Yimports` does for `scala.Predef`.
  */
object BrowserImports:
  extension (effect: IO.type)
    def fromPromise[A](promise: IO[js.Promise[A]]): IO[A] =
      IO.fromFuture(promise.map(_.toFuture))

  extension (file: StoredFileRef)
    /** The app-relative URL that serves the file, such as an `img` `src`. */
    def url: String = StoredFileRoute.contentUrl(StoredFileRoute.Mount, StoredFileRef.keyOf(file))

  /** The catalog installed when the call runs. Same eager-field rule as `t`. */
  inline given installedMessages: Messages = ${ ClientI18nMacro.messagesImpl }
