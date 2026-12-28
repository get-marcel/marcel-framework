package marcel.i18n

import marcel.platform.PageHost
import marcel.sync.ContentRevision
import org.scalajs.dom.window

private[marcel] object BrowserI18nBootstrap:
  def read: Option[I18nBootstrap] =
    if !PageHost.hasDocument then None
    else
      def meta(name: String): Option[String] =
        Option(window.document.querySelector(s"meta[name='$name']"))
          .flatMap(element => Option(element.getAttribute("content")))
      for
        locale <- meta(I18nBootstrap.LocaleMetaName).flatMap(Locale.fromTag)
        revision <- meta(I18nBootstrap.RevisionMetaName).flatMap(ContentRevision.parse)
      yield I18nBootstrap(locale, revision)
