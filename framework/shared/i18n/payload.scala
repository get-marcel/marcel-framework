package marcel.i18n

import marcel.codec.MarcelCodec
import marcel.sync.ContentRevision

private[marcel] final case class I18nPayload(locale: Locale, catalog: Catalog) derives MarcelCodec

private[marcel] final case class I18nBootstrap(locale: Locale, revision: ContentRevision)

private[marcel] object I18nBootstrap:
  val LocaleMetaName = "marcel-i18n-locale"
  val RevisionMetaName = "marcel-i18n-revision"

/** A payload the browser kept, with the revision its own response named. */
private[marcel] final case class StoredI18nPayload(revision: ContentRevision, payload: I18nPayload)
    derives MarcelCodec
