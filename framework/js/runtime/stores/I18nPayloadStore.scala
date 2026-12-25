package marcel.runtime.stores

import io.circe.parser.decode
import io.circe.syntax.*
import marcel.i18n.{Catalog, I18nBootstrap, I18nPayload, StoredI18nPayload}
import org.scalajs.dom.window

import scala.util.control.NonFatal

/** A valid catalog the browser kept for the locale the served page declares. */
private[marcel] enum StoredCatalog:
  /** Stored under the revision the page declares. */
  case Current(payload: I18nPayload)

  /** Stored under another revision. */
  case Older(payload: I18nPayload)

  /** Stored by framework 52.0.0, which recorded no revision. */
  case Unrevisioned(payload: I18nPayload)

  def payload: I18nPayload

// Keyed by base path: every app of a fleet shares one origin.
private[marcel] object I18nPayloadStore:

  def load(basePath: String, declared: I18nBootstrap): Option[StoredCatalog] =
    read(basePath)
      .flatMap(body =>
        decode[StoredI18nPayload](body)
          .map(stored =>
            if stored.revision == declared.revision then StoredCatalog.Current(stored.payload)
            else StoredCatalog.Older(stored.payload)
          )
          .orElse(decode[I18nPayload](body).map(StoredCatalog.Unrevisioned(_)))
          .toOption
      )
      .filter(stored => stored.payload.locale == declared.locale && isUsable(stored.payload))

  def save(basePath: String, stored: StoredI18nPayload): Unit =
    try window.localStorage.setItem(key(basePath), stored.asJson.noSpaces)
    catch case NonFatal(_) => ()

  private def read(basePath: String): Option[String] =
    try Option(window.localStorage.getItem(key(basePath)))
    catch case NonFatal(_) => None

  private def isUsable(payload: I18nPayload): Boolean =
    payload.locale == payload.catalog.locale &&
      Catalog.validate(payload.catalog).forall(_.isPending)

  private def key(basePath: String): String = s"marcel-i18n:$basePath"
