package marcel.runtime.stores

import marcel.sync.ContentRevision
import marcel.i18n.{Catalog, CatalogEntry, I18nBootstrap, I18nPayload, Locale, StoredI18nPayload}
import io.circe.syntax.*
import munit.FunSuite

import scala.scalajs.js

class I18nPayloadStoreSpec extends FunSuite:

  private val stored = StoredI18nPayload(
    ContentRevision.parse("a" * 64).get,
    I18nPayload(
      Locale.PtBr,
      Catalog(Locale.PtBr, Map("Save" -> CatalogEntry.Text("Salvar")), Map.empty)
    )
  )

  private val declared = I18nBootstrap(Locale.PtBr, stored.revision)
  private val legacyBody =
    """{"locale":"pt-BR","catalog":{"locale":"pt-BR","messages":{"Save":"Salvar"},"enums":{}}}"""

  private def withStorage[A](storage: js.Dynamic)(body: => A): A =
    val globalThis = js.Dynamic.global.globalThis
    val previous = globalThis.selectDynamic("window")
    globalThis.updateDynamic("window")(js.Dynamic.literal(localStorage = storage))
    try body
    finally globalThis.updateDynamic("window")(previous)

  private def memoryStorage(entries: js.Dictionary[String]): js.Dynamic =
    js.Dynamic.literal(
      getItem = ((key: String) => entries.get(key).orNull): js.Function1[String, String],
      setItem = ((key: String, value: String) => entries(key) = value): js.Function2[
        String,
        String,
        Unit
      ]
    )

  private val failingStorage: js.Dynamic =
    js.Dynamic.literal(
      getItem = ((_: String) => throw js.JavaScriptException("SecurityError")): js.Function1[
        String,
        String
      ],
      setItem = (
          (_: String, _: String) => throw js.JavaScriptException("QuotaExceededError")
      ): js.Function2[
        String,
        String,
        Unit
      ]
    )

  test("a saved payload loads back under the same app base path only"):
    val entries = js.Dictionary.empty[String]
    withStorage(memoryStorage(entries)):
      I18nPayloadStore.save("/apps/aaa/", stored)
      assertEquals(
        I18nPayloadStore.load("/apps/aaa/", declared),
        Some(StoredCatalog.Current(stored.payload))
      )
      assertEquals(I18nPayloadStore.load("/apps/bbb/", declared), None)
    assertEquals(entries.keys.toList, List("marcel-i18n:/apps/aaa/"))

  test("a payload under another revision of the declared locale loads as older"):
    val entries = js.Dictionary("marcel-i18n:/" -> stored.asJson.noSpaces)
    val republished = declared.copy(revision = ContentRevision.parse("b" * 64).get)
    withStorage(memoryStorage(entries)):
      assertEquals(
        I18nPayloadStore.load("/", republished),
        Some(StoredCatalog.Older(stored.payload))
      )

  test("a payload stored by framework 52.0.0 loads as unrevisioned"):
    withStorage(memoryStorage(js.Dictionary("marcel-i18n:/" -> legacyBody))):
      assertEquals(
        I18nPayloadStore.load("/", declared),
        Some(StoredCatalog.Unrevisioned(stored.payload))
      )

  test("a payload of a locale the page does not declare loads as nothing"):
    val english = declared.copy(locale = Locale.En)
    val entries = js.Dictionary("marcel-i18n:/" -> stored.asJson.noSpaces)
    withStorage(memoryStorage(entries)):
      assertEquals(I18nPayloadStore.load("/", english), None)
    withStorage(memoryStorage(js.Dictionary("marcel-i18n:/" -> legacyBody))):
      assertEquals(I18nPayloadStore.load("/", english), None)

  test("an invalid payload stored by framework 52.0.0 loads as nothing"):
    val legacy = js.Dictionary(
      "marcel-i18n:/" ->
        """{"locale":"pt-BR","catalog":{"locale":"pt-BR","messages":{"Hello {name}":"Olá {other}"},"enums":{}}}"""
    )
    withStorage(memoryStorage(legacy)):
      assertEquals(I18nPayloadStore.load("/", declared), None)

  test("a payload whose catalog names another locale loads as nothing"):
    val contradictory = stored.copy(payload =
      stored.payload.copy(catalog = stored.payload.catalog.copy(locale = Locale.En))
    )
    val entries = js.Dictionary("marcel-i18n:/" -> contradictory.asJson.noSpaces)
    withStorage(memoryStorage(entries)):
      assertEquals(I18nPayloadStore.load("/", declared), None)

  test("a payload with a placeholder its source lacks loads as nothing"):
    val invalid = stored.copy(payload =
      stored.payload.copy(catalog =
        stored.payload.catalog
          .copy(messages = Map("Hello {name}" -> CatalogEntry.Text("Olá {other}")))
      )
    )
    val entries = js.Dictionary("marcel-i18n:/" -> invalid.asJson.noSpaces)
    withStorage(memoryStorage(entries)):
      assertEquals(I18nPayloadStore.load("/", declared), None)

  test("a payload with pending translations loads back"):
    val pending = stored.copy(payload =
      stored.payload.copy(catalog =
        stored.payload.catalog.copy(messages =
          Map(
            "Save" -> CatalogEntry.Pending,
            "Delete" -> CatalogEntry.Text(""),
            "{n} items" -> CatalogEntry.PendingPlural
          )
        )
      )
    )
    val entries = js.Dictionary("marcel-i18n:/" -> pending.asJson.noSpaces)
    withStorage(memoryStorage(entries)):
      assertEquals(
        I18nPayloadStore.load("/", declared),
        Some(StoredCatalog.Current(pending.payload))
      )

  test("an unreadable stored body loads as nothing"):
    withStorage(memoryStorage(js.Dictionary("marcel-i18n:/" -> "{not json"))):
      assertEquals(I18nPayloadStore.load("/", declared), None)

  test("failing storage loads nothing and drops the write"):
    withStorage(failingStorage):
      I18nPayloadStore.save("/", stored)
      assertEquals(I18nPayloadStore.load("/", declared), None)
