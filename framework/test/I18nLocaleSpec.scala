package marcel.test

import cats.data.NonEmptyList
import io.circe.Json
import io.circe.syntax.*
import marcel.i18n.{Locale, Locales, LocalesError}
import munit.FunSuite

/** The locale declaration itself: the BCP-47 tag that crosses every boundary, the wire codec, and
  * the `Locales` invariant that the default is one of the supported locales.
  */
class I18nLocaleSpec extends FunSuite:

  test("every locale carries its BCP-47 tag"):
    assertEquals(Locale.PtBr.tag, "pt-BR")
    assertEquals(Locale.En.tag, "en")

  test("fromTag reads back every tag and rejects an unknown one"):
    Locale.values.foreach(locale => assertEquals(Locale.fromTag(locale.tag), Some(locale)))
    assertEquals(Locale.fromTag("fr"), None)
    // Tags are case-sensitive: `pt-br` is not the tag the catalog files and `<html lang>` use.
    assertEquals(Locale.fromTag("pt-br"), None)

  test("a locale encodes as its bare tag"):
    assertEquals(Locale.PtBr.asJson, Json.fromString("pt-BR"))
    assertEquals(Locale.En.asJson, Json.fromString("en"))

  test("decoding an unknown tag names the offender and the expected tags"):
    val failure = Json.fromString("fr").as[Locale]
    assert(failure.isLeft, failure)
    val reason = failure.swap.toOption.get.message
    assert(reason.contains("'fr'"), reason)
    assert(reason.contains("pt-BR"), reason)
    assert(reason.contains("en"), reason)

  test("a locale round-trips through its codec"):
    Locale.values.foreach(locale => assertEquals(locale.asJson.as[Locale], Right(locale)))

  test("only builds a one-locale set whose default is that locale"):
    val locales = Locales.only(Locale.En)
    assertEquals(locales.default, Locale.En)
    assertEquals(locales.supported, NonEmptyList.one(Locale.En))

  test("of accepts a default that is in the supported set"):
    assertEquals(
      Locales.of(Locale.PtBr, NonEmptyList.of(Locale.PtBr, Locale.En)).map(_.default),
      Right(Locale.PtBr)
    )

  test("of rejects a default that is not in the supported set"):
    assertEquals(
      Locales.of(Locale.En, NonEmptyList.one(Locale.PtBr)),
      Left(LocalesError.DefaultNotSupported(Locale.En, NonEmptyList.one(Locale.PtBr)))
    )

  test("DefaultNotSupported renders both the default and the supported tags"):
    val rendered =
      LocalesError.DefaultNotSupported(Locale.En, NonEmptyList.of(Locale.PtBr, Locale.En)).render
    assert(rendered.contains("'en'"), rendered)
    assert(rendered.contains("pt-BR"), rendered)

  test("canRender says yes for a supported locale and no for an undeclared one"):
    val ptBrOnly = Locales.only(Locale.PtBr)
    assert(ptBrOnly.canRender(Locale.PtBr))
    val enOnly = Locales.only(Locale.En)
    assert(!enOnly.canRender(Locale.PtBr))

  test("canRender always says yes to English, the source language"):
    // English needs no catalog — every message key IS its English source text.
    assert(Locales.only(Locale.PtBr).canRender(Locale.En))

  test("the framework default is shown in pt-BR and ships only pt-BR"):
    assertEquals(Locales.frameworkDefault.default, Locale.PtBr)
    assertEquals(Locales.frameworkDefault.supported, NonEmptyList.one(Locale.PtBr))
