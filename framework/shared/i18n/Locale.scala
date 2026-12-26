package marcel.i18n

import cats.data.NonEmptyList
import io.circe.{Codec, Decoder, Encoder}

/** The languages the framework can render. The `tag` is the BCP-47 tag used everywhere the locale
  * crosses a boundary: the catalog file name (`web/i18n/<tag>.json`), the `<html lang>` attribute,
  * the `GET /__marcel/i18n` payload, and the `locale` field of a catalog.
  *
  * `En` is the SOURCE language: every message key is the English source text, so English always
  * renders without any catalog at all. That is why it stays renderable even for an app that does
  * not list it in [[Locales.supported]].
  */
enum Locale(val tag: String):
  case PtBr extends Locale("pt-BR")
  case En extends Locale("en")

object Locale:
  def fromTag(tag: String): Option[Locale] = values.find(_.tag == tag)

  given Codec[Locale] = Codec.from(
    Decoder[String].emap(tag =>
      fromTag(tag).toRight(
        s"unknown locale tag: '$tag' (expected ${values.map(_.tag).mkString("|")})"
      )
    ),
    Encoder[String].contramap(_.tag)
  )

/** Why a `Locales` and not a bare `Locale`: an app declares the language it is shown in AND the
  * languages it ships catalogs for. Today those are the same single value (pt-BR), but the
  * resolution chain (`user preference -> Accept-Language -> default`) needs the supported set to
  * have anything to choose from.
  *
  * The constructor is private so the invariant "the default is one of the supported locales" cannot
  * be broken: build one with [[Locales.of]] (checked) or [[Locales.only]] (one locale, trivially
  * consistent).
  */
final case class Locales private (default: Locale, supported: NonEmptyList[Locale]):
  /** Can this app render `locale`? The source language always can — no catalog is needed for it. */
  def canRender(locale: Locale): Boolean =
    locale == Locale.En || supported.exists(_ == locale)

  /** The same app shown in `locale` instead of its declared default, when it can render it at all.
    * One caller: `MARCEL_LOCALE`, which the app build's test step sets to `en` so Playwright
    * asserts the English copy the coder actually wrote instead of translations it has never seen.
    * An unrenderable locale leaves the declaration untouched.
    */
  def shownIn(locale: Locale): Locales =
    if !canRender(locale) then this
    else new Locales(locale, NonEmptyList(locale, supported.toList.filterNot(_ == locale)))

object Locales:
  /** What every app gets unless it overrides `MarcelApp.locales`: shown in pt-BR, shipping the
    * pt-BR catalog only.
    */
  val frameworkDefault: Locales = only(Locale.PtBr)

  /** One locale, which is therefore also the default. */
  def only(locale: Locale): Locales = new Locales(locale, NonEmptyList.one(locale))

  def of(default: Locale, supported: NonEmptyList[Locale]): Either[LocalesError, Locales] =
    if supported.exists(_ == default) then Right(new Locales(default, supported))
    else Left(LocalesError.DefaultNotSupported(default, supported))

/** Expected failure of [[Locales.of]] — a declaration the app author got wrong. */
enum LocalesError:
  case DefaultNotSupported(default: Locale, supported: NonEmptyList[Locale])

  def render: String = this match
    case DefaultNotSupported(default, supported) =>
      s"default locale '${default.tag}' is not in the supported set " +
        s"(${supported.toList.map(_.tag).mkString(", ")})"
