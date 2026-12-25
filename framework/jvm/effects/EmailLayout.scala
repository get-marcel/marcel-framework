package marcel.effects

import marcel.i18n.Locale
import scalatags.Text.Frag
// The bundle is aliased rather than wildcard-imported: `EmailLayout`'s own parameters are named
// `title` and `content`, which are also ScalaTags attribute names, and a wildcard import would make
// the two collide silently. `given` brings in the typeclass instances (`String` as an attribute
// value, `Seq[Frag]` as a `Frag`) that the aliased path does not carry.
import scalatags.Text.all as tags
import scalatags.Text.all.given
import scalatags.Text.tags2.title as titleTag

/** The one HTML shell the framework ships for transactional email, so an app never has to decide
  * how to make a message render acceptably across Gmail, Outlook, Apple Mail and the rest.
  *
  * `EmailLayout(locale, "Reset your password")(p("..."), a(href := link)("Reset"))` wraps the
  * ScalaTags content in a complete document: nested presentation tables (the only layout primitive
  * every mail client agrees on), a 600px card, inline styles (most clients strip `<style>` blocks
  * and none of them load external CSS), a system font stack, and explicit background + foreground
  * colors on every text container so dark-mode clients that re-tint backgrounds cannot end up
  * painting the text the same color as what is behind it.
  *
  * Using it is optional: `EmailSender.send_!` takes any `Frag`, so an app that wants its own design
  * builds the whole document itself. This is the shortcut for the common case, not a mandate, and
  * it is deliberately the only layout helper — everything inside the shell is plain ScalaTags, not
  * a DSL of our own. `title` is used both as the document `<title>` (what a client shows when
  * previewing) and as the card's visible heading, so a caller passing a title gets a headed email
  * for free and never has to hand-write one.
  *
  * Nothing here interpolates a string into markup — `title` and every caller value reach the output
  * as ScalaTags text nodes, escaped by construction.
  */
object EmailLayout:

  /** Colors and the font stack are literals rather than named constants because they are used once
    * each and only mean anything as part of the style string they sit in.
    */
  private val fontStack: String =
    "-apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif"

  private val pageBackground: String = "#f5f6f8"
  private val cardBackground: String = "#ffffff"
  private val textColor: String = "#1f2328"
  private val borderColor: String = "#e3e6ea"

  /** Wrap `content` in the shell. The result is a complete HTML document (doctype included), ready
    * to hand to `EmailSender.send_!` as the `html` part.
    *
    * `locale` is the language the body is written in — `ctx.i18n.default.locale` for the app's own
    * language. It becomes the document's `lang`, which is what tells a mail client not to offer to
    * translate a message that is already in the reader's language (and what a screen reader needs
    * to pronounce it).
    */
  def apply(locale: Locale, title: String)(content: Frag*): Frag =
    tags.frag(
      tags.raw("<!doctype html>"),
      tags.html(tags.lang := locale.tag)(
        tags.head(
          tags.meta(tags.charset := "utf-8"),
          tags.meta(
            tags.name := "viewport",
            tags.content := "width=device-width, initial-scale=1"
          ),
          // Tells dark-mode-aware clients the message handles both schemes, which stops the
          // aggressive auto-inversion that turns hand-tuned colors into unreadable pairs.
          tags.meta(tags.name := "color-scheme", tags.content := "light dark"),
          tags.meta(tags.name := "supported-color-schemes", tags.content := "light dark"),
          titleTag(title)
        ),
        tags.body(
          tags.style := s"margin:0;padding:0;background-color:$pageBackground;"
        )(
          outerTable(
            tags.td(
              tags.attr("align") := "center",
              tags.style := "padding:24px 12px;"
            )(card(title, content))
          )
        )
      )
    )

  /** Full-width backdrop. `role="presentation"` keeps screen readers from announcing the layout
    * tables as data tables.
    */
  private def outerTable(cell: Frag): Frag =
    tags.table(
      tags.attr("role") := "presentation",
      tags.attr("width") := "100%",
      tags.attr("cellpadding") := "0",
      tags.attr("cellspacing") := "0",
      tags.attr("border") := "0",
      tags.style := s"width:100%;border-collapse:collapse;background-color:$pageBackground;"
    )(tags.tr(cell))

  /** The 600px card: the width every client renders without horizontal scrolling on a phone. */
  private def card(title: String, content: Seq[Frag]): Frag =
    tags.table(
      tags.attr("role") := "presentation",
      tags.attr("width") := "600",
      tags.attr("cellpadding") := "0",
      tags.attr("cellspacing") := "0",
      tags.attr("border") := "0",
      tags.style :=
        s"width:600px;max-width:100%;border-collapse:collapse;background-color:$cardBackground;" +
          s"border:1px solid $borderColor;border-radius:8px;"
    )(
      tags.tr(
        tags.td(
          tags.style :=
            s"padding:32px;font-family:$fontStack;font-size:16px;line-height:1.55;" +
              s"color:$textColor;background-color:$cardBackground;"
        )(
          tags.h1(
            tags.style :=
              s"margin:0 0 16px 0;font-family:$fontStack;font-size:22px;line-height:1.3;" +
                s"font-weight:600;color:$textColor;"
          )(title),
          content
        )
      )
    )
