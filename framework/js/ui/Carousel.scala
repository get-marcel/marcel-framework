package marcel.ui

import marcel.i18n.{t, FrameworkCopy}
import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** shadcn Carousel (v4 — new-york-v4 registry, fetched 2026-05-13). Architecture difference: shadcn
  * uses Embla Carousel (`useEmblaCarousel`) with a React Context for `(api, canScrollPrev,
  * canScrollNext, ...)`. We don't ship Embla and Tyrian doesn't have Context, so this is
  * functionally different: the page Model holds the current slide index and emits Msgs on
  * prev/next/select; slides translate via CSS `translateX(-N * 100%)` instead of Embla's
  * scroll-snap engine. No touch swipe (would need JS gestures), no autoplay (compose with
  * `Sub.every` at the call site).
  *
  * Visual classes mirror upstream where they apply: CarouselItem uses `min-w-0 shrink-0 grow-0
  * basis-full`. CarouselContent uses `overflow-hidden` outer + `flex -ml-4` inner. CarouselPrevious
  * / CarouselNext are `Button(variant = Outline, size = Icon)` with absolute positioning at
  * `-left-12` / `-right-12`. Defer the Embla-based version until we hit a real domain-app need.
  *
  * ```scala
  * Carousel()(
  *   CarouselContent(currentIndex = m.slide)(
  *     CarouselItem()(text("Slide 1")),
  *     CarouselItem()(text("Slide 2")),
  *     CarouselItem()(text("Slide 3"))
  *   ),
  *   CarouselPrevious(onClick = Some(Msg.Prev), disabled = m.slide == 0),
  *   CarouselNext(onClick = Some(Msg.Next), disabled = m.slide == totalSlides - 1),
  *   CarouselDots(total = totalSlides, current = m.slide, onSelect = Msg.GoTo(_))
  * )
  * ```
  */
object Carousel:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"relative w-full $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "carousel"),
        attribute("role", "region"),
        attribute("aria-roledescription", "carousel")
      ) ++ attrs)*
    )(content*)

object CarouselContent:
  def apply[M](
      currentIndex: Int,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(items: Elem[M]*): Html[M] =
    val translateX = math.max(0, currentIndex) * -100
    val classes = s"flex -ml-4 transition-transform duration-300 ease-out $cls"
    div(
      _class := "overflow-hidden",
      attribute("data-slot", "carousel-content")
    )(
      div(
        (List[Attr[M]](
          _class := ClassNames(classes),
          attribute("style", s"transform: translateX($translateX%)")
        ) ++ attrs)*
      )(items*)
    )

object CarouselItem:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"min-w-0 shrink-0 grow-0 basis-full pl-4 $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "carousel-item"),
        attribute("role", "group"),
        attribute("aria-roledescription", "slide")
      ) ++ attrs)*
    )(content*)

object CarouselPrevious:
  def apply[M](
      onClick: Option[M] = None,
      disabled: Boolean = false,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    Button(
      variant = ButtonVariant.Outline,
      size = ButtonSize.Icon,
      onClick = onClick,
      disabled = disabled,
      cls = s"absolute top-1/2 -left-12 -translate-y-1/2 $cls",
      attrs = attrs ++ List(
        attribute("data-slot", "carousel-previous"),
        attribute("aria-label", t(FrameworkCopy.previousSlide))
      )
    )(text("←"))

object CarouselNext:
  def apply[M](
      onClick: Option[M] = None,
      disabled: Boolean = false,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    Button(
      variant = ButtonVariant.Outline,
      size = ButtonSize.Icon,
      onClick = onClick,
      disabled = disabled,
      cls = s"absolute top-1/2 -right-12 -translate-y-1/2 $cls",
      attrs = attrs ++ List(
        attribute("data-slot", "carousel-next"),
        attribute("aria-label", t(FrameworkCopy.nextSlide))
      )
    )(text("→"))

/** Dots indicator — not in upstream Carousel (which uses Embla's `dotButtons` plugin). We keep it
  * as a convenience for the simpler state-driven model.
  */
object CarouselDots:
  def apply[M](
      total: Int,
      current: Int,
      onSelect: Int => M,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val classes = s"flex justify-center gap-1 mt-2 $cls"
    div((List[Attr[M]](_class := ClassNames(classes)) ++ attrs)*)(
      (0 until total).map { i =>
        val dotCls =
          if i == current then "bg-primary"
          else "bg-muted hover:bg-muted-foreground/50"
        button(
          _class := ClassNames(s"h-2 w-2 rounded-full transition-colors $dotCls"),
          `type` := "button",
          attribute("aria-label", t(FrameworkCopy.goToSlide, "n" -> (i + 1))),
          Html.onClick(onSelect(i))
        )()
      }*
    )
