# Carousel

Public API: `Carousel`, `CarouselContent`, `CarouselItem`, `CarouselPrevious`, `CarouselNext`, `CarouselDots`.

Source of truth: `framework/js/ui/Carousel.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn Carousel (v4 — new-york-v4 registry, fetched 2026-05-13). Architecture difference: shadcn
uses Embla Carousel (`useEmblaCarousel`) with a React Context for `(api, canScrollPrev,
canScrollNext, ...)`. We don't ship Embla and Tyrian doesn't have Context, so this is
functionally different: the page Model holds the current slide index and emits Msgs on
prev/next/select; slides translate via CSS `translateX(-N * 100%)` instead of Embla's
scroll-snap engine. No touch swipe (would need JS gestures), no autoplay (compose with
`Sub.every` at the call site).

Visual classes mirror upstream where they apply: CarouselItem uses `min-w-0 shrink-0 grow-0
basis-full`. CarouselContent uses `overflow-hidden` outer + `flex -ml-4` inner. CarouselPrevious
/ CarouselNext are `Button(variant = Outline, size = Icon)` with absolute positioning at
`-left-12` / `-right-12`. Defer the Embla-based version until we hit a real domain-app need.

```scala
Carousel()(
  CarouselContent(currentIndex = m.slide)(
    CarouselItem()(text("Slide 1")),
    CarouselItem()(text("Slide 2")),
    CarouselItem()(text("Slide 3"))
  ),
  CarouselPrevious(onClick = Some(Msg.Prev), disabled = m.slide == 0),
  CarouselNext(onClick = Some(Msg.Next), disabled = m.slide == totalSlides - 1),
  CarouselDots(total = totalSlides, current = m.slide, onSelect = Msg.GoTo(_))
)
```
