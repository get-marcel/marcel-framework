package marcel.ui

import tyrian.*
import tyrian.Html
import tyrian.Html.*

enum AvatarSize:
  case Default, Sm, Lg
  def wire: String = this match
    case AvatarSize.Default => "default"
    case AvatarSize.Sm => "sm"
    case AvatarSize.Lg => "lg"

/** shadcn Avatar (v4 — new-york-v4 registry, fetched 2026-05-13). Adds a `size` prop (Default =
  * size-8, Sm = size-6, Lg = size-10) matching upstream's `data-[size=*]:size-*` variants. shadcn's
  * `data-state="loaded"|"error"` (Radix's image-load tracker) doesn't apply here — render only
  * `AvatarImage` if you have a known-good URL, only `AvatarFallback` otherwise.
  *
  * ```scala
  * Avatar()(
  *   profile.avatar.fold(AvatarFallback()(text("AL")))(file =>
  *     AvatarImage(src = file.url, alt = "Alice")
  *   )
  * )
  *
  * Avatar(size = AvatarSize.Lg)(AvatarFallback()(text("JD")))
  * ```
  */
object Avatar:
  private val base =
    "group/avatar relative flex size-8 shrink-0 overflow-hidden rounded-full select-none " +
      "data-[size=lg]:size-10 data-[size=sm]:size-6"

  def apply[M](
      size: AvatarSize = AvatarSize.Default,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val classes = s"$base $cls"
    span(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "avatar"),
        attribute("data-size", size.wire)
      ) ++ attrs)*
    )(content*)

object AvatarImage:
  private val base = "aspect-square size-full"

  def apply[M](
      src: String,
      alt: String = "",
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val classes = s"$base $cls"
    val built: List[Attr[M]] =
      List(
        _class := ClassNames(classes),
        attribute("data-slot", "avatar-image"),
        Html.src := src,
        Html.alt := alt
      ) ++ attrs
    img(built*)

object AvatarFallback:
  private val base =
    "flex size-full items-center justify-center rounded-full bg-muted text-body " +
      "text-muted-foreground group-data-[size=sm]/avatar:text-caption"

  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"$base $cls"
    span(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "avatar-fallback")
      ) ++ attrs)*
    )(content*)
