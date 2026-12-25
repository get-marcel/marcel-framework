package marcel.ui

import marcel.ui.Internal.nonEmptyAttr
import tyrian.*
import tyrian.Html.*

/** shadcn Label (v4 — new-york-v4 registry, fetched 2026-05-13). Native `<label>` styled to match.
  * `gap-2` makes pairing with a leading icon natural.
  */
object Label:
  private val base =
    "flex items-center gap-2 text-label select-none " +
      "group-data-[disabled=true]:pointer-events-none " +
      "group-data-[disabled=true]:opacity-50 " +
      "peer-disabled:cursor-not-allowed peer-disabled:opacity-50 " +
      "peer-has-[:disabled]:cursor-not-allowed peer-has-[:disabled]:opacity-50"

  def apply[M](
      htmlFor: String = "",
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val classes = s"$base $cls"
    val built: List[Attr[M]] =
      List(_class := ClassNames(classes), attribute("data-slot", "label")) ++
        nonEmptyAttr(htmlFor)(attribute("for", _)) ++
        attrs
    label(built*)(content*)
