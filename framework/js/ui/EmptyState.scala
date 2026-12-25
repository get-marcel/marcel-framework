package marcel.ui

import tyrian.*
import tyrian.Html.*

/** Placeholder for empty lists / fresh pages — formalizes the pattern in the `ui-design` skill. Far
  * better than bare "No data" or "Empty list".
  *
  * ```scala
  * EmptyState(
  *   icon = Some(text("📋")),
  *   title = "No projects yet",
  *   description = Some(text("Create the first one to get started.")),
  *   action = Some(Button(onClick = Some(Msg.NewProject))(text("New project")))
  * )
  * ```
  *
  * `icon` is any `Elem[M]` — emoji via `text("📋")`, an `<svg>` via raw Tyrian, or your own
  * `img`/`span`. `description` and `action` are `Option`s — pass `None` to skip the slot.
  */
object EmptyState:
  def apply[M](
      title: String,
      description: Option[Elem[M]] = None,
      icon: Option[Elem[M]] = None,
      action: Option[Elem[M]] = None,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val classes =
      s"text-center py-16 px-6 border-2 border-dashed border-border rounded-lg $cls"
    val iconBlock: List[Elem[M]] =
      icon.toList.map(i => div(_class := "text-5xl mb-4")(i))
    val titleBlock: List[Elem[M]] =
      List(
        h3(_class := "text-title text-foreground mb-2")(text(title))
      )
    val descBlock: List[Elem[M]] =
      description.toList.map(d => p(_class := "text-body text-muted-foreground")(d))
    val actionBlock: List[Elem[M]] =
      action.toList.map(a => div(_class := "mt-6")(a))
    div((List[Attr[M]](_class := ClassNames(classes)) ++ attrs)*)(
      (iconBlock ++ titleBlock ++ descBlock ++ actionBlock)*
    )
