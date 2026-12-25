package marcel.ui

import marcel.i18n.{t, FrameworkCopy}
import marcel.ui.Internal.boolAttr
import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** Command palette — Dialog-style modal with a search input + filtered item list.
  *
  * The page supplies filtered items and owns keyboard navigation:
  *
  *   - Filtering: the page computes the visible `CommandItem`s (typically with a
  *     `_.label.toLowerCase.contains(m.query.value.toLowerCase)` filter) and passes only those.
  *   - Keyboard nav: open the palette on `Cmd+K` by returning `KeyPressPort.subscribe` from the
  *     page's `subscriptions` and matching `KeyPress("k", _, _, true, _)` in `update`; arrow-key
  *     navigation between items is deferred (use mouse for v1).
  *
  * ```scala
  * import marcel.i18n.t
  *
  * case class Model(cmdOpen: Boolean = false, cmdQuery: Input.Value = Input.Value.empty, ...)
  *
  * enum Msg:
  *   case ToggleCmd, CloseCmd
  *   case CmdQuery(observation: Input.Observation)
  *   case NewProject, OpenSettings
  *   case OpenRecent(slug: String)
  *
  * // shared/Copy.scala — every label and empty state the palette shows
  * val noResults = copy("No results.")
  * val suggestionsHeading = copy("Suggestions")
  * val newProject = copy("New project")
  * val openSettings = copy("Open settings")
  *
  * // update: m.copy(cmdQuery = m.cmdQuery.updated(observation))
  * // clear: m.copy(cmdQuery = m.cmdQuery.reset())
  * // view:
  * val q = m.cmdQuery.value.toLowerCase
  * val suggestions = List(
  *   (t(Copy.newProject),   Msg.NewProject),
  *   (t(Copy.openSettings), Msg.OpenSettings)
  * ).filter(_._1.toLowerCase.contains(q))
  *
  * if m.cmdOpen then
  *   Command(
  *     open = true,
  *     onClose = Msg.CloseCmd,
  *     query = m.cmdQuery,
  *     queryId = "command-query",
  *     onQueryChange = Msg.CmdQuery(_)
  *   )(
  *     if suggestions.isEmpty then
  *       CommandEmpty()(text(t(Copy.noResults)))
  *     else
  *       CommandGroup(heading = t(Copy.suggestionsHeading))(
  *         suggestions.map { case (label, msg) =>
  *           CommandItem(onSelect = Some(msg))(text(label))
  *         }*
  *       )
  *   )
  * else Html.empty
  * ```
  */
object Command:
  def apply[M](
      open: Boolean,
      onClose: M,
      query: Input.Value,
      queryId: String,
      onQueryChange: Input.Observation => M,
      placeholder: String = t(FrameworkCopy.commandPalettePlaceholder),
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    if !open then div()()
    else
      div(
        (List[Attr[M]](_class := ClassNames(cls), attribute("data-slot", "command")) ++ attrs)*
      )(
        // Overlay (clickable to close)
        div(
          _class := "fixed inset-0 z-50 bg-black/50 animate-fade-in",
          Html.onClick(onClose)
        )(),
        // Centering layer
        div(
          _class := "fixed inset-0 z-50 grid place-items-start justify-items-center pt-[20vh] p-4 pointer-events-none"
        )(
          // Panel
          div(
            _class :=
              "w-full max-w-lg overflow-hidden rounded-lg border bg-popover " +
                "text-popover-foreground shadow-lg pointer-events-auto " +
                "animate-fade-zoom-in",
            attribute("data-slot", "command-panel"),
            attribute("role", "dialog"),
            attribute("aria-modal", "true")
          )(
            // Input header
            div(
              _class := "flex items-center border-b px-3"
            )(
              span(_class := "mr-2 opacity-50")(text("🔎")),
              Input(
                state = query,
                elemId = queryId,
                placeholder = placeholder,
                onInput = Some(onQueryChange),
                cls = "flex w-full rounded-md bg-transparent py-3 text-body outline-hidden " +
                  "border-0 shadow-none placeholder:text-muted-foreground " +
                  "disabled:cursor-not-allowed disabled:opacity-50",
                attrs = List(
                  attribute("data-slot", "command-input"),
                  attribute("aria-label", t(FrameworkCopy.commandPaletteSearch))
                )
              )
            ),
            // List body
            div(
              _class := "max-h-[300px] overflow-y-auto overflow-x-hidden p-1",
              attribute("data-slot", "command-list"),
              attribute("role", "listbox")
            )(content*)
          )
        )
      )

/** Heading + grouped items inside a `Command`. Hide the group entirely when its children list is
  * empty (page-side responsibility).
  */
object CommandGroup:
  def apply[M](
      heading: String = "",
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(items: Elem[M]*): Html[M] =
    val classes = s"overflow-hidden p-1 text-foreground $cls"
    val headingEl: List[Elem[M]] =
      if heading.isEmpty then Nil
      else
        List(
          div(
            _class :=
              "px-2 py-1.5 text-caption text-muted-foreground",
            attribute("data-slot", "command-group-heading")
          )(text(heading))
        )
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "command-group"),
        attribute("role", "group")
      ) ++ attrs)*
    )((headingEl ++ items)*)

object CommandItem:
  private val base =
    "relative flex cursor-default items-center gap-2 rounded-sm px-2 py-1.5 text-body " +
      "outline-hidden select-none " +
      "hover:bg-accent hover:text-accent-foreground " +
      "data-[disabled]:pointer-events-none data-[disabled]:opacity-50 " +
      "[&_svg]:pointer-events-none [&_svg]:shrink-0 " +
      "[&_svg:not([class*='size-'])]:size-4 " +
      "[&_svg:not([class*='text-'])]:text-muted-foreground"

  def apply[M](
      disabled: Boolean = false,
      onSelect: Option[M] = None,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M] =
    val classes = s"$base $cls"
    val built: List[Attr[M]] =
      List(
        _class := ClassNames(classes),
        attribute("data-slot", "command-item"),
        attribute("role", "option")
      ) ++
        boolAttr(disabled, "aria-disabled", "true") ++
        onSelect.toList.map(m => Html.onClick(m)) ++
        attrs
    div(built*)(content*)

object CommandSeparator:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil): Html[M] =
    val classes = s"-mx-1 my-1 h-px bg-border $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "command-separator"),
        attribute("role", "separator")
      ) ++ attrs)*
    )()

/** Render when the filtered item list is empty. Apps should hide the surrounding `CommandGroup`s
  * and show this instead.
  */
object CommandEmpty:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"py-6 text-center text-body text-muted-foreground $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "command-empty")
      ) ++ attrs)*
    )(content*)

object CommandShortcut:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M] =
    val classes = s"ml-auto text-caption text-muted-foreground $cls"
    span(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "command-shortcut")
      ) ++ attrs)*
    )(content*)

/** Fuzzy filter + ranker for command-palette item labels. Pages use this in their `update` to
  * derive the displayed subset from `(query, allItems)`.
  *
  * Algorithm:
  *   - **Substring match wins**: items whose label contains the full query as a substring rank
  *     above subsequence-only matches. Within substring matches, earlier position = higher rank.
  *   - **Subsequence fallback**: items where the query chars appear in label order (e.g. `"npr"`
  *     matches `"New Project"`). Score = number of contiguous runs (fewer = better).
  *   - Empty query returns all items in input order.
  *   - Case-insensitive throughout.
  *
  * ```scala
  * val ranked = CommandFuzzy.rank(
  *   m.cmdQuery.value,
  *   allCommands.map(c => (c.label, c.msg))
  * )
  * // Render ranked.take(8) in CommandGroup
  * ```
  */
object CommandFuzzy:

  /** Score for a single label against the query. Higher = better match. `None` = no match. */
  def scoreOf(query: String, label: String): Option[Int] =
    if query.isEmpty then Some(0)
    else
      val q = query.toLowerCase
      val l = label.toLowerCase
      val sub = l.indexOf(q)
      if sub >= 0 then
        // Substring match: 1000 - position. Earlier match scores higher.
        Some(1000 - sub)
      else subsequenceScore(q, l)

  /** Try to match every character of `q` in order through `l`. Returns score = -runs if matched
    * (more contiguous = closer to zero = higher), or `None` if not all chars appear in order.
    */
  private def subsequenceScore(q: String, l: String): Option[Int] =
    var qi = 0
    var li = 0
    var runs = 0
    var inRun = false
    while qi < q.length && li < l.length do
      if q.charAt(qi) == l.charAt(li) then
        if !inRun then
          runs += 1
          inRun = true
        qi += 1
      else inRun = false
      li += 1
    if qi == q.length then Some(-runs) else None

  /** Rank items by descending score, dropping non-matches. Stable for ties. */
  def rank[A](query: String, items: List[(String, A)]): List[(String, A)] =
    if query.isEmpty then items
    else
      items.zipWithIndex
        .flatMap { case ((label, a), idx) => scoreOf(query, label).map(s => (s, idx, label, a)) }
        .sortBy { case (score, idx, _, _) => (-score, idx) }
        .map { case (_, _, label, a) => (label, a) }
