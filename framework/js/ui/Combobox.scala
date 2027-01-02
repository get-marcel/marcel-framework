package marcel.ui

import marcel.i18n.{t, FrameworkCopy}
import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** Searchable Select. State is external — the page Model tracks `(open, query, selected)`. The page
  * emits Msgs for toggle / query change / item selection / outside-click close.
  *
  * ```scala
  * enum Currency:
  *   case BRL, USD, EUR
  *
  * given SelectCoder[Currency] = SelectCoder(_.toString)
  *
  * case class Model(
  *     cbOpen: Boolean = false,
  *     cbQuery: Input.Value = Input.Value.empty,
  *     currency: Option[Currency] = None
  * )
  *
  * enum Msg:
  *   case ToggleCurrencyCb
  *   case CurrencyQuery(observation: Input.Observation)
  *   case PickCurrency(c: Currency)
  *   case CloseCurrencyCb
  *
  * // update: m.copy(cbQuery = m.cbQuery.updated(observation))
  * // clear: m.copy(cbQuery = m.cbQuery.reset())
  * Combobox(
  *   open = m.cbOpen,
  *   query = m.cbQuery,
  *   queryId = "currency-query",
  *   selected = m.currency,
  *   options = List(
  *     SelectOption(Currency.BRL, "Real"),
  *     SelectOption(Currency.USD, "Dollar"),
  *     SelectOption(Currency.EUR, "Euro")
  *   ),
  *   placeholder = "Pick a currency...",
  *   onToggle = Msg.ToggleCurrencyCb,
  *   onQueryChange = Msg.CurrencyQuery(_),
  *   onSelect = Msg.PickCurrency(_),
  *   onClose = Msg.CloseCurrencyCb
  * )
  * ```
  *
  * Item filter: case-insensitive substring match on `label`. v1 doesn't do fuzzy / multi-word
  * scoring (that's `Command`).
  *
  * v1 limitations: no arrow-key highlight and no Enter to pick; the component owns the filtered
  * list, so a page cannot add them. For Esc to close, return
  * `DialogShell.escapeKey(m.cbOpen, Msg.CloseCurrencyCb)` from the page's `subscriptions`.
  *
  * In a command form, apply the pick with `form.chooseValue(_.field, picked)`, not `setValue`.
  */
object Combobox:
  def apply[M, T](
      open: Boolean,
      query: Input.Value,
      queryId: String,
      selected: Option[T],
      options: List[SelectOption[T]],
      onToggle: M,
      onQueryChange: Input.Observation => M,
      onSelect: T => M,
      onClose: M,
      placeholder: String = t(FrameworkCopy.selectPlaceholder),
      emptyMessage: String = t(FrameworkCopy.noResults),
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(using coder: SelectCoder[T]): Html[M] =
    val filtered =
      if query.value.isEmpty then options
      else
        val q = query.value.toLowerCase
        options.filter(_.label.toLowerCase.contains(q))
    val triggerLabel: String =
      selected
        .flatMap(t => options.find(o => coder.toWire(o.value) == coder.toWire(t)))
        .map(_.label)
        .getOrElse(placeholder)
    val triggerCls =
      if selected.isEmpty then "w-full justify-between text-muted-foreground"
      else "w-full justify-between"
    val outerCls = s"relative inline-block w-full $cls"

    val dropdown: List[Elem[M]] =
      if !open then Nil
      else
        val items: List[Elem[M]] =
          if filtered.isEmpty then
            List(
              div(_class := "px-2 py-1.5 text-body text-muted-foreground")(text(emptyMessage))
            )
          else
            filtered.map { opt =>
              val isSelected =
                selected.exists(s => coder.toWire(s) == coder.toWire(opt.value))
              val itemCls =
                s"flex items-center px-2 py-1.5 text-body rounded-sm cursor-pointer " +
                  s"hover:bg-accent hover:text-accent-foreground " +
                  (if isSelected then "bg-accent " else "") +
                  (if opt.disabled then "opacity-50 pointer-events-none " else "")
              div(
                _class := ClassNames(itemCls),
                Html.onClick(onSelect(opt.value))
              )(
                span(_class := "mr-2 w-4 inline-block")(
                  if isSelected then text("✓") else text(" ")
                ),
                text(opt.label)
              )
            }
        List(
          // Invisible backdrop for outside-click dismiss.
          div(_class := "fixed inset-0 z-40", Html.onClick(onClose))(),
          // Popover panel anchored to the trigger.
          div(
            _class :=
              "absolute left-0 top-full z-50 mt-1 w-full rounded-md border bg-popover " +
                "text-popover-foreground shadow-md p-2 animate-fade-zoom-in"
          )(
            Input(
              state = query,
              elemId = queryId,
              placeholder = t(FrameworkCopy.searchPlaceholder),
              onInput = Some(onQueryChange),
              cls = "mb-1"
            ),
            div(_class := "max-h-60 overflow-auto")(items*)
          )
        )

    div(
      (List[Attr[M]](_class := ClassNames(outerCls)) ++ attrs)*
    )(
      (Button(
        variant = ButtonVariant.Outline,
        buttonType = ButtonType.Button,
        cls = triggerCls,
        onClick = Some(onToggle),
        attrs = List(
          attribute("role", "combobox"),
          attribute("aria-expanded", if open then "true" else "false"),
          attribute("aria-haspopup", "listbox")
        )
      )(
        text(triggerLabel),
        span(_class := "ml-2 opacity-50")(text("▾"))
      ) +: dropdown)*
    )
