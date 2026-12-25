# Framework API cheat-sheet: ui (GENERATED — do not edit by hand)

_marcel.ui components: buttons, inputs, command palette, charts, layout_

Import: `import marcel.ui.*`

Public signatures extracted by `framework/scripts/gen-api-cheatsheet.py`; private
implementation aliases are expanded to their public types. The index of every area is
`../API-CHEATSHEET.md`.

## `framework/js/ui/htmlEmpty.scala`
_Html.empty — an empty Html[M] node (renders nothing)_

```scala
package marcel.ui

extension (@scala.annotation.unused html: Html.type)
  def empty[M]: Html[M]
```

## `framework/js/ui/Button.scala`
_marcel.ui Button (variants, sizes)_

```scala
package marcel.ui

enum ButtonVariant:
  case Default, Destructive, Outline, Secondary, Ghost, Link
  def wire: String
enum ButtonSize:
  case Default, Xs, Sm, Lg, Icon, IconXs, IconSm, IconLg
  def wire: String
enum ButtonType:
  case Button, Submit, Reset
  def wire: String
object Button:
  def apply[M](
      variant: ButtonVariant = ButtonVariant.Default,
      size: ButtonSize = ButtonSize.Default,
      buttonType: ButtonType = ButtonType.Button,
      disabled: Boolean = false,
      busy: Boolean = false,
      elemId: String = "",
      cls: String = "",
      onClick: Option[M] = None,
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M]
```

## `framework/js/ui/ButtonLink.scala`
_marcel.ui ButtonLink (a link that looks like a Button)_

```scala
package marcel.ui

object ButtonLink:
  def apply[M, Target](
      to: Target,
      variant: ButtonVariant = ButtonVariant.Default,
      size: ButtonSize = ButtonSize.Default
  )(content: Elem[M]*)(using LinkTarget[Target]): Html[M]
```

## `framework/js/ui/Input.scala`
_marcel.ui Input and native input types_

```scala
package marcel.ui

enum InputType:
  case Text, Email, Password, Search, Tel, Url, Hidden
  def wire: String
object Input:
  final class Observation private[ui] (...)
  object Observation:
    def apply(value: String): Observation
  final class Value private (...):
    def value: String
    def updated(observation: Observation): Value
    def reset(value: String = ""): Value
  object Value:
    val empty: Value
    def initial(value: String): Value
  def apply[M](
      state: Value,
      elemId: String,
      inputType: InputType = InputType.Text,
      placeholder: String = "",
      name: String = "",
      disabled: Boolean = false,
      required: Boolean = false,
      cls: String = "",
      onInput: Option[Observation => M] = None,
      attrs: List[Attr[M]] = Nil
  ): Html[M]
```

## `framework/js/ui/Command.scala`
_marcel.ui command palette (Cmd+K search dialog)_

```scala
package marcel.ui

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
  )(content: Elem[M]*): Html[M]
object CommandGroup:
  def apply[M](
      heading: String = "",
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(items: Elem[M]*): Html[M]
object CommandItem:
  def apply[M](
      disabled: Boolean = false,
      onSelect: Option[M] = None,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M]
object CommandSeparator:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil): Html[M]
object CommandEmpty:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M]
object CommandShortcut:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M]
object CommandFuzzy:
  def scoreOf(query: String, label: String): Option[Int]
  def rank[A](query: String, items: List[(String, A)]): List[(String, A)]
```

## `framework/js/ui/chart.scala`
_marcel.ui chart components_

```scala
package marcel.ui

final case class ChartSeries(name: String, values: List[Double])
object BarChart:
  def apply[M](
      labels: List[String],
      values: List[Double],
      yAxisLabel: Option[String] = None,
      width: Int = 600,
      height: Int = 300,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M]
object LineChart:
  def apply[M](
      labels: List[String],
      series: List[ChartSeries],
      yAxisLabel: Option[String] = None,
      width: Int = 600,
      height: Int = 300,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M]
final case class PieSlice(label: String, value: Double)
object PieChart:
  def apply[M](
      slices: List[PieSlice],
      width: Int = 300,
      height: Int = 300,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M]
object DonutChart:
  def apply[M](
      slices: List[PieSlice],
      innerRadiusRatio: Double = 0.5,
      width: Int = 300,
      height: Int = 300,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M]
```

## `framework/js/ui/Sidebar.scala`
_marcel.ui layout/sidebar components_

```scala
package marcel.ui

enum SidebarState:
  case Expanded, Collapsed, IconRail
  def wire: String
enum SidebarSide:
  case Left, Right
  def wire: String
enum SidebarMenuButtonSize:
  case Default, Sm, Lg
  def wire: String
object SidebarProvider:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M]
object Sidebar:
  def apply[M](
      state: SidebarState = SidebarState.Expanded,
      side: SidebarSide = SidebarSide.Left,
      width: String = "w-64",
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M]
object SidebarHeader:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M]
object SidebarContent:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M]
object SidebarFooter:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M]
object SidebarSeparator:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil): Html[M]
object SidebarGroup:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M]
object SidebarGroupLabel:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M]
object SidebarGroupContent:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M]
object SidebarMenu:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      items: Elem[M]*
  ): Html[M]
object SidebarMenuItem:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M]
object SidebarMenuButton:
  def apply[M](
      isActive: Boolean = false,
      size: SidebarMenuButtonSize = SidebarMenuButtonSize.Default,
      disabled: Boolean = false,
      cls: String = "",
      onClick: Option[M] = None,
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M]
object SidebarMenuSub:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      items: Elem[M]*
  ): Html[M]
object SidebarMenuSubItem:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M]
object SidebarMenuSubButton:
  def apply[M](
      onClick: M,
      isActive: Boolean = false,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M]
object SidebarMenuSubLink:
  def apply[M](
      to: InternalUrl,
      currentUrl: Option[InternalUrl],
      alsoActiveOn: List[PageCase] = Nil,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  )(content: Elem[M]*): Html[M]
object SidebarTrigger:
  def apply[M](
      onClick: M,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M]
object SidebarInset:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      content: Elem[M]*
  ): Html[M]
```

