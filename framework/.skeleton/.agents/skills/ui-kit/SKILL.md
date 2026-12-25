---
name: "ui-kit"
description: "Use whenever building a Tyrian page and a UI primitive is needed. Routes to generated, source-backed usage cards for marcel.ui components; prefer these components over hand-rolled controls."
---

# ui-kit — Marcel UI components

Marcel provides a typed Tyrian component library under `marcel.ui.*`. Prefer it over raw
controls: the components share design tokens, accessibility attributes, focus treatment,
and interaction variants. Add `import marcel.ui.*` in a page, then read only the usage
cards for the components you need.

> **Every literal below that a person reads stands for a `shared/Copy.scala` definition.**
> The `i18n` skill owns how real code renders copy, enum labels and values.

For exact signatures, read what each card names: its `framework/api-cheatsheet/` area
file when the card lists one, otherwise its linked Scala source. The cards below are
generated from source Scaladoc, so examples have one owner.

## Interaction model

Interactive components are state-as-prop: the page model owns open/selected/pressed state
and messages change it. Dialogs, menus, sheets, tabs, toggles, and similar components do
not hide state in custom JavaScript. Toasts are the exception: emit a typed toast through
`PageEffect` and let the shell own its queue.

Use `cls` only for layout or a deliberate variant. Theme colors, fonts, radius, shadows,
and custom animation belong in app-owned `app.css.src`; never edit `tailwind.config.js`.
For conflicts on the same element, later utilities win: `cls` follows component defaults.
`Card(cls = "p-2")` replaces its vertical padding; `p-4 px-2` keeps vertical padding.
`CardTitle(cls = "text-display text-success")` changes both role and color.
Custom CSS classes must avoid Tailwind utility prefixes such as `text-` or `bg-`: the
merger interprets those names as utilities. Use an app-specific prefix instead.
Follow the `ui-design` skill for the ownership contract.

## Component index

| Area | Components | Usage card |
|---|---|---|
| Forms and actions | `ButtonVariant`, `ButtonSize`, `ButtonType`, `Button` | [reference](references/button.md) |
| Forms and actions | `CalendarLocale`, `Calendar` | [reference](references/calendar.md) |
| Forms and actions | `Checkbox` | [reference](references/checkbox.md) |
| Forms and actions | `ColorInput` | [reference](references/color_input.md) |
| Forms and actions | `Combobox` | [reference](references/combobox.md) |
| Forms and actions | `DateInput`, `MonthInput`, `DateTimeInput` | [reference](references/date_input.md) |
| Forms and actions | `DatePicker` | [reference](references/date_picker.md) |
| Forms and actions | `FileInput` | [reference](references/file_input.md) |
| Forms and actions | `SelectChoice`, `EnumField`, `FormUi` | [reference](references/form_ui.md) |
| Forms and actions | `InputType`, `Input` | [reference](references/input.md) |
| Forms and actions | `InputOTP`, `InputOTPGroup`, `InputOTPSlot`, `InputOTPSeparator`, `InputOTPFocus` | [reference](references/input_otp.md) |
| Forms and actions | `IntervalInputEvent`, `DateTimeIntervalInput`, `DateIntervalInput`, `MonthIntervalInput`, `TimeOfDayIntervalInput` | [reference](references/interval_input.md) |
| Forms and actions | `Label` | [reference](references/label.md) |
| Forms and actions | `MoneyInput` | [reference](references/money_input.md) |
| Forms and actions | `NumberStep`, `NumberHints`, `NumberInput` | [reference](references/number_input.md) |
| Forms and actions | `RadioGroup`, `RadioGroupItem` | [reference](references/radio_group.md) |
| Forms and actions | `SelectCoder`, `SelectOption`, `SelectError`, `SelectSize`, `Select` | [reference](references/select.md) |
| Forms and actions | `SliderError`, `SliderRules`, `SliderRangeEvaluator`, `SliderObservation`, `SliderSelection`, `Slider` | [reference](references/slider.md) |
| Forms and actions | `SwitchSize`, `Switch` | [reference](references/switch.md) |
| Forms and actions | `Textarea` | [reference](references/textarea.md) |
| Forms and actions | `TimeInput` | [reference](references/time_input.md) |
| Forms and actions | `ToggleVariant`, `ToggleSize`, `Toggle` | [reference](references/toggle.md) |
| Forms and actions | `ToggleGroup`, `ToggleGroupItem` | [reference](references/toggle_group.md) |
| Forms and actions | `WeekInput` | [reference](references/week_input.md) |
| Navigation and layout | `Accordion`, `AccordionItem`, `AccordionTrigger`, `AccordionContent` | [reference](references/accordion.md) |
| Navigation and layout | `AspectRatio` | [reference](references/aspect_ratio.md) |
| Navigation and layout | `Breadcrumb`, `BreadcrumbList`, `BreadcrumbItem`, `BreadcrumbLink`, `BreadcrumbButton`, `BreadcrumbPage`, `BreadcrumbSeparator`, `BreadcrumbEllipsis` | [reference](references/breadcrumb.md) |
| Navigation and layout | `Carousel`, `CarouselContent`, `CarouselItem`, `CarouselPrevious`, `CarouselNext`, `CarouselDots` | [reference](references/carousel.md) |
| Navigation and layout | `Collapsible`, `CollapsibleTrigger`, `CollapsibleContent` | [reference](references/collapsible.md) |
| Navigation and layout | `Pagination`, `PaginationContent`, `PaginationItem`, `PaginationButton`, `PaginationLink`, `PaginationPrevious`, `PaginationPreviousLink`, `PaginationNext`, `PaginationNextLink`, `PaginationEllipsis` | [reference](references/pagination.md) |
| Navigation and layout | `ScrollArea` | [reference](references/scroll_area.md) |
| Navigation and layout | `SeparatorOrientation`, `Separator` | [reference](references/separator.md) |
| Navigation and layout | `SidebarState`, `SidebarSide`, `SidebarMenuButtonSize`, `SidebarProvider`, `Sidebar`, `SidebarHeader`, `SidebarContent`, `SidebarFooter`, `SidebarSeparator`, `SidebarGroup`, `SidebarGroupLabel`, `SidebarGroupContent`, `SidebarMenu`, `SidebarMenuItem`, `SidebarMenuButton`, `SidebarMenuSub`, `SidebarMenuSubItem`, `SidebarMenuSubButton`, `SidebarMenuSubLink`, `SidebarTrigger`, `SidebarInset` | [reference](references/sidebar.md) |
| Navigation and layout | `TabsListVariant`, `Tabs`, `TabsList`, `TabsTrigger`, `TabsContent` | [reference](references/tabs.md) |
| Overlays and menus | `AlertDialog`, `AlertDialogContent`, `AlertDialogHeader`, `AlertDialogFooter`, `AlertDialogTitle`, `AlertDialogDescription`, `AlertDialogAction`, `AlertDialogCancel` | [reference](references/alert_dialog.md) |
| Overlays and menus | `Command`, `CommandGroup`, `CommandItem`, `CommandSeparator`, `CommandEmpty`, `CommandShortcut`, `CommandFuzzy` | [reference](references/command.md) |
| Overlays and menus | `ContextMenu`, `ContextMenuTrigger` | [reference](references/context_menu.md) |
| Overlays and menus | `Dialog`, `DialogContent`, `DialogHeader`, `DialogTitle`, `DialogDescription`, `DialogFooter` | [reference](references/dialog.md) |
| Overlays and menus | `DropdownMenu`, `DropdownMenuItem`, `DropdownMenuSeparator`, `DropdownMenuLabel`, `DropdownMenuShortcut` | [reference](references/dropdown_menu.md) |
| Overlays and menus | `HoverCard`, `HoverCardTrigger`, `HoverCardContent` | [reference](references/hover_card.md) |
| Overlays and menus | `Menubar`, `MenubarMenu`, `MenubarItem`, `MenubarSeparator`, `MenubarLabel`, `MenubarShortcut`, `MenubarNav` | [reference](references/menubar.md) |
| Overlays and menus | `Popover`, `PopoverContent` | [reference](references/popover.md) |
| Overlays and menus | `Sheet`, `SheetHeader`, `SheetFooter`, `SheetTitle`, `SheetDescription`, `SheetContent` | [reference](references/sheet.md) |
| Overlays and menus | `Tooltip` | [reference](references/tooltip.md) |
| Data and feedback | `AlertVariant`, `Alert`, `AlertTitle`, `AlertDescription` | [reference](references/alert.md) |
| Data and feedback | `AvatarSize`, `Avatar`, `AvatarImage`, `AvatarFallback` | [reference](references/avatar.md) |
| Data and feedback | `BadgeVariant`, `Badge` | [reference](references/badge.md) |
| Data and feedback | `Card`, `CardHeader`, `CardTitle`, `CardDescription`, `CardAction`, `CardContent`, `CardFooter` | [reference](references/card.md) |
| Data and feedback | `ChartSeries`, `BarChart`, `LineChart`, `PieSlice`, `PieChart`, `DonutChart` | [reference](references/chart.md) |
| Data and feedback | `SortDirection`, `DataColumn`, `DataTableSelection`, `DataTable` | [reference](references/data_table.md) |
| Data and feedback | `EmptyState` | [reference](references/empty_state.md) |
| Data and feedback | `Markdown` | [reference](references/markdown.md) |
| Data and feedback | `Progress` | [reference](references/progress.md) |
| Data and feedback | `Skeleton` | [reference](references/skeleton.md) |
| Data and feedback | `SpinnerSize`, `Spinner` | [reference](references/spinner.md) |
| Data and feedback | `StatusDotColor`, `StatusDot` | [reference](references/status_dot.md) |
| Data and feedback | `Table`, `TableHeader`, `TableBody`, `TableFooter`, `TableRow`, `TableHead`, `TableCell`, `TableCaption` | [reference](references/table.md) |
| Data and feedback | `ToastVariant`, `ToasterSide`, `ToastId`, `ToastIntent`, `ToastItem`, `Toast`, `Toaster` | [reference](references/toast.md) |
| Other primitives | `Align` | [reference](references/align.md) |
| Other primitives | `ButtonLink` | [reference](references/button_link.md) |
| Other primitives | `DialogShell` | [reference](references/dialog_shell.md) |
| Other primitives | `Html.empty` | [reference](references/html_empty.md) |
| Other primitives | `LoadingView` | [reference](references/loading_view.md) |
| Other primitives | `MenuItemVariant` | [reference](references/menu_item_variant.md) |
| Other primitives | `NotFoundView` | [reference](references/not_found_view.md) |
| Other primitives | `Side` | [reference](references/side.md) |
| Other primitives | `SliceView` | [reference](references/slice_view.md) |

When no source example exists, the card says so explicitly and points to the real API.
Add a worked example to the component Scaladoc—not this generated skill—then rerun
`python3 framework/scripts/gen-ui-kit.py`.
