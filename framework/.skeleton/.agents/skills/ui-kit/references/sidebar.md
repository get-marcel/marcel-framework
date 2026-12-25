# Sidebar

Public API: `SidebarState`, `SidebarSide`, `SidebarMenuButtonSize`, `SidebarProvider`, `Sidebar`, `SidebarHeader`, `SidebarContent`, `SidebarFooter`, `SidebarSeparator`, `SidebarGroup`, `SidebarGroupLabel`, `SidebarGroupContent`, `SidebarMenu`, `SidebarMenuItem`, `SidebarMenuButton`, `SidebarMenuSub`, `SidebarMenuSubItem`, `SidebarMenuSubButton`, `SidebarMenuSubLink`, `SidebarTrigger`, `SidebarInset`.

Source of truth: `framework/js/ui/Sidebar.scala`. For exact signatures, read `framework/api-cheatsheet/ui.md` or the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn Sidebar (v4 — new-york-v4 registry, fetched 2026-05-13).

Architecture differences from upstream:
  - shadcn uses a `SidebarProvider` React context that owns open/collapsed state + a cookie that
    remembers it across page loads + a `useIsMobile` hook that swaps in a `Sheet` overlay. We
    render layout only; the page Model owns `sidebarState: SidebarState`, persistence is the
    page's call, and mobile overlay is left for the consumer to add via the existing `Sheet`
    component if needed.
  - Upstream supports three `collapsible` modes (`offcanvas` / `icon` / `none`); v1 supports
    only `offcanvas` — collapsed = `w-0` slide-out. Icon-rail mode is deferred (needs
    `[&>span]:hidden` when collapsed + `w-12` rail, which we can add when an app needs it).
  - No `SidebarRail` drag-to-resize, no `SidebarMenuSkeleton`, no `SidebarMenuAction` /
    `SidebarMenuBadge` floating buttons. Add them when an app pushes the need.

The standard 2-column layout looks like:

```scala
case class Model(sidebarOpen: Boolean = true, ...)

enum Msg:
  case ToggleSidebar
  case GoHome, GoSettings

val state =
  if m.sidebarOpen then SidebarState.Expanded else SidebarState.Collapsed

SidebarProvider()(
  Sidebar(state = state)(
    SidebarHeader()(div(_class := "px-2 text-section")(text("Marcel"))),
    SidebarContent()(
      SidebarGroup()(
        SidebarGroupLabel()(text("Workspace")),
        SidebarGroupContent()(
          SidebarMenu()(
            SidebarMenuItem()(
              SidebarMenuButton(
                isActive = true,
                onClick = Some(Msg.GoHome)
              )(text("Home"))
            ),
            SidebarMenuItem()(
              SidebarMenuButton(onClick = Some(Msg.GoSettings))(
                text("Settings")
              ),
              SidebarMenuSub()(
                SidebarMenuSubItem()(
                  SidebarMenuSubLink(AppRoutes.table.urlFor[Page.Profile], currentUrl)(
                    text("Profile")
                  )
                )
              )
            )
          )
        )
      )
    ),
    SidebarFooter()(div(_class := "px-2 text-caption")(text("v0.1")))
  ),
  SidebarInset()(
    div(_class := "flex h-12 items-center gap-2 border-b px-2")(
      SidebarTrigger(onClick = Msg.ToggleSidebar)
    ),
    div(_class := "p-4")(text("Main content"))
  )
)
```

`SidebarMenuSubLink` is active (`data-active`, `aria-current`) exactly as `NavLink` is.
`SidebarMenuSubButton(onClick = msg, isActive = ...)` is the same item for a message that stays
on the page, such as a filter.
