# Menubar

Public API: `Menubar`, `MenubarMenu`, `MenubarItem`, `MenubarSeparator`, `MenubarLabel`, `MenubarShortcut`, `MenubarNav`.

Source of truth: `framework/js/ui/Menubar.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn Menubar (v4 — new-york-v4 registry, fetched 2026-05-13).

Architecture difference from upstream: shadcn wraps Radix `MenubarPrimitive` which manages
which-menu-is-open + roving-focus + arrow-key nav. We render markup only; the page Model owns
`openMenu: Option[String]` and dispatches `Msg.OpenMenu(key)` / `Msg.CloseMenu`.

Each `MenubarMenu` is a `(triggerLabel, key, items)` triple — `key` identifies the menu in
dispatch (mirrors how `Tabs` uses a tab-key enum). Pass a Scala 3 enum if you want compile-time
safety.

Deferred (until a real desktop-style app needs them): keyboard arrow nav between menus,
radio/checkbox menu items, sub-menus (use ContextMenu's flat list pattern for now).

```scala
case class Model(openMenu: Option[String] = None)

enum Msg:
  case OpenMenu(key: String)
  case CloseMenu
  case NewFile, OpenFile, SaveFile
  case Undo, Redo

Menubar()(
  MenubarMenu(
    key = "file",
    label = "File",
    isOpen = m.openMenu.contains("file"),
    onToggle = Msg.OpenMenu("file"),
    onClose = Msg.CloseMenu
  )(
    MenubarItem(onClick = Some(Msg.NewFile))(text("New")),
    MenubarItem(onClick = Some(Msg.OpenFile))(text("Open")),
    MenubarSeparator(),
    MenubarItem(onClick = Some(Msg.SaveFile))(text("Save"), MenubarShortcut()(text("⌘S")))
  ),
  MenubarMenu(
    key = "edit",
    label = "Edit",
    isOpen = m.openMenu.contains("edit"),
    onToggle = Msg.OpenMenu("edit"),
    onClose = Msg.CloseMenu
  )(
    MenubarItem(onClick = Some(Msg.Undo))(text("Undo")),
    MenubarItem(onClick = Some(Msg.Redo))(text("Redo"))
  )
)
```

Subscription wiring the ← / → arrow keys to cycle between menus when one is already open. Pass
the ordered list of menu keys (left-to-right in the bar) and the currently-open one; the sub
dispatches `onOpen(prevKey)` / `onOpen(nextKey)` on Left/Right. Returns `Sub.None` when no menu
is open so the keydown listener doesn't fire while the user is typing elsewhere.

```scala
def subscriptions(m: Model): Sub[IO, Msg] =
  MenubarNav.arrowSub(
    keys = List("file", "edit", "view"),
    openKey = m.openMenu,
    onOpen = Msg.OpenMenu(_)
  )
```
