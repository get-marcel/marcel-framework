# Tabs

Public API: `TabsListVariant`, `Tabs`, `TabsList`, `TabsTrigger`, `TabsContent`.

Source of truth: `framework/js/ui/Tabs.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn Tabs (v4 — new-york-v4 registry, fetched 2026-05-13). State (currently active tab) is
external. The tab key type is generic — define an `enum TabKey` and pass cases to make typos
compile errors.

```scala
enum TabKey:
  case Account, Password

case class Model(tab: TabKey = TabKey.Account)

Tabs()(
  TabsList()(
    TabsTrigger(
      value = TabKey.Account,
      active = m.tab,
      onClick = Some(Msg.SelectTab(TabKey.Account))
    )(text("Account")),
    TabsTrigger(
      value = TabKey.Password,
      active = m.tab,
      onClick = Some(Msg.SelectTab(TabKey.Password))
    )(text("Password"))
  ),
  m.tab match
    case TabKey.Account => TabsContent()(text("Account body."))
    case TabKey.Password => TabsContent()(text("Password body."))
)
```
