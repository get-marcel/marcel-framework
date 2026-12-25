# Avatar

Public API: `AvatarSize`, `Avatar`, `AvatarImage`, `AvatarFallback`.

Source of truth: `framework/js/ui/Avatar.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn Avatar (v4 — new-york-v4 registry, fetched 2026-05-13). Adds a `size` prop (Default =
size-8, Sm = size-6, Lg = size-10) matching upstream's `data-[size=*]:size-*` variants. shadcn's
`data-state="loaded"|"error"` (Radix's image-load tracker) doesn't apply here — render only
`AvatarImage` if you have a known-good URL, only `AvatarFallback` otherwise.

```scala
Avatar()(
  profile.avatar.fold(AvatarFallback()(text("AL")))(file =>
    AvatarImage(src = file.url, alt = "Alice")
  )
)

Avatar(size = AvatarSize.Lg)(AvatarFallback()(text("JD")))
```
