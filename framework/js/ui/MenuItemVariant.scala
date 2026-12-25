package marcel.ui

/** Shared variant enum for menu-item-style components: `DropdownMenuItem`, `MenubarItem`, and any
  * future menu primitive. Replaces the per-component duplicates (`DropdownMenuItemVariant` /
  * `MenubarItemVariant`) which had the same shape.
  *
  * `Destructive` triggers the red-tinted styling via `data-variant="destructive"` selectors in the
  * component class strings (`data-[variant=destructive]:text-destructive` etc.).
  */
enum MenuItemVariant:
  case Default, Destructive

  def wire: String = this match
    case MenuItemVariant.Default => "default"
    case MenuItemVariant.Destructive => "destructive"
