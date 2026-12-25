package marcel.ui

/** Cardinal direction shared by Sheet (slide-in side), Tooltip (anchor side), HoverCard (anchor
  * side), and any future component that needs Top/Right/Bottom/Left positioning. Replaces the
  * per-component duplicates `SheetSide` / `TooltipSide` / `HoverCardSide` (all of which had the
  * same shape).
  *
  * Toaster is intentionally NOT covered here — it uses corners + center (`TopLeft`/`TopCenter`/...)
  * which is a different shape; `ToasterSide` stays its own enum.
  */
enum Side:
  case Top, Right, Bottom, Left

  /** Lower-case wire name, used for `data-side="..."` on Sheet etc. */
  def wire: String = this match
    case Side.Top => "top"
    case Side.Right => "right"
    case Side.Bottom => "bottom"
    case Side.Left => "left"
