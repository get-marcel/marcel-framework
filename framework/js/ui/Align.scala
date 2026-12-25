package marcel.ui

/** Horizontal alignment of a popover-style menu relative to its trigger. Used by `DropdownMenu`,
  * `Popover`, and similar — picks which edge of the menu aligns with which edge of the trigger.
  *
  *   - `Start` — menu's left edge aligns with trigger's left edge (`left-0`). Common when the
  *     trigger is on the left side of the viewport.
  *   - `End` — menu's right edge aligns with trigger's right edge (`right-0`). Common when the
  *     trigger is on the right side (action button at the end of a row).
  *   - `Center` — menu centered on the trigger (`left-1/2 -translate-x-1/2`).
  *
  * No auto-flip: pages pick the alignment that suits their layout. For a true Floating-UI-style
  * collision-aware flip, see the JS recipe in `DialogShell`'s docstring — runs inside `Cmd` after
  * measuring the trigger via `getBoundingClientRect`.
  */
enum Align:
  case Start, Center, End

  def wire: String = this match
    case Align.Start => "start"
    case Align.Center => "center"
    case Align.End => "end"

  def positionClasses: String = this match
    case Align.Start => "left-0"
    case Align.Center => "left-1/2 -translate-x-1/2"
    case Align.End => "right-0"
