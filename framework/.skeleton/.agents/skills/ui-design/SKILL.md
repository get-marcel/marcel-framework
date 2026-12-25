---
name: "ui-design"
description: "Use for UI and visual work: theme, palette, dark mode, fonts, typography, layout, responsive behavior, interaction states, empty states, and design polish. Explains the theme tokens, styling rules, and the framework-managed files that must not be edited."
---

# ui-design

Every Marcel UI should feel intentional, readable, responsive, and complete.
Use the components in `marcel.ui.*` before hand-rolling controls; route to the
`ui-kit` skill for component selection and examples.

## File ownership — read this before editing

| File | Owner | What belongs there |
|---|---|---|
| `app.css.src` | App | Theme token values, type roles, font-family and shadow variables, keyframes; the shipped `animate-*` enter utilities |
| `web/index.html` | App | Title/metadata, `<html>` theme or dark-mode attributes, external font links |
| `js/**/*.scala` | App | Tyrian markup, component variants, responsive layout, interaction classes |
| `tailwind.config.js` | Framework | Token-to-utility mapping and scan paths — **never edit** |
| `web/theme-presets.css` | App | Stock presets copied from the skeleton; the active preset's block outranks `app.css.src` (see Theme workflow) |

Every build (the Atelier's) compiles `app.css.src` into the served `app.css`, a
build output outside `web/`, and overwrites `tailwind.config.js`. A theme change
made in a framework-owned file is lost. The app-owned variables in
`app.css.src` are the stable customization surface.

Styling lives in the views: semantic utilities on the Scala markup and
`marcel.ui` variants. `app.css.src` takes no app-specific selectors or rules;
its only rules are the framework's `animate-*` enter utilities. Nothing
restyles `marcel.ui` internals (`[data-slot=...]`); pass layout or
deliberate-variant classes through `cls` (see `ui-kit`). Apply a keyframe
from `app.css.src` in the view with a literal class such as
`motion-safe:animate-[card-in_200ms_ease-out]`.

## What each token is for

| Token | Utilities | Use for |
|---|---|---|
| `background`, `foreground` | `bg-background`, `text-foreground` | Page surface and body text |
| `card` | `bg-card`, `text-card-foreground` | Raised content: cards, panels, list items |
| `popover` | `bg-popover`, `text-popover-foreground` | Floating layers: menus, popovers, dialogs |
| `primary` | `bg-primary`, `text-primary-foreground` | The main action and the selected state |
| `secondary` | `bg-secondary`, `text-secondary-foreground` | Lower-emphasis actions and fills |
| `muted` | `bg-muted` | Recessed surface or subdued fill; text on it is `text-foreground` |
| `muted-foreground` | `text-muted-foreground` | Secondary text: descriptions, metadata, captions |
| `accent` | `bg-accent`, `text-accent-foreground` | Hover and highlighted items |
| `destructive` | `bg-destructive`, `text-destructive`, `text-destructive-foreground` | Delete actions, errors, failed states |
| `success`, `warning`, `info` | `bg-success`, `text-success`, `text-success-foreground`, ... | Done, pending or at-risk, and in-progress or informational states |
| `border`, `input`, `ring` | `border-border`, `border-input`, `ring-ring` | Dividers, form-control borders, focus ring |
| `sidebar-*` | `bg-sidebar`, `text-sidebar-foreground`, `bg-sidebar-accent`, ... | The `marcel.ui` sidebar; retune it with the palette |

Map every state or feedback color to its token: done → `success`, pending or
at-risk → `warning`, in progress or sent → `info`, failed → `destructive`. Use
`bg-success text-success-foreground` for a solid fill, `text-success` on
`bg-background` or `bg-card`, `bg-success/10 text-success` for a tint, and
`StatusDot` for a dot.

When a design needs a color the table lacks, such as one per lane, add a
named token to `app.css.src` as an HSL triple in both `:root` and
`.dark`, and use it through a utility: `bg-[hsl(var(--lane-urgent))]`. Every
color reaches a view as a token; a literal color in a view or CSS rule
bypasses the theme and dark mode. Map each status (or lane) value to a
complete class literal in a `match`; Tailwind keeps only class names it finds
whole in the source.

## Theme workflow

1. Pick a visual tone that matches the domain: calm, serious, editorial,
   playful, or another explicit direction.
2. Inspect `app.css.src`, or the active preset's block. Set `--primary`,
   foreground/background pairs, `--radius`, `--shadow-soft`, and
   `--shadow-lift` there. Keep color tokens as HSL triples because the
   framework maps them through `hsl(var(--token))`.
3. Pick a font pairing and, when the tone needs it, retune the type roles;
   see Typography.
4. Use semantic utilities in Scala (`bg-primary`, `text-muted-foreground`,
   `text-title`, `shadow-soft`) instead of raw colors or repeated styles.
5. Verify both narrow and wide layouts, focus visibility, empty states, and
   the selected light/dark theme.

To use a stock theme, set `data-theme="stone|blue|red|green|violet"` on the
`<html>` element. A preset's `:root[data-theme]` and `.dark[data-theme]` blocks
outrank `app.css.src`, so retune an active preset in its block in
`web/theme-presets.css`, or drop `data-theme` and set the values in
`app.css.src`. To make dark mode the default, add `class="dark"` to `<html>`.

## Design rules

- Establish clear hierarchy: one obvious page title, quieter supporting text,
  and a primary action that is visually distinct. Hierarchy comes from the
  type roles; the quietest text is `text-muted-foreground`, never a paler gray.
- Text reaches at least 4.5:1 contrast against its background in both
  themes. The skeleton's stock values pass for the token pairs. When you
  retune a color in `app.css.src` or `web/theme-presets.css`, keep these at
  4.5:1 in light and dark: `foreground` on `background`, each `X-foreground`
  on `X`, `muted-foreground` on `muted`; `primary`, `muted-foreground`,
  `destructive`, `success`, `warning`, and `info` as text on `background` and
  `card`; and each of those four status colors as text on its own `/10` tint
  over `background` and `card`.
- Give content room: use centered `max-w-*` containers, responsive padding,
  and Tailwind's 4px spacing scale (`gap-2/3/4/6/8`, `p-4/6`). Surfaces use
  the theme radius (`rounded-sm/md/lg`) and pills and avatars `rounded-full`;
  never an arbitrary `rounded-[…]`.
- Prefer `marcel.ui.Button`, `Input`, `Card`, `Badge`, `Alert`, `EmptyState`, and related
  components. They already implement coherent variants and interaction states.
  Navigation that looks like a button is `ButtonLink`, not a styled `Link`.
- Every custom interactive element needs hover, active, focus-visible, and
  disabled states. Never remove the focus ring without replacing it.
- Empty results need a helpful title, explanation, and next action when one is
  available. A bare “No data” or permanent loading placeholder is incomplete.
- Use responsive grids and `md:`/`lg:` variants. Desktop-first requirements do
  not excuse a broken narrow viewport.
- Keep animation subtle and respect reduced motion. Prefer the skeleton's
  existing enter-animation utilities.
- Associate every form label with its control.

## Typography

Each type role sets size, line height, weight, and tracking together;
`text-display` and `text-title` also set the display family. Give every
piece of text exactly one role and add only a color token. Headings, labels,
and whole elements take their weight from their role; `font-semibold` is
only for a word or phrase emphasized inside role'd text, such as a `strong`.

| Role | Size / line height, weight | Use for |
|---|---|---|
| `text-display` | 30/36px, 700 | The single hero heading of a landing or dashboard |
| `text-title` | 24/32px, 600 | Page title |
| `text-section` | 18/28px, 600 | Section, card, and dialog headings |
| `text-body` | 14/20px, 400 | Paragraphs, table cells, values |
| `text-label` | 14/20px, 500 | Form labels, column headers, navigation, buttons |
| `text-caption` | 12/16px, 400 | Metadata, timestamps, helper text, badges |

- `text-caption` is the smallest text in the app: 12px.
- Text with a role takes no other size: no arbitrary `text-[…]` and no
  `text-xs` … `text-9xl`.
- Text outside `text-display` and `text-title` inherits `font-sans` from
  `<body>`; code and IDs take `font-mono`.
- Change typography only in `app.css.src`, through the role variables
  (`--text-<role>`, `--text-<role>--line-height`, `--text-<role>--font-weight`,
  `--text-<role>--letter-spacing`) and the three family variables
  (`--font-sans`, `--font-display`, `--font-mono`). Every view follows.

Pick one font pairing and set its link in `web/index.html` and its families
in `app.css.src`. `--font-mono` stays the system monospace stack.

| Tone | `--font-display` / `--font-sans` | Google Fonts `family=` query |
|---|---|---|
| Friendly (default) | `"Bricolage Grotesque", "Inter", ui-sans-serif, sans-serif` / `"Inter", ui-sans-serif, system-ui, sans-serif` | `Bricolage+Grotesque:opsz,wght@12..96,600;12..96,700&family=Inter:wght@400;500;600;700` |
| Neutral, dense | `var(--font-sans)` / `"Inter", ui-sans-serif, system-ui, sans-serif` | `Inter:wght@400;500;600;700` |
| Editorial | `"Fraunces", Georgia, serif` / `"Inter", ui-sans-serif, system-ui, sans-serif` | `Fraunces:opsz,wght@9..144,600;9..144,700&family=Inter:wght@400;500;600;700` |
| Warm, consumer | `var(--font-sans)` / `"Plus Jakarta Sans", ui-sans-serif, system-ui, sans-serif` | `Plus+Jakarta+Sans:wght@400;500;600;700` |
| System, no web font | `var(--font-sans)` / `ui-sans-serif, system-ui, sans-serif` | none; remove the link |

## Minimum accessibility

Beyond static contrast and labels, the interactive states must be reachable
by assistive tech, not just painted. `marcel.ui.*`/`FormUi` already do this —
the gap appears only in hand-rolled markup. The floor (full detail and code in
the `frontend-tyrian` skill's "Minimum accessibility" section):

- Error messages carry `role="alert"` so they are announced; a field with an
  error sets `aria-invalid` + `aria-describedby`.
- A button that runs an async command reflects the pending state — disabled +
  `aria-busy` — not just a spinner.
- Selection state (chosen toggle/tab/option) is exposed via
  `aria-pressed`/`aria-selected`/`aria-current`, not color alone.
- Every control has an accessible name (label or `aria-label` for icon-only
  buttons); anything clickable is a real `button`/`a`, keyboard-operable.

This is a floor, not a full audit — no automated a11y test suite is required.

## Semantic visual encodings

When the request uses layout or appearance to communicate domain information,
treat that mapping as behavior, not decoration. Before writing the view, make
each requested mapping explicit and implement it from the corresponding data.
Common examples are:

- entity or owner → group, lane, or column;
- date or time → horizontal or vertical position;
- duration or magnitude → width, height, or another proportional size;
- category, service, or status → a stable color, shape, or badge variant.

Do not replace these mappings with a generic card list merely because it shows
the same text. Verify that different source values produce visibly different
results and that the mapping stays stable across rerenders. Use color together
with text or another cue when color alone would be inaccessible.

## Compiled Tyrian exemplars

These examples are deliberately small and are compiled by the repository's
guidance checks. Each literal a person reads stands for a `shared/Copy.scala`
definition rendered through `t`, as the `i18n` skill shows.

<!-- compile-check-js -->
```scala
object UiEmptyStateExample:
  def view[M](onCreate: M): Html[M] =
    EmptyState(
      icon = Some(text("📋")),
      title = "No projects yet",
      description = Some(text("Create the first project to get started.")),
      action = Some(Button(onClick = Some(onCreate))(text("New project")))
    )
```

<!-- compile-check-js -->
```scala
object UiResponsiveCardExample:
  def view[M]: Html[M] =
    section(_class := "mx-auto grid max-w-6xl gap-6 px-6 py-10 md:grid-cols-2")(
      article(_class := "rounded-lg border border-border bg-card p-6 shadow-soft transition hover:shadow-lift")(
        h2(_class := "text-title text-card-foreground")(
          text("Weekly overview")
        ),
        p(_class := "mt-2 text-body text-muted-foreground")(
          text("See the work that needs attention today.")
        )
      )
    )
```

## Failure example: a hand-rolled stylesheet

This view styles itself through app classes, and `app.css.src` paints them
with literal colors at 8–11px and about 2:1 contrast:

<!-- compile-check-js -->
```scala
object UiHandRolledColumnExample:
  def view[M]: Html[M] =
    section(_class := "kanban-column")(
      div(_class := "column-empty")(
        h3()(text("No cards yet")),
        p()(text("Move a card here when work starts."))
      ),
      p(_class := "delivery-note")(text("Delivered on Monday"))
    )
```

```css
.kanban-column { background: #edf0f6; }
.column-empty h3 { color: #99a6bb; font-size: 11px; }
.column-empty p { color: #b1bccd; font-size: 10px; }
.delivery-note { font-size: 8px; color: #a4aebe; }
```

The same view on the theme, with no app CSS; every text has a role and every
text pair passes 4.5:1:

<!-- compile-check-js -->
```scala
object UiKanbanColumnExample:
  def view[M]: Html[M] =
    section(_class := "flex flex-col gap-3 rounded-lg border border-border bg-card p-4")(
      EmptyState(
        title = "No cards yet",
        description = Some(text("Move a card here when work starts."))
      ),
      p(_class := "text-caption text-muted-foreground")(text("Delivered on Monday"))
    )
```

## Avoid

- Editing `tailwind.config.js`.
- Inline `<script>` or inline Tailwind configuration in `web/index.html`; the
  Content Security Policy blocks inline scripts.
- Palette choices on autopilot, or default-browser controls beside designed
  components.
- Layouts glued to the viewport edge, unlabeled inputs, invisible focus, or
  empty states with no path forward.
