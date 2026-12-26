# InputOTP

Public API: `InputOTP`, `InputOTPGroup`, `InputOTPSlot`, `InputOTPSeparator`, `InputOTPFocus`.

Source of truth: `framework/js/ui/InputOTP.scala`. For exact signatures, read the source; this card deliberately does not duplicate them.

## Source-backed usage

shadcn InputOTP (v4 — new-york-v4 registry, fetched 2026-05-13).

Architecture difference from upstream: shadcn wraps the `input-otp` React lib which renders one
hidden `<input>` + N visual slot `<div>`s with focus management, auto-advance, paste handling
via JS. We hand-roll N adjacent native `<input maxlength="1">` slots; the page tracks the value
as a `String` and computes the next state from each slot's `onInput`.

Trade-offs (defer until a real auth flow demands them):
  - **No auto-advance focus**: user must tab between slots after typing. To auto-advance, the
    page returns `PageEffect.Run(InputOTPFocus.focusSlot(prefix, i + 1))` from the update that
    handles a slot's input (example on `InputOTPFocus.focusSlot`).
  - **No paste-spreading**: each slot is `maxlength="1"`, so pasting "123456" into slot 0 keeps
    only its first character.
  - **No fake caret animation**: the `animate-caret-blink` class shadcn uses requires a Tailwind
    plugin we don't ship. Native input cursor is fine.

```scala
// Model:
case class Model(code: String = "")

// Msg:
enum Msg:
  case OtpInput(i: Int, c: String)

// update:
case Msg.OtpInput(i, c) =>
  val ch = c.headOption.filter(_.isLetterOrDigit).map(_.toString).getOrElse("")
  val cur = m.code.padTo(6, ' ').toCharArray
  cur(i) = ch.headOption.getOrElse(' ')
  val next = cur.mkString.replaceAll(" +$", "")
  (m.copy(code = next), PageEffect.None)

// view:
InputOTP(
  value = m.code,
  length = 6,
  onSlotInput = Some((i, c) => Msg.OtpInput(i, c)),
  elemIdPrefix = "verify"
)
```

Focus the slot at `(elemIdPrefix-index)`, right after a slot fires `onSlotInput`. Named here
because the id shape is the component's; the focusing is `ElementPort`'s.

```scala
case Msg.OtpInput(i, c) =>
  val nextValue = applyChar(m.code, i, c)
  val nextFocus =
    if c.nonEmpty && i + 1 < 6 then PageEffect.Run(InputOTPFocus.focusSlot("verify", i + 1))
    else PageEffect.None
  (m.copy(code = nextValue), nextFocus)
```
