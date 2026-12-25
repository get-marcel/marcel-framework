package marcel.ui

import cats.effect.IO
import marcel.interop.{ElementCommand, ElementPort}
import marcel.ui.Internal.{boolAttr, nonEmptyAttr}
import tyrian.*
import tyrian.Html
import tyrian.Html.*

/** shadcn InputOTP (v4 — new-york-v4 registry, fetched 2026-05-13).
  *
  * Architecture difference from upstream: shadcn wraps the `input-otp` React lib which renders one
  * hidden `<input>` + N visual slot `<div>`s with focus management, auto-advance, paste handling
  * via JS. We hand-roll N adjacent native `<input maxlength="1">` slots; the page tracks the value
  * as a `String` and computes the next state from each slot's `onInput`.
  *
  * Trade-offs (defer until a real auth flow demands them):
  *   - **No auto-advance focus**: user must tab between slots after typing. To auto-advance, the
  *     page returns `PageEffect.Run(InputOTPFocus.focusSlot(prefix, i + 1))` from the update that
  *     handles a slot's input (example on `InputOTPFocus.focusSlot`).
  *   - **No paste-spreading**: each slot is `maxlength="1"`, so pasting "123456" into slot 0 keeps
  *     only its first character.
  *   - **No fake caret animation**: the `animate-caret-blink` class shadcn uses requires a Tailwind
  *     plugin we don't ship. Native input cursor is fine.
  *
  * ```scala
  * // Model:
  * case class Model(code: String = "")
  *
  * // Msg:
  * enum Msg:
  *   case OtpInput(i: Int, c: String)
  *
  * // update:
  * case Msg.OtpInput(i, c) =>
  *   val ch = c.headOption.filter(_.isLetterOrDigit).map(_.toString).getOrElse("")
  *   val cur = m.code.padTo(6, ' ').toCharArray
  *   cur(i) = ch.headOption.getOrElse(' ')
  *   val next = cur.mkString.replaceAll(" +$", "")
  *   (m.copy(code = next), PageEffect.None)
  *
  * // view:
  * InputOTP(
  *   value = m.code,
  *   length = 6,
  *   onSlotInput = Some((i, c) => Msg.OtpInput(i, c)),
  *   elemIdPrefix = "verify"
  * )
  * ```
  */
object InputOTP:
  def apply[M](
      value: String,
      length: Int = 6,
      onSlotInput: Option[(Int, String) => M] = None,
      elemIdPrefix: String = "",
      disabled: Boolean = false,
      ariaInvalid: Boolean = false,
      activeIndex: Option[Int] = None,
      cls: String = "",
      attrs: List[Attr[M]] = Nil
  ): Html[M] =
    val containerCls = s"flex items-center gap-2 ${if disabled then "opacity-50" else ""} $cls"
    val padded = value.padTo(length, ' ').toCharArray
    div(
      (List[Attr[M]](
        _class := ClassNames(containerCls),
        attribute("data-slot", "input-otp")
      ) ++ attrs)*
    )(
      InputOTPGroup()(
        (0 until length).map { i =>
          val ch = padded(i) match
            case ' ' => ""
            case c => c.toString
          InputOTPSlot(
            index = i,
            char = ch,
            active = activeIndex.contains(i),
            ariaInvalid = ariaInvalid,
            disabled = disabled,
            elemId = if elemIdPrefix.nonEmpty then s"$elemIdPrefix-$i" else "",
            onInput = onSlotInput.map(f => (s: String) => f(i, s))
          )
        }*
      )
    )

/** Groups slots into a single visual run — shadcn renders the bordered-segment look only inside a
  * `InputOTPGroup`; split with `InputOTPSeparator` to break runs (e.g. `XXX-XXX` style).
  */
object InputOTPGroup:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil)(
      slots: Elem[M]*
  ): Html[M] =
    val classes = s"flex items-center $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "input-otp-group")
      ) ++ attrs)*
    )(slots*)

/** A single slot. shadcn renders this as a `<div>` overlaying a hidden input; we render the input
  * itself with the slot styling so keystrokes go straight to the right place.
  */
object InputOTPSlot:
  private val base =
    "relative flex h-9 w-9 items-center justify-center border-y border-r border-input " +
      "bg-transparent text-center text-body shadow-xs transition-all outline-none " +
      "first:rounded-l-md first:border-l last:rounded-r-md " +
      "aria-invalid:border-destructive " +
      "data-[active=true]:z-10 data-[active=true]:border-ring " +
      "data-[active=true]:ring-[3px] data-[active=true]:ring-ring/50 " +
      "data-[active=true]:aria-invalid:border-destructive " +
      "data-[active=true]:aria-invalid:ring-destructive/20 " +
      "dark:bg-input/30 dark:data-[active=true]:aria-invalid:ring-destructive/40 " +
      "disabled:pointer-events-none disabled:cursor-not-allowed disabled:opacity-50"

  def apply[M](
      index: Int,
      char: String = "",
      active: Boolean = false,
      ariaInvalid: Boolean = false,
      disabled: Boolean = false,
      elemId: String = "",
      onInput: Option[String => M] = None,
      cls: String = ""
  ): Html[M] =
    val classes = s"$base $cls"
    val built: List[Attr[M]] =
      List(
        _class := ClassNames(classes),
        `type` := "text",
        attribute("data-slot", "input-otp-slot"),
        attribute("data-index", index.toString),
        attribute("inputmode", "numeric"),
        attribute("maxlength", "1"),
        attribute("autocomplete", if index == 0 then "one-time-code" else "off"),
        Html.value := char
      ) ++
        boolAttr(active, "data-active", "true") ++
        boolAttr(ariaInvalid, "aria-invalid", "true") ++
        boolAttr(disabled, "disabled") ++
        nonEmptyAttr(elemId)(id := _) ++
        onInput.toList.map(f => Html.onInput(f))
    input(built*)

object InputOTPSeparator:
  def apply[M](cls: String = "", attrs: List[Attr[M]] = Nil): Html[M] =
    val classes = s"flex items-center px-1 text-muted-foreground $cls"
    div(
      (List[Attr[M]](
        _class := ClassNames(classes),
        attribute("data-slot", "input-otp-separator"),
        attribute("role", "separator")
      ) ++ attrs)*
    )(text("–"))

/** Helpers for the OTP focus-management and paste-spread patterns; the OTP component itself stays
  * pure markup.
  */
object InputOTPFocus:

  /** Focus the slot at `(elemIdPrefix-index)`, right after a slot fires `onSlotInput`. Named here
    * because the id shape is the component's; the focusing is `ElementPort`'s.
    *
    * ```scala
    * case Msg.OtpInput(i, c) =>
    *   val nextValue = applyChar(m.code, i, c)
    *   val nextFocus =
    *     if c.nonEmpty && i + 1 < 6 then PageEffect.Run(InputOTPFocus.focusSlot("verify", i + 1))
    *     else PageEffect.None
    *   (m.copy(code = nextValue), nextFocus)
    * ```
    */
  def focusSlot(elemIdPrefix: String, index: Int): Cmd[IO, Nothing] =
    ElementPort.run(ElementCommand.Focus(s"$elemIdPrefix-$index"))

  /** Spreads a string across slots starting at `fromIndex`: one `(index, character)` pair per slot,
    * up to `maxLength`. `InputOTP` slots are `maxlength="1"`, so a paste into a slot delivers only
    * its first character; this helper serves text the page obtained another way, such as
    * `ClipboardPort.request(ClipboardCommand.Read)` from a "Paste code" button.
    *
    * Filters out non-printable chars but keeps digits + letters (so OTPs and recovery codes both
    * work). For digits-only flows, post-filter the result.
    */
  def spreadPaste(
      pasted: String,
      fromIndex: Int,
      maxLength: Int
  ): List[(Int, String)] =
    val cleaned = pasted.filter(c => c.isLetterOrDigit).take(maxLength - fromIndex)
    cleaned.zipWithIndex.toList.map { case (c, n) => (fromIndex + n, c.toString) }
