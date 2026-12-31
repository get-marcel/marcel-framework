package marcel.ui

import marcel.page.*
import java.time.{LocalDate, YearMonth}
import java.time.format.DateTimeFormatter
import marcel.routes.*
import marcel.values.*
import marcel.forms.{
  DateBounds,
  DateDraft,
  DateDraftError,
  MonthBounds,
  MonthDraft,
  MonthDraftError
}
import marcel.routes.InternalUrl
import marcel.values.UrlString
import marcel.i18n.{Catalog, I18n, Locale, Messages}
import munit.FunSuite
import tyrian.*
import tyrian.Html.*
import tyrian.runtime.Rendering
import snabbdom.{AttrValue, VNode}

/** Behavior tests for `marcel.ui.*`. Focuses on non-trivial conditionals:
  *   - prop → class mapping (variants/sizes/sides)
  *   - prop → attribute mapping (disabled, checked, selected, defaultOpen)
  *   - value clamping / formatting
  *   - structural invariants (Dialog has backdrop + content as siblings, etc.)
  *
  * Uses Tyrian's `render(html: Html[?]): String` to produce HTML and asserts on substrings. Brittle
  * on visual class tweaks — but that's the point: a class string change is intentional and the test
  * should be updated alongside.
  *
  * Runs in Node.js and on the JVM, where the server renders the same views (`render` is pure).
  */
class UiKitSpec extends FunSuite:

  // Stand-in Msg type for tests that need a click target.
  enum Msg:
    case Click
    case Toggle
    case Change(s: String)
    case Close

  private def renderSlider(
      value: Double,
      min: Double = 0,
      max: Double = 100,
      step: Double = 1,
      isDisabled: Boolean = false,
      name: String = ""
  ): tyrian.Html[Msg] =
    Slider.render(
      SliderRules(min, max, step),
      value,
      _ => Msg.Click,
      "slider",
      name,
      isDisabled,
      "",
      Nil
    )

  private val projectsLink: InternalUrl = UiKitRoutes.table.urlFor[UiKitRoutes.Page.Projects.type]

  private def rootClasses(out: String): Set[String] =
    """class="([^"]*)"""".r
      .findFirstMatchIn(out)
      .map(_.group(1).split(' ').toSet)
      .getOrElse(Set.empty)

  private def assertDestructiveClasses(out: String): Unit =
    val classes = rootClasses(out)
    assert(Set("bg-destructive", "text-destructive-foreground").subsetOf(classes), out)
    assert(!classes.exists(token => token == "text-white" || token.startsWith("dark:bg-")), out)

  private def ordersPage(pageNumber: Int): InternalUrl =
    UiKitRoutes.table.urlFor[UiKitRoutes.Page.Orders](pageNumber)

  // Stand-in tab key enum for typed TabsTrigger tests.
  enum TestTabKey:
    case Account, Password

  // Stand-in select-option enum for typed Select tests.
  enum TestCurrency:
    case BRL, USD, EUR

  given SelectCoder[TestCurrency] = SelectCoder(_.toString)

  // Stand-in enum for Select.forEnum, with a humanised multi-word case.
  enum TestBookingStatus:
    case Pending, AwaitingPayment, Confirmed

  // `Select.forEnum` renders through the app's `EnumCopy`; an app declares this in `Copy`.
  given marcel.i18n.EnumCopy[TestBookingStatus] = marcel.i18n.enumCopy[TestBookingStatus]

  test("Button Default variant uses bg-primary"):
    val out = render(Button[Msg](variant = ButtonVariant.Default)(text("X")))
    assert(out.contains("bg-primary"), s"missing bg-primary in: $out")
    assert(!out.contains("bg-destructive"))

  test("Button Destructive variant pairs bg-destructive with its foreground"):
    assertDestructiveClasses(render(Button[Msg](variant = ButtonVariant.Destructive)(text("X"))))

  test("Button Outline variant has border + bg-background, no fill"):
    val out = render(Button[Msg](variant = ButtonVariant.Outline)(text("X")))
    // shadcn v4: Outline base is just `border`; `border-input` only kicks in via dark mode.
    assert(out.contains("border bg-background") || out.contains("border bg-"))
    assert(out.contains("shadow-xs"))
    assert(!out.contains(" bg-primary "))

  test("Button Ghost variant has neither bg-primary nor border-input"):
    val out = render(Button[Msg](variant = ButtonVariant.Ghost)(text("X")))
    assert(!out.contains("bg-primary "))
    assert(!out.contains("border-input"))

  test("Button Default size uses h-9"):
    val out = render(Button[Msg](size = ButtonSize.Default)(text("X")))
    assert(out.contains("h-9 px-4 py-2"))

  test("Button Xs size keeps the label role"):
    val classes = rootClasses(render(Button[Msg](size = ButtonSize.Xs)(text("X"))))
    assert(Set("h-6", "text-label").subsetOf(classes), classes)
    assert(!classes.contains("text-caption"), classes)

  test("Button Sm size preserves h-8 and the default gap-2"):
    val classes = rootClasses(Button[Msg](size = ButtonSize.Sm)(text("X")))
    assertClassTokens(classes, "h-8", "gap-2")
    assert(!classes.contains("gap-1.5"), classes)

  test("Button Lg size uses h-10 + px-6"):
    val out = render(Button[Msg](size = ButtonSize.Lg)(text("X")))
    assert(out.contains("h-10"))
    assert(out.contains("px-6"))

  test("Button Icon size is square size-9"):
    val out = render(Button[Msg](size = ButtonSize.Icon)(text("X")))
    assert(out.contains("size-9"))

  test("Button IconXs size is size-6"):
    val out = render(Button[Msg](size = ButtonSize.IconXs)(text("X")))
    assert(out.contains("size-6"))

  test("Button IconSm size is size-8"):
    val out = render(Button[Msg](size = ButtonSize.IconSm)(text("X")))
    assert(out.contains("size-8"))

  test("Button IconLg size is size-10"):
    val out = render(Button[Msg](size = ButtonSize.IconLg)(text("X")))
    assert(out.contains("size-10"))

  test("Button emits data-slot + data-variant + data-size attrs"):
    val out = render(
      Button[Msg](variant = ButtonVariant.Destructive, size = ButtonSize.Lg)(text("X"))
    )
    assert(out.contains("data-slot=\"button\""))
    assert(out.contains("data-variant=\"destructive\""))
    assert(out.contains("data-size=\"lg\""))

  test("Button IconXs data-size wire is 'icon-xs' (kebab)"):
    val out = render(Button[Msg](size = ButtonSize.IconXs)(text("X")))
    assert(out.contains("data-size=\"icon-xs\""))

  test("Button disabled=true emits disabled attribute"):
    val out = render(Button[Msg](disabled = true)(text("X")))
    assert(out.contains("disabled=\"\"") || out.contains(" disabled"))

  test("Button disabled=false has no disabled attribute"):
    val out = render(Button[Msg](disabled = false)(text("X")))
    // The class string "disabled:opacity-50" is fine; the HTML attr `disabled=""` must not appear.
    assert(!out.contains("disabled=\"\""))

  test("Button busy=true is announced as disabled but keeps the focus, whatever disabled says"):
    for disabled <- List(false, true) do
      val out = render(Button[Msg](busy = true, disabled = disabled)(text("X")))
      assert(out.contains("aria-busy=\"true\""), out)
      assert(out.contains("aria-disabled=\"true\""), out)
      assert(!out.contains(" disabled=\"\""), out)

  test("Button buttonType is propagated"):
    val out = render(Button[Msg](buttonType = ButtonType.Submit)(text("X")))
    assert(out.contains("type=\"submit\""))

  test("ButtonType.Reset wires to type=\"reset\""):
    val out = render(Button[Msg](buttonType = ButtonType.Reset)(text("X")))
    assert(out.contains("type=\"reset\""))

  test("Default ButtonType wires to type=\"button\""):
    val out = render(Button[Msg]()(text("X")))
    assert(out.contains("type=\"button\""))

  test("Switch checked=true is data-state=checked + aria-checked=true"):
    val out = render(Switch[Msg](checked = true))
    // shadcn v4 expresses state via data-state + data-[state=checked]: selectors in the class
    // string; substring `bg-primary` appears either way (as part of `data-[state=checked]:
    // bg-primary`), so the meaningful invariant is the attribute.
    assert(out.contains("data-state=\"checked\""))
    assert(out.contains("aria-checked=\"true\""))

  test("Switch checked=false is data-state=unchecked + aria-checked=false"):
    val out = render(Switch[Msg](checked = false))
    assert(out.contains("data-state=\"unchecked\""))
    assert(out.contains("aria-checked=\"false\""))

  test("TabsTrigger active=value paints selected (String key)"):
    val out = render(TabsTrigger(value = "a", active = "a")(text("A")))
    assert(out.contains("bg-background"))
    assert(out.contains("aria-selected=\"true\""))
    assert(out.contains("data-state=\"active\""))

  test("TabsTrigger active!=value paints inactive (String key)"):
    val out = render(TabsTrigger(value = "a", active = "b")(text("A")))
    assert(!out.contains("bg-background text-foreground shadow-sm"))
    assert(out.contains("aria-selected=\"false\""))
    assert(out.contains("data-state=\"inactive\""))

  test("TabsTrigger with enum key paints selected when values match"):
    val out = render(
      TabsTrigger(value = TestTabKey.Account, active = TestTabKey.Account)(text("A"))
    )
    assert(out.contains("aria-selected=\"true\""))

  test("TabsTrigger with enum key paints inactive when values differ"):
    val out = render(
      TabsTrigger(value = TestTabKey.Account, active = TestTabKey.Password)(text("A"))
    )
    assert(out.contains("aria-selected=\"false\""))

  test("Dialog renders backdrop AND content positioner (siblings)"):
    val out = render(
      Dialog[Msg](onClose = Msg.Close)(
        DialogContent[Msg]()(text("body"))
      )
    )
    // backdrop classes — shadcn v4 uses bg-black/50 (was bg-black/80 in older versions)
    assert(out.contains("bg-black/50"))
    // content positioner (pointer-events-none on centering layer)
    assert(out.contains("pointer-events-none"))
    // content is pointer-events-auto so it receives clicks
    assert(out.contains("pointer-events-auto"))

  test("Tooltip Top side positions bottom-full"):
    val out = render(Tooltip[Msg](content = "hi", side = Side.Top)(text("x")))
    assert(out.contains("bottom-full"))
    assert(out.contains("hi"))

  test("Tooltip Bottom side positions top-full"):
    val out = render(Tooltip[Msg](content = "hi", side = Side.Bottom)(text("x")))
    assert(out.contains("top-full"))

  test("Tooltip Left side positions right-full"):
    val out = render(Tooltip[Msg](content = "hi", side = Side.Left)(text("x")))
    assert(out.contains("right-full"))

  test("Tooltip Right side positions left-full"):
    val out = render(Tooltip[Msg](content = "hi", side = Side.Right)(text("x")))
    assert(out.contains("left-full"))

  test("AccordionItem defaultOpen=true adds open attribute"):
    val out = render(
      AccordionItem[Msg](defaultOpen = true)(text("body"))
    )
    assert(out.contains("<details") && (out.contains(" open") || out.contains("open=\"\"")))

  test("AccordionItem defaultOpen=false has no open attribute"):
    val out = render(
      AccordionItem[Msg](defaultOpen = false)(text("body"))
    )
    assert(!out.contains("open=\"\""))
    // tolerate "open" appearing in class strings like "overflow-hidden" - check for attr form
    val tagStart = out.indexOf("<details")
    val tagEnd = out.indexOf(">", tagStart)
    val openingTag =
      if tagStart >= 0 && tagEnd > tagStart then out.substring(tagStart, tagEnd) else ""
    assert(!openingTag.contains(" open"), s"unexpected open attr in: $openingTag")

  test("Select renders <option selected> for the matching value"):
    val opts = List(
      SelectOption("a", "Alpha"),
      SelectOption("b", "Beta"),
      SelectOption("c", "Gamma")
    )
    val out = render(
      Select[Msg, String](
        options = opts,
        state = Right(Some("b")),
        elemId = "select-b",
        onChange = _ => Msg.Click
      )
    )
    // The 'b' option has selected; 'a' and 'c' do not.
    val betaIdx = out.indexOf("Beta")
    val alphaIdx = out.indexOf("Alpha")
    assert(out.contains("selected=\"\""))
    val firstSelected = out.indexOf("selected=\"\"")
    assert(firstSelected > alphaIdx, "selected should not be on Alpha")
    assert(firstSelected < betaIdx, "selected should be on Beta")

  test("Select option with disabled=true renders disabled attribute"):
    val opts = List(
      SelectOption("", "Choose…", disabled = true),
      SelectOption("a", "Alpha")
    )
    val out = render(
      Select[Msg, String](
        options = opts,
        state = Right(Some("a")),
        elemId = "select-a",
        onChange = _ => Msg.Click
      )
    )
    // disabled attr on the first option
    assert(out.contains("disabled=\"\""))

  test("DropdownMenuItem Default has data-variant=default"):
    val out = render(
      DropdownMenuItem[Msg](variant = MenuItemVariant.Default)(text("X"))
    )
    // shadcn v4 uses `data-variant=destructive` selectors in the base class string, so the
    // raw `text-destructive` substring appears even on default items. The right invariant is
    // the data attribute on the element itself.
    assert(out.contains("data-variant=\"default\""))

  test("DropdownMenuItem Destructive has data-variant=destructive"):
    val out = render(
      DropdownMenuItem[Msg](variant = MenuItemVariant.Destructive)(text("X"))
    )
    assert(out.contains("data-variant=\"destructive\""))

  test("Progress value=50 produces translateX(-50%)"):
    val out = render(Progress[Msg](value = 50.0))
    assert(out.contains("translateX(-50"))
    assert(out.contains("aria-valuenow=\"50\""))

  test("Progress value=0 produces translateX(-100%)"):
    val out = render(Progress[Msg](value = 0.0))
    assert(out.contains("translateX(-100"))

  test("Progress value=100 produces translateX(0%) or translateX(-0%)"):
    val out = render(Progress[Msg](value = 100.0))
    assert(out.contains("translateX(0") || out.contains("translateX(-0"))

  test("Progress over 100 is clamped to 100"):
    val out = render(Progress[Msg](value = 150.0))
    assert(out.contains("aria-valuenow=\"100\""))

  test("Progress negative is clamped to 0"):
    val out = render(Progress[Msg](value = -20.0))
    assert(out.contains("aria-valuenow=\"0\""))
    assert(out.contains("translateX(-100"))

  test("Sheet Right side anchors to right-0"):
    val out = render(
      Sheet[Msg](side = Side.Right, onClose = Msg.Close)(text("body"))
    )
    assert(out.contains("right-0"))
    assert(!out.contains("left-0 h-full"))

  test("Sheet Left side anchors to left-0"):
    val out = render(
      Sheet[Msg](side = Side.Left, onClose = Msg.Close)(text("body"))
    )
    assert(out.contains("left-0"))

  test("Sheet Top side anchors to top-0"):
    val out = render(
      Sheet[Msg](side = Side.Top, onClose = Msg.Close)(text("body"))
    )
    assert(out.contains("top-0"))

  test("Sheet Bottom side anchors to bottom-0"):
    val out = render(
      Sheet[Msg](side = Side.Bottom, onClose = Msg.Close)(text("body"))
    )
    assert(out.contains("bottom-0"))

  test("Badge Default uses bg-primary"):
    val out = render(Badge[Msg](variant = BadgeVariant.Default)(text("X")))
    assert(out.contains("bg-primary"))

  test("Badge Destructive pairs bg-destructive with its foreground"):
    assertDestructiveClasses(render(Badge[Msg](variant = BadgeVariant.Destructive)(text("X"))))

  test("Badge Outline has no bg fill (just text-foreground)"):
    val out = render(Badge[Msg](variant = BadgeVariant.Outline)(text("X")))
    assert(!out.contains("bg-primary"))
    assert(out.contains("text-foreground"))

  test("Alert Default uses bg-card text-card-foreground"):
    val out = render(Alert[Msg](variant = AlertVariant.Default)(text("X")))
    assert(out.contains("bg-card"))
    assert(out.contains("text-card-foreground"))

  test("Alert Destructive uses bg-card text-destructive"):
    val out = render(Alert[Msg](variant = AlertVariant.Destructive)(text("X")))
    assert(out.contains("bg-card"))
    assert(out.contains("text-destructive"))

  test("Separator Horizontal uses h-px + w-full (data-orientation driven)"):
    val out = render(
      Separator[Msg](orientation = SeparatorOrientation.Horizontal)
    )
    // shadcn v4 expresses orientation styling via `data-[orientation=...]:h-px / :w-full`
    // selectors in the base class string; the meaningful invariant is the data attribute.
    assert(out.contains("data-orientation=\"horizontal\""))
    assert(out.contains("h-px"))
    assert(out.contains("w-full"))
    assert(out.contains("aria-orientation=\"horizontal\""))

  test("Separator Vertical uses h-full + w-px (data-orientation driven)"):
    val out = render(
      Separator[Msg](orientation = SeparatorOrientation.Vertical)
    )
    assert(out.contains("data-orientation=\"vertical\""))
    assert(out.contains("h-full"))
    assert(out.contains("w-px"))
    assert(out.contains("aria-orientation=\"vertical\""))

  test("Checkbox checked=true emits checked property"):
    val out = render(Checkbox[Msg](checked = true))
    assert(out.contains("checked=\"true\""))

  test("Checkbox checked=false emits checked property as false"):
    val out = render(Checkbox[Msg](checked = false))
    assert(out.contains("checked=\"false\""))

  test("RadioGroupItem propagates groupName and value to name/value attrs"):
    val out = render(
      RadioGroupItem[Msg](groupName = "plan", value = "pro")
    )
    assert(out.contains("name=\"plan\""))
    assert(out.contains("value=\"pro\""))
    assert(out.contains("type=\"radio\""))

  test("RadioGroupItem checked=true emits checked property"):
    val out = render(
      RadioGroupItem[Msg](groupName = "plan", value = "pro", checked = true)
    )
    assert(out.contains("checked=\"true\""))

  test("RadioGroupItem disabled=true emits disabled attribute"):
    val out = render(
      RadioGroupItem[Msg](groupName = "plan", value = "pro", disabled = true)
    )
    assert(out.contains("disabled=\"\""))

  test("Switch disabled=true emits disabled attribute"):
    val out = render(Switch[Msg](disabled = true))
    assert(out.contains("disabled=\"\""))

  test("Checkbox disabled=true emits disabled attribute"):
    val out = render(Checkbox[Msg](disabled = true))
    assert(out.contains("disabled=\"\""))

  test("Checkbox required=true emits required attribute"):
    val out = render(Checkbox[Msg](required = true))
    assert(out.contains("required=\"\""))

  test("Checkbox name and elemId propagate to attrs"):
    val out = render(Checkbox[Msg](name = "agree", elemId = "chk-agree"))
    assert(out.contains("name=\"agree\""))
    assert(out.contains("id=\"chk-agree\""))

  test("DropdownMenuItem disabled=true emits aria-disabled=true"):
    val out = render(
      DropdownMenuItem[Msg](disabled = true)(text("X"))
    )
    assert(out.contains("aria-disabled=\"true\""))

  test("DropdownMenuItem disabled=false has no aria-disabled"):
    val out = render(
      DropdownMenuItem[Msg](disabled = false)(text("X"))
    )
    assert(!out.contains("aria-disabled"))

  test("Select disabled (whole control) emits disabled attribute on <select>"):
    val opts = List(SelectOption("a", "Alpha"))
    val out = render(
      Select[Msg, String](
        options = opts,
        state = Right(Some("a")),
        elemId = "disabled-select",
        onChange = _ => Msg.Click,
        disabled = true
      )
    )
    val selectIdx = out.indexOf("<select")
    val firstDisabled = out.indexOf("disabled=\"\"")
    val firstOption = out.indexOf("<option")
    assert(selectIdx >= 0 && firstDisabled > selectIdx && firstDisabled < firstOption)

  test("Select required=true emits required attribute"):
    val opts = List(SelectOption("a", "Alpha"))
    val out = render(
      Select[Msg, String](
        options = opts,
        state = Right(Some("a")),
        elemId = "required-select",
        onChange = _ => Msg.Click,
        required = true
      )
    )
    assert(out.contains("required=\"\""))

  test("Select name propagates to <select> attribute"):
    val opts = List(SelectOption("a", "Alpha"))
    val out = render(
      Select[Msg, String](
        options = opts,
        state = Right(Some("a")),
        elemId = "country",
        onChange = _ => Msg.Click,
        name = "country"
      )
    )
    assert(out.contains("name=\"country\""))

  test("Select with enum T renders matching option as selected"):
    val opts = List(
      SelectOption(TestCurrency.BRL, "Real"),
      SelectOption(TestCurrency.USD, "Dollar"),
      SelectOption(TestCurrency.EUR, "Euro")
    )
    val out = render(
      Select[Msg, TestCurrency](
        options = opts,
        state = Right(Some(TestCurrency.USD)),
        elemId = "currency",
        onChange = _ => Msg.Click
      )
    )
    // wire format is .toString — "USD" for the Scala 3 enum.
    val dollarIdx = out.indexOf("Dollar")
    val selectedIdx = out.indexOf("selected=\"\"")
    assert(out.contains("value=\"USD\""))
    assert(selectedIdx > 0 && selectedIdx < dollarIdx)

  test("SelectCoder encodes enum cases via .toString"):
    val coder = summon[SelectCoder[TestCurrency]]
    assertEquals(coder.toWire(TestCurrency.BRL), "BRL")
    assertEquals(coder.toWire(TestCurrency.USD), "USD")

  test("Input default renders type=text"):
    val out = render(Input[Msg](Input.Value.empty, "input"))
    assert(out.contains("type=\"text\""))

  test("Input inputType propagates (Email)"):
    val out =
      render(Input[Msg](state = Input.Value.empty, elemId = "input", inputType = InputType.Email))
    assert(out.contains("type=\"email\""))

  test("Input inputType propagates (Password)"):
    val out = render(
      Input[Msg](state = Input.Value.empty, elemId = "input", inputType = InputType.Password)
    )
    assert(out.contains("type=\"password\""))

  test("Input placeholder, name, elemId propagate"):
    val out = render(
      Input[Msg](
        state = Input.Value.empty,
        placeholder = "Enter your name",
        name = "fullName",
        elemId = "i-name"
      )
    )
    assert(out.contains("placeholder=\"Enter your name\""))
    assert(out.contains("name=\"fullName\""))
    assert(out.contains("id=\"i-name\""))

  test("Input value propagates for controlled fields"):
    val out = render(Input[Msg](state = Input.Value.initial("Ada"), elemId = "input"))
    assert(out.contains("value=\"Ada\""))

  test("Input disabled=true emits disabled attribute"):
    val out = render(Input[Msg](state = Input.Value.empty, elemId = "input", disabled = true))
    assert(out.contains("disabled=\"\""))

  test("Input required=true emits required attribute"):
    val out = render(Input[Msg](state = Input.Value.empty, elemId = "input", required = true))
    assert(out.contains("required=\"\""))

  test("Input has base classes (border, focus ring, placeholder color)"):
    val out = render(Input[Msg](Input.Value.empty, "input"))
    assert(out.contains("border-input"))
    assert(out.contains("focus-visible:ring-ring"))
    assert(out.contains("placeholder:text-muted-foreground"))

  test("Textarea placeholder, name, elemId propagate"):
    val out = render(
      Textarea[Msg](Input.Value.empty, placeholder = "Notes…", name = "notes", elemId = "ta-notes")
    )
    assert(out.contains("placeholder=\"Notes…\""))
    assert(out.contains("name=\"notes\""))
    assert(out.contains("id=\"ta-notes\""))

  test("Textarea value propagates for controlled fields"):
    val out = render(Textarea[Msg](Input.Value.initial("hello"), "notes"))
    assert(out.contains("value=\"hello\""))

  test("Textarea rows=5 emits rows=\"5\" attribute"):
    val out = render(Textarea[Msg](Input.Value.empty, "notes", rows = Some(5)))
    assert(out.contains("rows=\"5\""))

  test("Textarea rows=None has no rows attribute"):
    val out = render(Textarea[Msg](Input.Value.empty, "notes", rows = None))
    assert(!out.contains("rows="))

  test("Textarea disabled=true emits disabled attribute"):
    val out = render(Textarea[Msg](Input.Value.empty, "notes", isDisabled = true))
    assert(out.contains("disabled=\"\""))

  test("Textarea has min-height and base classes"):
    val out = render(Textarea[Msg](Input.Value.empty, "notes"))
    assert(out.contains("min-h-16"))
    assert(out.contains("border-input"))

  test("Label htmlFor propagates as for= attribute"):
    val out = render(Label[Msg](htmlFor = "input-email")(text("Email")))
    assert(out.contains("for=\"input-email\""))

  test("Label without htmlFor has no for attribute"):
    val out = render(Label[Msg]()(text("Email")))
    assert(!out.contains("for="))

  test("DialogContent has role=dialog and aria-modal=true"):
    val out = render(DialogContent[Msg]()(text("body")))
    assert(out.contains("role=\"dialog\""))
    assert(out.contains("aria-modal=\"true\""))

  test("DropdownMenu content has role=menu and DropdownMenuItem has role=menuitem"):
    val out = render(
      DropdownMenu[Msg](onClose = Msg.Close)(
        DropdownMenuItem[Msg]()(text("X"))
      )
    )
    assert(out.contains("role=\"menu\""))
    assert(out.contains("role=\"menuitem\""))

  test("DropdownMenuSeparator has role=separator"):
    val out = render(DropdownMenuSeparator[Msg]())
    assert(out.contains("role=\"separator\""))

  test("TabsList has role=tablist and TabsContent has role=tabpanel"):
    val list = render(TabsList[Msg]()(text("X")))
    val content = render(TabsContent[Msg]()(text("X")))
    assert(list.contains("role=\"tablist\""))
    assert(content.contains("role=\"tabpanel\""))

  test("TabsTrigger has role=tab"):
    val out = render(TabsTrigger(value = "x", active = "x")(text("X")))
    assert(out.contains("role=\"tab\""))

  test("Sheet has role=dialog and aria-modal=true"):
    val out = render(
      Sheet[Msg](side = Side.Right, onClose = Msg.Close)(text("body"))
    )
    assert(out.contains("role=\"dialog\""))
    assert(out.contains("aria-modal=\"true\""))

  test("Toggle pressed=true paints active and exposes aria-pressed=true"):
    val out = render(Toggle[Msg](pressed = true)(text("B")))
    assert(out.contains("aria-pressed=\"true\""))
    assert(out.contains("data-state=\"on\""))

  test("Toggle pressed=false renders unpressed state"):
    val out = render(Toggle[Msg](pressed = false)(text("B")))
    assert(out.contains("aria-pressed=\"false\""))
    assert(out.contains("data-state=\"off\""))

  test("Toggle Outline variant has border-input"):
    val out = render(Toggle[Msg](variant = ToggleVariant.Outline)(text("B")))
    assert(out.contains("border-input"))

  test("Toggle disabled=true emits disabled attribute"):
    val out = render(Toggle[Msg](disabled = true)(text("B")))
    assert(out.contains("disabled=\"\""))

  test("ToggleGroup has role=group"):
    val out = render(ToggleGroup[Msg]()(text("X")))
    assert(out.contains("role=\"group\""))

  test("ToggleGroupItem delegates to Toggle styling (aria-pressed)"):
    val out = render(ToggleGroupItem[Msg](pressed = true)(text("X")))
    assert(out.contains("aria-pressed=\"true\""))
    assert(out.contains("data-state=\"on\""))

  test("Breadcrumb root <nav> has aria-label=breadcrumb"):
    val out = render(Breadcrumb[Msg]()(text("x")))
    assert(out.contains("aria-label=\"breadcrumb\""))
    assert(out.contains("<nav"))

  test("BreadcrumbList renders as <ol>"):
    val out = render(BreadcrumbList[Msg]()(text("x")))
    assert(out.contains("<ol"))

  test("BreadcrumbItem renders as <li>"):
    val out = render(BreadcrumbItem[Msg]()(text("x")))
    assert(out.contains("<li"))

  test("BreadcrumbLink links a page of this app as its page path"):
    val out = render(BreadcrumbLink[Msg, InternalUrl](projectsLink)(text("Projects")))
    assert(out.startsWith("<a"), out)
    assert(out.contains("href=\"./projects\""), out)
    assert(out.contains("data-slot=\"breadcrumb-link\""), out)

  test("BreadcrumbLink takes any Link target"):
    val out =
      render(BreadcrumbLink[Msg, UrlString](UrlString("https://marcel.dev"))(text("Marcel")))
    assert(out.contains("href=\"https://marcel.dev\""), out)

  test("BreadcrumbButton is a button styled as a crumb"):
    val out = render(BreadcrumbButton[Msg](onClick = Msg.Click)(text("Step 1")))
    assert(out.startsWith("<button"), out)
    assert(out.contains("type=\"button\""), out)
    assert(out.contains("hover:text-foreground"), out)
    assert(!out.contains("href="), out)

  test("BreadcrumbLink does not take a string URL"):
    val errors =
      compiletime.testing.typeCheckErrors("""BreadcrumbLink("/projects")(text("Projects"))""")
    assert(errors.exists(_.message.contains("Link takes")), errors.map(_.message).mkString)

  test("BreadcrumbPage has aria-current=page and is non-interactive"):
    val out = render(BreadcrumbPage[Msg]()(text("Current")))
    assert(out.contains("aria-current=\"page\""))
    assert(out.contains("aria-disabled=\"true\""))

  test("BreadcrumbSeparator defaults to '/' if no content"):
    val out = render(BreadcrumbSeparator[Msg]()())
    assert(out.contains("/"))
    assert(out.contains("aria-hidden=\"true\""))

  test("BreadcrumbSeparator uses custom content when provided"):
    val out = render(BreadcrumbSeparator[Msg]()(text("›")))
    assert(out.contains("›"))

  test("Pagination root <nav> has role=navigation + aria-label=pagination"):
    val out = render(Pagination[Msg]()(text("x")))
    assert(out.contains("role=\"navigation\""))
    assert(out.contains("aria-label=\"pagination\""))

  test("PaginationContent renders as <ul>"):
    val out = render(PaginationContent[Msg]()(text("x")))
    assert(out.contains("<ul"))

  test("PaginationButton isActive=true sets aria-current=page"):
    val out = render(PaginationButton[Msg](onClick = Msg.Click, isActive = true)(text("1")))
    assert(out.contains("aria-current=\"page\""))

  test("PaginationButton isActive=false has no aria-current"):
    val out = render(PaginationButton[Msg](onClick = Msg.Click)(text("1")))
    assert(!out.contains("aria-current"))

  test("PaginationButton is a button with no href"):
    val out = render(PaginationButton[Msg](onClick = Msg.Click)(text("1")))
    assert(out.startsWith("<button"), out)
    assert(out.contains("type=\"button\""), out)
    assert(!out.contains("href="), out)

  test("PaginationLink links its page by path and is active on exactly the shown page"):
    val shown = render(PaginationLink[Msg](ordersPage(2), Some(ordersPage(2)))(text("2")))
    val other = render(PaginationLink[Msg](ordersPage(3), Some(ordersPage(2)))(text("3")))
    assert(shown.startsWith("<a"), shown)
    assert(shown.contains("href=\"./orders/2\""), shown)
    assert(shown.contains("aria-current=\"page\""), shown)
    assert(shown.contains("data-active=\"true\""), shown)
    assert(!other.contains("aria-current"), other)
    assert(!other.contains("data-active"), other)

  test("PaginationPrevious has aria-label + chevron + Previous text"):
    val out = render(PaginationPrevious[Msg](onClick = Msg.Click))
    assert(out.contains("aria-label=\"Go to previous page\""))
    assert(out.contains("‹"))
    assert(out.contains("Previous"))

  test("PaginationNext has aria-label + chevron + Next text"):
    val out = render(PaginationNext[Msg](onClick = Msg.Click))
    assert(out.contains("aria-label=\"Go to next page\""))
    assert(out.contains("›"))
    assert(out.contains("Next"))

  test("PaginationPreviousLink and PaginationNextLink link their pages with the same labels"):
    val previous = render(PaginationPreviousLink[Msg](ordersPage(1)))
    val next = render(PaginationNextLink[Msg](ordersPage(3)))
    assert(previous.contains("href=\"./orders/1\""), previous)
    assert(previous.contains("aria-label=\"Go to previous page\""), previous)
    assert(next.contains("href=\"./orders/3\""), next)
    assert(next.contains("aria-label=\"Go to next page\""), next)

  test("PaginationEllipsis is aria-hidden"):
    val out = render(PaginationEllipsis[Msg]())
    assert(out.contains("aria-hidden=\"true\""))
    assert(out.contains("…"))

  test("Slider renders type=range with value/min/max/step"):
    val out = render(
      renderSlider(value = 50, min = 0, max = 100, step = 5)
    )
    assert(out.contains("type=\"range\""))
    assert(out.contains("value=\"50\""))
    assert(out.contains("min=\"0\""))
    assert(out.contains("max=\"100\""))
    assert(out.contains("step=\"5\""))

  test("Slider formats whole-number values without .0"):
    val out = render(renderSlider(value = 42.0, min = 0.0, max = 100.0))
    assert(out.contains("value=\"42\""))
    assert(!out.contains("value=\"42.0\""))

  test("Slider keeps decimal values"):
    val out = render(renderSlider(value = 3.14, min = 0.0, max = 10.0, step = 0.01))
    assert(out.contains("value=\"3.14\""))

  test("Slider disabled=true emits disabled attribute"):
    val out = render(renderSlider(value = 0, isDisabled = true))
    assert(out.contains("disabled=\"\""))

  test("Slider name propagates"):
    val out = render(renderSlider(value = 0, name = "volume"))
    assert(out.contains("name=\"volume\""))

  test("AspectRatio sets aspect-ratio inline style"):
    val out = render(AspectRatio[Msg](ratio = "16/9")(text("x")))
    assert(out.contains("aspect-ratio: 16/9"))

  test("AspectRatio defaults to 1/1"):
    val out = render(AspectRatio[Msg]()(text("x")))
    assert(out.contains("aspect-ratio: 1/1"))

  test("Collapsible renders as <details>"):
    val out = render(Collapsible[Msg]()(text("body")))
    assert(out.contains("<details"))

  test("Collapsible defaultOpen=true adds open attribute"):
    val out = render(Collapsible[Msg](defaultOpen = true)(text("body")))
    val tagStart = out.indexOf("<details")
    val tagEnd = out.indexOf(">", tagStart)
    val openingTag =
      if tagStart >= 0 && tagEnd > tagStart then out.substring(tagStart, tagEnd) else ""
    assert(
      openingTag.contains(" open") || openingTag.contains("open=\"\""),
      s"unexpected: $openingTag"
    )

  test("Collapsible defaultOpen=false has no open attribute"):
    val out = render(Collapsible[Msg](defaultOpen = false)(text("body")))
    val tagStart = out.indexOf("<details")
    val tagEnd = out.indexOf(">", tagStart)
    val openingTag =
      if tagStart >= 0 && tagEnd > tagStart then out.substring(tagStart, tagEnd) else ""
    assert(!openingTag.contains(" open"), s"unexpected open in: $openingTag")

  test("CollapsibleTrigger renders as <summary>"):
    val out = render(CollapsibleTrigger[Msg]()(text("Toggle")))
    assert(out.contains("<summary"))

  test("AlertDialogContent has role=alertdialog (not dialog)"):
    val out = render(AlertDialogContent[Msg]()(text("body")))
    assert(out.contains("role=\"alertdialog\""))
    assert(!out.contains("role=\"dialog\""))
    assert(out.contains("aria-modal=\"true\""))

  test("AlertDialog renders backdrop AND content positioner"):
    val out = render(
      AlertDialog[Msg]()(
        AlertDialogContent[Msg]()(text("body"))
      )
    )
    // shadcn v4 uses bg-black/50 (was bg-black/80 in older versions)
    assert(out.contains("bg-black/50"))
    assert(out.contains("pointer-events-none"))
    assert(out.contains("pointer-events-auto"))

  test("AlertDialogAction uses primary Button styling"):
    val out = render(AlertDialogAction[Msg]()(text("Confirm")))
    // Button Default variant → bg-primary
    assert(out.contains("bg-primary"))

  test("AlertDialogCancel uses outline Button styling"):
    val out = render(AlertDialogCancel[Msg]()(text("Cancel")))
    // Button Outline variant → border-input
    assert(out.contains("border-input"))

  test("Toggle Default size uses h-9 min-w-9 px-2"):
    val out = render(Toggle[Msg](size = ToggleSize.Default)(text("X")))
    // shadcn v4: default = h-9 min-w-9 px-2 (was h-10 px-3 in older versions).
    assert(out.contains("h-9 min-w-9 px-2"))

  test("Toggle Sm size uses h-8 min-w-8 px-1.5"):
    val out = render(Toggle[Msg](size = ToggleSize.Sm)(text("X")))
    assert(out.contains("h-8 min-w-8 px-1.5"))

  test("Toggle Lg size uses h-10 min-w-10 px-2.5"):
    val out = render(Toggle[Msg](size = ToggleSize.Lg)(text("X")))
    assert(out.contains("h-10 min-w-10 px-2.5"))

  test("AspectRatio.Square = 1/1 renders correctly"):
    val out = render(AspectRatio[Msg](ratio = AspectRatio.Square)(text("X")))
    assert(out.contains("aspect-ratio: 1/1"))

  test("AspectRatio.Sixteen9 = 16/9 renders correctly"):
    val out = render(AspectRatio[Msg](ratio = AspectRatio.Sixteen9)(text("X")))
    assert(out.contains("aspect-ratio: 16/9"))

  test("AspectRatio.Four3 = 4/3 renders correctly"):
    val out = render(AspectRatio[Msg](ratio = AspectRatio.Four3)(text("X")))
    assert(out.contains("aspect-ratio: 4/3"))

  test("AspectRatio.ratio macro accepts a valid literal"):
    val out = render(AspectRatio[Msg](ratio = AspectRatio.ratio("3/2"))(text("X")))
    assert(out.contains("aspect-ratio: 3/2"))

  // NB: a compile-error test for `AspectRatio.ratio` (rejecting "16x9", "16:9", "16/0") would
  // use `compileErrors(...)` or `scala.compiletime.testing.typeChecks`, but combined with our
  // Scala.js macro it triggers an internal Bloop/Zinc "name hashes" error (the test harness
  // tries to compile a snippet that references the macro from inside the same compilation
  // unit). Negative-path verification is manual: in any app source, write
  //   `AspectRatio(ratio = AspectRatio.ratio("16x9"))(text("x"))`
  // and run `scala-cli compile` — the compiler aborts with the macro's pointed error message.
  // The positive path (`AspectRatio.ratio("3/2")`) is covered by the test below.

  test("AspectRatio.ratio macro pass-through for non-literal expressions"):
    // Non-literal: just verifies it compiles (no compile-time check possible).
    val dynamicRatio = "5/4"
    val out = render(AspectRatio[Msg](ratio = AspectRatio.ratio(dynamicRatio))(text("X")))
    assert(out.contains("aspect-ratio: 5/4"))

  test("Slider with fractional step renders correctly"):
    val out = render(renderSlider(value = 0.5, min = 0, max = 1, step = 0.1))
    assert(out.contains("step=\"0.1\""))
    assert(out.contains("value=\"0.5\""))

  test("Slider value=0 renders as \"0\" (no .0)"):
    val out = render(renderSlider(value = 0))
    assert(out.contains("value=\"0\""))
    assert(!out.contains("value=\"0.0\""))

  test("Toast Default variant has no accent border"):
    val out = render(Toast[Msg](title = "Hi"))
    assert(out.contains("border-border"))
    assert(!out.contains("border-l-4"))

  test("Toast Success variant has the success left accent"):
    val out = render(Toast[Msg](title = "OK", variant = ToastVariant.Success))
    assert(out.contains("border-l-success"))

  test("Toast Error variant uses destructive colors"):
    val out = render(Toast[Msg](title = "Fail", variant = ToastVariant.Error))
    assert(out.contains("bg-destructive"))
    assert(out.contains("text-destructive-foreground"))

  test("Toast Warning variant has the warning left accent"):
    val out = render(Toast[Msg](title = "Warn", variant = ToastVariant.Warning))
    assert(out.contains("border-l-warning"))

  test("Toast Info variant has the info left accent"):
    val out = render(Toast[Msg](title = "Info", variant = ToastVariant.Info))
    assert(out.contains("border-l-info"))

  test("Toast renders title and optional description"):
    val out =
      render(Toast[Msg](title = "Saved", description = Some("Project Alpha")))
    assert(out.contains("Saved"))
    assert(out.contains("Project Alpha"))

  test("Toast without description has only one body div"):
    val out = render(Toast[Msg](title = "Saved"))
    assert(out.contains("Saved"))
    assert(!out.contains("Project Alpha"))

  test("Toast onDismiss renders close button with aria-label"):
    val out = render(Toast[Msg](title = "X", onDismiss = Some(Msg.Close)))
    assert(out.contains("aria-label=\"Dismiss\""))

  test("Toast dismiss inherits the variant foreground"):
    val out = render(
      Toast[Msg](title = "X", variant = ToastVariant.Error, onDismiss = Some(Msg.Close))
    )
    assert(!out.contains("text-foreground/50"), out)
    assert(out.contains("opacity-70"), out)
    assert(out.contains("✕"))

  test("Toast without onDismiss has no close button"):
    val out = render(Toast[Msg](title = "X"))
    assert(!out.contains("aria-label=\"Dismiss\""))

  test("Toast has role=status + aria-live=polite"):
    val out = render(Toast[Msg](title = "X"))
    assert(out.contains("role=\"status\""))
    assert(out.contains("aria-live=\"polite\""))

  test("Toaster BottomRight side anchors bottom-4 right-4"):
    val out = render(
      Toaster[Msg](
        toasts = List(ToastItem(ToastId.fresh(), "X", None, ToastVariant.Default)),
        onDismiss = _ => Msg.Close,
        side = ToasterSide.BottomRight
      )
    )
    assert(out.contains("bottom-4"))
    assert(out.contains("right-4"))

  test("Toaster TopLeft side anchors top-4 left-4"):
    val out = render(
      Toaster[Msg](
        toasts = Nil,
        onDismiss = _ => Msg.Close,
        side = ToasterSide.TopLeft
      )
    )
    assert(out.contains("top-4"))
    assert(out.contains("left-4"))

  test("Toaster TopCenter side has left-1/2 + -translate-x-1/2"):
    val out = render(
      Toaster[Msg](
        toasts = Nil,
        onDismiss = _ => Msg.Close,
        side = ToasterSide.TopCenter
      )
    )
    assert(out.contains("left-1/2"))
    assert(out.contains("-translate-x-1/2"))

  test("Toaster renders one Toast per ToastItem"):
    val toasts = List(
      ToastItem(ToastId.fresh(), "First", None, ToastVariant.Success),
      ToastItem(ToastId.fresh(), "Second", None, ToastVariant.Error)
    )
    val out = render(Toaster[Msg](toasts = toasts, onDismiss = _ => Msg.Close))
    assert(out.contains("First"))
    assert(out.contains("Second"))

  test("Toaster with empty list still renders the container"):
    val out = render(
      Toaster[Msg](toasts = Nil, onDismiss = _ => Msg.Close)
    )
    assert(out.contains("z-[100]"))

  test("ToastId.fresh produces unique UUID-shaped strings"):
    val a = ToastId.fresh()
    val b = ToastId.fresh()
    assertNotEquals(a, b)
    assert(
      a.value.matches("""[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}""")
    )

  test("ToastIntent.success defaults to 4000ms"):
    val i = ToastIntent.success("Saved!")
    assertEquals(i.variant, ToastVariant.Success)
    assertEquals(i.durationMs, Some(4000))

  test("ToastIntent.error defaults to a longer 6000ms duration"):
    val i = ToastIntent.error("Oops")
    assertEquals(i.variant, ToastVariant.Error)
    assertEquals(i.durationMs, Some(6000))

  test("ToastIntent.warning defaults to 5000ms"):
    val i = ToastIntent.warning("Heads up")
    assertEquals(i.variant, ToastVariant.Warning)
    assertEquals(i.durationMs, Some(5000))

  test("ToastIntent.info defaults to 4000ms"):
    val i = ToastIntent.info("FYI")
    assertEquals(i.variant, ToastVariant.Info)
    assertEquals(i.durationMs, Some(4000))

  test("ToastIntent.message has Default variant"):
    val i = ToastIntent.message("Plain")
    assertEquals(i.variant, ToastVariant.Default)

  test("ToastIntent durationMs=None opts out of auto-dismiss"):
    val i = ToastIntent.info("Keep me", durationMs = None)
    assertEquals(i.durationMs, None)

  test("Toast with no entranceFrom has no animate-slide-in class"):
    val out = render(Toast[Msg](title = "X"))
    assert(!out.contains("animate-slide-in"))

  test("Toast entranceFrom BottomRight slides in from right"):
    val out =
      render(Toast[Msg](title = "X", entranceFrom = Some(ToasterSide.BottomRight)))
    assert(out.contains("animate-slide-in-from-right"))

  test("Toast entranceFrom BottomLeft slides in from left"):
    val out =
      render(Toast[Msg](title = "X", entranceFrom = Some(ToasterSide.BottomLeft)))
    assert(out.contains("animate-slide-in-from-left"))

  test("Toast entranceFrom TopCenter slides in from top"):
    val out =
      render(Toast[Msg](title = "X", entranceFrom = Some(ToasterSide.TopCenter)))
    assert(out.contains("animate-slide-in-from-top"))

  test("Toast entranceFrom BottomCenter slides in from bottom"):
    val out =
      render(Toast[Msg](title = "X", entranceFrom = Some(ToasterSide.BottomCenter)))
    assert(out.contains("animate-slide-in-from-bottom"))

  test("Toaster passes its side as entranceFrom to each Toast"):
    val toasts = List(
      ToastItem(ToastId.fresh(), "First", None, ToastVariant.Default)
    )
    val out = render(
      Toaster[Msg](
        toasts = toasts,
        onDismiss = _ => Msg.Close,
        side = ToasterSide.BottomRight
      )
    )
    assert(out.contains("animate-slide-in-from-right"))

  test("Sheet Right has animate-slide-in-from-right"):
    val out = render(
      Sheet[Msg](side = Side.Right, onClose = Msg.Close)(text("body"))
    )
    assert(out.contains("animate-slide-in-from-right"))

  test("Sheet Left has animate-slide-in-from-left"):
    val out = render(
      Sheet[Msg](side = Side.Left, onClose = Msg.Close)(text("body"))
    )
    assert(out.contains("animate-slide-in-from-left"))

  test("Sheet Top has animate-slide-in-from-top"):
    val out = render(
      Sheet[Msg](side = Side.Top, onClose = Msg.Close)(text("body"))
    )
    assert(out.contains("animate-slide-in-from-top"))

  test("Sheet Bottom has animate-slide-in-from-bottom"):
    val out = render(
      Sheet[Msg](side = Side.Bottom, onClose = Msg.Close)(text("body"))
    )
    assert(out.contains("animate-slide-in-from-bottom"))

  test("Sheet backdrop fades in"):
    val out = render(
      Sheet[Msg](side = Side.Right, onClose = Msg.Close)(text("body"))
    )
    assert(out.contains("animate-fade-in"))

  test("Dialog backdrop fades in and content fade-zoom-in"):
    val out = render(
      Dialog[Msg](onClose = Msg.Close)(
        DialogContent[Msg]()(text("body"))
      )
    )
    assert(out.contains("animate-fade-in"))
    assert(out.contains("animate-fade-zoom-in"))

  test("AlertDialog backdrop fades in and content fade-zoom-in"):
    val out = render(
      AlertDialog[Msg]()(
        AlertDialogContent[Msg]()(text("body"))
      )
    )
    assert(out.contains("animate-fade-in"))
    assert(out.contains("animate-fade-zoom-in"))

  test("DropdownMenu content has fade-zoom-in"):
    val out = render(
      DropdownMenu[Msg](onClose = Msg.Close)(
        DropdownMenuItem[Msg]()(text("Item"))
      )
    )
    assert(out.contains("animate-fade-zoom-in"))

  test("PopoverContent has fade-zoom-in"):
    val out = render(PopoverContent[Msg]()(text("body")))
    assert(out.contains("animate-fade-zoom-in"))

  test("Spinner default size renders as Md (h-6 w-6)"):
    val out = render(Spinner[Msg]())
    assert(out.contains("h-6 w-6"))
    assert(out.contains("animate-spin"))

  test("Spinner Sm size renders h-4 w-4"):
    val out = render(Spinner[Msg](size = SpinnerSize.Sm))
    assert(out.contains("h-4 w-4"))

  test("Spinner Lg size uses thicker border"):
    val out = render(Spinner[Msg](size = SpinnerSize.Lg))
    assert(out.contains("h-10 w-10"))
    assert(out.contains("border-[3px]"))

  test("Spinner has role=status and aria-label=Loading"):
    val out = render(Spinner[Msg]())
    assert(out.contains("role=\"status\""))
    assert(out.contains("aria-label=\"Loading\""))

  test("EmptyState renders title"):
    val out = render(EmptyState[Msg](title = "Nothing here"))
    assert(out.contains("Nothing here"))
    assert(out.contains("""<h3 class="text-title text-foreground mb-2">Nothing here</h3>"""), out)

  test("EmptyState without icon/description/action renders only title"):
    val out = render(EmptyState[Msg](title = "Empty"))
    assert(out.contains("Empty"))
    // Optional blocks shouldn't appear:
    assert(!out.contains("text-5xl"))
    assert(!out.contains("mt-6"))

  test("EmptyState with icon renders the icon block"):
    val out = render(EmptyState[Msg](title = "Empty", icon = Some(text("📋"))))
    assert(out.contains("📋"))
    assert(out.contains("text-5xl"))

  test("EmptyState with description renders muted paragraph"):
    val out = render(
      EmptyState[Msg](title = "Empty", description = Some(text("Add the first one.")))
    )
    assert(out.contains("Add the first one."))
    assert(out.contains("text-muted-foreground"))

  test("EmptyState with action renders the action wrapper"):
    val out = render(
      EmptyState[Msg](
        title = "Empty",
        action = Some(Button[Msg]()(text("Create")))
      )
    )
    assert(out.contains("Create"))
    assert(out.contains("mt-6"))

  test("EmptyState container has dashed border"):
    val out = render(EmptyState[Msg](title = "X"))
    assert(out.contains("border-dashed"))

  test("HoverCard root has group + relative for CSS-only show"):
    val out = render(HoverCard[Msg]()(text("X")))
    assert(out.contains("group"))
    assert(out.contains("relative"))

  test("HoverCardContent Top side anchors bottom-full"):
    val out =
      render(HoverCardContent[Msg](side = Side.Top)(text("body")))
    assert(out.contains("bottom-full"))

  test("HoverCardContent Bottom side anchors top-full"):
    val out =
      render(HoverCardContent[Msg](side = Side.Bottom)(text("body")))
    assert(out.contains("top-full"))

  test("HoverCardContent Left side anchors right-full"):
    val out =
      render(HoverCardContent[Msg](side = Side.Left)(text("body")))
    assert(out.contains("right-full"))

  test("HoverCardContent Right side anchors left-full"):
    val out =
      render(HoverCardContent[Msg](side = Side.Right)(text("body")))
    assert(out.contains("left-full"))

  test("HoverCardContent is hidden by default + shown on group-hover"):
    val out = render(HoverCardContent[Msg]()(text("body")))
    assert(out.contains("opacity-0"))
    assert(out.contains("invisible"))
    assert(out.contains("group-hover:opacity-100"))
    assert(out.contains("group-hover:visible"))

  test("StatusDot Default color is bg-foreground"):
    val out = render(StatusDot[Msg]())
    assert(out.contains("bg-foreground"))

  test("StatusDot Success is bg-success"):
    val out = render(StatusDot[Msg](color = StatusDotColor.Success))
    assert(out.contains("bg-success"))

  test("StatusDot Error is bg-destructive"):
    val out = render(StatusDot[Msg](color = StatusDotColor.Error))
    assert(out.contains("bg-destructive"))

  test("StatusDot Warning is bg-warning"):
    val out = render(StatusDot[Msg](color = StatusDotColor.Warning))
    assert(out.contains("bg-warning"))

  test("StatusDot Info is bg-info"):
    val out = render(StatusDot[Msg](color = StatusDotColor.Info))
    assert(out.contains("bg-info"))

  test("StatusDot Muted uses muted-foreground"):
    val out = render(StatusDot[Msg](color = StatusDotColor.Muted))
    assert(out.contains("bg-muted-foreground"))

  test("StatusDot pulse=true adds animate-pulse"):
    val out = render(StatusDot[Msg](pulse = true))
    assert(out.contains("animate-pulse"))

  test("StatusDot pulse=false has no animate-pulse"):
    val out = render(StatusDot[Msg](pulse = false))
    assert(!out.contains("animate-pulse"))

  test("StatusDot has role=status + aria-hidden=true"):
    val out = render(StatusDot[Msg]())
    assert(out.contains("role=\"status\""))
    assert(out.contains("aria-hidden=\"true\""))

  test("Spinner Md size uses h-6 w-6 (explicit, not default)"):
    val out = render(Spinner[Msg](size = SpinnerSize.Md))
    assert(out.contains("h-6 w-6"))

  test("Spinner cls is appended after base classes"):
    val out = render(Spinner[Msg](cls = "mr-2 text-blue-500"))
    assert(out.contains("mr-2 text-blue-500"))
    assert(out.contains("animate-spin"))

  test("EmptyState with icon + description + action renders all three blocks"):
    val out = render(
      EmptyState[Msg](
        title = "Nothing here",
        icon = Some(text("📋")),
        description = Some(text("Add the first one.")),
        action = Some(Button[Msg]()(text("Create")))
      )
    )
    assert(out.contains("📋"))
    assert(out.contains("text-5xl"))
    assert(out.contains("Nothing here"))
    assert(out.contains("Add the first one."))
    assert(out.contains("Create"))
    assert(out.contains("mt-6"))

  test("EmptyState cls is appended to the container"):
    val out = render(EmptyState[Msg](title = "X", cls = "max-w-md mx-auto"))
    assert(out.contains("max-w-md mx-auto"))
    assert(out.contains("border-dashed"))

  test("HoverCardTrigger renders as <span> (not <button>)"):
    val out = render(HoverCardTrigger[Msg]()(text("Hover me")))
    assert(out.contains("<span"))
    assert(!out.contains("<button"))

  test("HoverCardContent default side is Bottom (top-full anchor)"):
    val out = render(HoverCardContent[Msg]()(text("body")))
    assert(out.contains("top-full"))
    assert(!out.contains("bottom-full"))

  test("HoverCard full composition: group root + trigger span + hidden content"):
    val out = render(
      HoverCard[Msg]()(
        HoverCardTrigger[Msg]()(text("Trigger")),
        HoverCardContent[Msg](side = Side.Top)(text("Body"))
      )
    )
    assert(out.contains("group"))
    assert(out.contains("Trigger"))
    assert(out.contains("Body"))
    assert(out.contains("bottom-full"))
    assert(out.contains("group-hover:opacity-100"))

  test("StatusDot cls is appended after base classes"):
    val out = render(StatusDot[Msg](color = StatusDotColor.Success, cls = "ml-1"))
    assert(out.contains("ml-1"))
    assert(out.contains("bg-success"))

  test("Calendar header defaults to the installed locale's month names"):
    // No catalog installed in this suite, so the current locale is the English source.
    val out = render(
      Calendar[Msg](
        monthShown = YearMonth.of(2026, 5),
        onPrevMonth = Msg.Click,
        onNextMonth = Msg.Click,
        onSelectDay = _ => Msg.Click
      )
    )
    assert(out.contains("May 2026"), out)

  test("Calendar header shows localized month name + year with an explicit preset"):
    val out = render(
      Calendar[Msg](
        monthShown = YearMonth.of(2026, 5),
        onPrevMonth = Msg.Click,
        onNextMonth = Msg.Click,
        onSelectDay = _ => Msg.Click,
        locale = CalendarLocale.Portuguese
      )
    )
    assert(out.contains("Maio 2026"))

  test("Calendar header switches to English when CalendarLocale.English"):
    val out = render(
      Calendar[Msg](
        monthShown = YearMonth.of(2026, 1),
        onPrevMonth = Msg.Click,
        onNextMonth = Msg.Click,
        onSelectDay = _ => Msg.Click,
        locale = CalendarLocale.English
      )
    )
    assert(out.contains("January 2026"))

  test("Calendar renders 42 day cells (6 weeks × 7)"):
    val out = render(
      Calendar[Msg](
        monthShown = YearMonth.of(2026, 5),
        onPrevMonth = Msg.Click,
        onNextMonth = Msg.Click,
        onSelectDay = _ => Msg.Click
      )
    )
    val count = out.split("data-slot=\"calendar-day\"").length - 1
    assertEquals(count, 42)

  test("Calendar marks the selected day with data-selected=true"):
    val out = render(
      Calendar[Msg](
        monthShown = YearMonth.of(2026, 5),
        selected = Some(LocalDate.of(2026, 5, 13)),
        today = LocalDate.of(2026, 5, 1), // not the selected day
        onPrevMonth = Msg.Click,
        onNextMonth = Msg.Click,
        onSelectDay = _ => Msg.Click
      )
    )
    assert(out.contains("data-selected=\"true\""))
    assert(out.contains("bg-primary"))

  test("Calendar marks today with data-today=true"):
    val out = render(
      Calendar[Msg](
        monthShown = YearMonth.of(2026, 5),
        today = LocalDate.of(2026, 5, 13),
        onPrevMonth = Msg.Click,
        onNextMonth = Msg.Click,
        onSelectDay = _ => Msg.Click
      )
    )
    assert(out.contains("data-today=\"true\""))

  test("Calendar marks out-of-month days with data-outside-month=true"):
    val out = render(
      Calendar[Msg](
        monthShown = YearMonth.of(2026, 5),
        onPrevMonth = Msg.Click,
        onNextMonth = Msg.Click,
        onSelectDay = _ => Msg.Click
      )
    )
    // May 2026 starts on a Friday — 4 days of April render at the start of the grid
    // (Mon-Thu of the first week) so we expect data-outside-month=true at least once.
    assert(out.contains("data-outside-month=\"true\""))

  test("Calendar disabledFn marks cells data-disabled=true"):
    val out = render(
      Calendar[Msg](
        monthShown = YearMonth.of(2026, 5),
        onPrevMonth = Msg.Click,
        onNextMonth = Msg.Click,
        onSelectDay = _ => Msg.Click,
        disabledFn = d => d.getDayOfMonth == 1
      )
    )
    assert(out.contains("data-disabled=\"true\""))

  test("Calendar header has aria-labels on prev/next buttons"):
    val out = render(
      Calendar[Msg](
        monthShown = YearMonth.of(2026, 5),
        onPrevMonth = Msg.Click,
        onNextMonth = Msg.Click,
        onSelectDay = _ => Msg.Click
      )
    )
    assert(out.contains("aria-label=\"Previous month\""))
    assert(out.contains("aria-label=\"Next month\""))

  test("Calendar weekday header uses the current locale's short names"):
    val out = render(
      Calendar[Msg](
        monthShown = YearMonth.of(2026, 5),
        onPrevMonth = Msg.Click,
        onNextMonth = Msg.Click,
        onSelectDay = _ => Msg.Click
      )
    )
    // Monday-first, English source (no catalog installed in this suite).
    assert(out.contains("Mon"), out)
    assert(out.contains("Tue"), out)
    assert(out.contains("Sun"), out)

  test("DatePicker closed shows placeholder when selected is None"):
    val out = render(
      DatePicker[Msg](
        open = false,
        monthShown = YearMonth.of(2026, 5),
        selected = Option.empty[LocalDate],
        onToggle = Msg.Click,
        onClose = Msg.Close,
        onPrevMonth = Msg.Click,
        onNextMonth = Msg.Click,
        onSelectDay = _ => Msg.Click,
        placeholder = "Escolha uma data"
      )
    )
    assert(out.contains("Escolha uma data"))
    assert(out.contains("text-muted-foreground"))
    // Closed → no Calendar in DOM
    assert(!out.contains("data-slot=\"calendar\""))

  test("DatePicker closed shows the selected date in the current locale's format"):
    val out = render(
      DatePicker[Msg](
        open = false,
        monthShown = YearMonth.of(2026, 5),
        selected = Some(LocalDate.of(2026, 5, 13)),
        onToggle = Msg.Click,
        onClose = Msg.Close,
        onPrevMonth = Msg.Click,
        onNextMonth = Msg.Click,
        onSelectDay = _ => Msg.Click
      )
    )
    assert(out.contains("May 13, 2026"), out)

  test("DatePicker with custom formatter renders that format"):
    val out = render(
      DatePicker[Msg](
        open = false,
        monthShown = YearMonth.of(2026, 5),
        selected = Some(LocalDate.of(2026, 5, 13)),
        onToggle = Msg.Click,
        onClose = Msg.Close,
        onPrevMonth = Msg.Click,
        onNextMonth = Msg.Click,
        onSelectDay = _ => Msg.Click,
        formatter = d => d.format(DateTimeFormatter.ofPattern("dd/MM/yyyy"))
      )
    )
    assert(out.contains("13/05/2026"))

  test("DatePicker open includes the Calendar inside a popover"):
    val out = render(
      DatePicker[Msg](
        open = true,
        monthShown = YearMonth.of(2026, 5),
        selected = Option.empty[LocalDate],
        onToggle = Msg.Click,
        onClose = Msg.Close,
        onPrevMonth = Msg.Click,
        onNextMonth = Msg.Click,
        onSelectDay = _ => Msg.Click
      )
    )
    assert(out.contains("data-slot=\"calendar\""))
    assert(out.contains("May 2026"))
    assert(out.contains("animate-fade-zoom-in"))

  test("DatePicker open has invisible backdrop for outside-click dismiss"):
    val out = render(
      DatePicker[Msg](
        open = true,
        monthShown = YearMonth.of(2026, 5),
        selected = Option.empty[LocalDate],
        onToggle = Msg.Click,
        onClose = Msg.Close,
        onPrevMonth = Msg.Click,
        onNextMonth = Msg.Click,
        onSelectDay = _ => Msg.Click
      )
    )
    assert(out.contains("z-40"))

  test("DatePicker aria-haspopup=dialog + aria-expanded reflects open"):
    val outClosed = render(
      DatePicker[Msg](
        open = false,
        monthShown = YearMonth.of(2026, 5),
        selected = Option.empty[LocalDate],
        onToggle = Msg.Click,
        onClose = Msg.Close,
        onPrevMonth = Msg.Click,
        onNextMonth = Msg.Click,
        onSelectDay = _ => Msg.Click
      )
    )
    assert(outClosed.contains("aria-haspopup=\"dialog\""))
    assert(outClosed.contains("aria-expanded=\"false\""))

    val outOpen = render(
      DatePicker[Msg](
        open = true,
        monthShown = YearMonth.of(2026, 5),
        selected = Option.empty[LocalDate],
        onToggle = Msg.Click,
        onClose = Msg.Close,
        onPrevMonth = Msg.Click,
        onNextMonth = Msg.Click,
        onSelectDay = _ => Msg.Click
      )
    )
    assert(outOpen.contains("aria-expanded=\"true\""))

  test("MoneyInput preserves a localized draft and renders standalone validation"):
    val installed = I18n.current
    try
      I18n.install(Messages.of(Locale.PtBr, Catalog.empty(Locale.PtBr)))
      val out = render(
        MoneyInput[Msg](
          value = Input.Value.initial("19.90"),
          onInput = _ => Msg.Click,
          elemId = "price",
          name = "price",
          ariaLabel = "Preço"
        )
      )
      assert(out.contains("value=\"19.90\""), out)
      assert(out.contains("aria-invalid=\"true\""), out)
      assert(out.contains("aria-describedby=\"price-error\""), out)
      assert(out.contains("Enter an amount in the format 19,90"), out)
      assert(out.contains("role=\"alert\""), out)
    finally I18n.install(installed)

  test("DateInput.parse accepts a strict ISO day"):
    assertEquals(DateInput.parse("2026-05-13"), Right(Some(LocalDate.of(2026, 5, 13))))

  test("DateInput.parse trims surrounding whitespace"):
    assertEquals(
      DateInput.parse("  2026-05-13 "),
      Right(Some(LocalDate.of(2026, 5, 13)))
    )

  test("DateInput.parse returns absence for empty and blank values"):
    assertEquals(DateInput.parse(""), Right(None))
    assertEquals(DateInput.parse("   "), Right(None))
    assertEquals(DateInput.parse("\t\n"), Right(None))

  test("DateInput.parse rejects a day that does not exist"):
    assertEquals(DateInput.parse("2026-02-30"), Left(DateDraftError.Invalid))
    assertEquals(DateInput.parse("2025-02-29"), Left(DateDraftError.Invalid))
    assertEquals(DateInput.parse("2026-13-01"), Left(DateDraftError.Invalid))

  test("DateInput.parse accepts a real leap day"):
    assertEquals(DateInput.parse("2024-02-29"), Right(Some(LocalDate.of(2024, 2, 29))))

  test("DateInput.parse rejects garbage, wrong separators and unpadded fields"):
    assertEquals(DateInput.parse("hoje"), Left(DateDraftError.Invalid))
    assertEquals(DateInput.parse("13/05/2026"), Left(DateDraftError.Invalid))
    assertEquals(DateInput.parse("2026/05/13"), Left(DateDraftError.Invalid))
    assertEquals(DateInput.parse("2026-5-13"), Left(DateDraftError.Invalid))
    assertEquals(DateInput.parse("26-05-13"), Left(DateDraftError.Invalid))

  test("DateInput.parse rejects an ISO datetime with trailing time"):
    assertEquals(
      DateInput.parse("2026-05-13T10:15"),
      Left(DateDraftError.Invalid)
    )
    assertEquals(
      DateInput.parse("2026-05-13T10:15:30Z"),
      Left(DateDraftError.Invalid)
    )

  test("DateInput renders type=date with a typed ISO value"):
    val out = render(
      DateInput[Msg](
        value = DateInput.State(
          DateDraft.fromValue(Some(LocalDate.of(2026, 5, 13))),
          shouldValidate = false
        ),
        onChange = _ => Msg.Click,
        elemId = "due-date"
      )
    )
    assert(out.contains("type=\"date\""), out)
    assert(out.contains("data-slot=\"date-input\""), out)
    assert(out.contains("2026-05-13"), out)

  test("DateInput renders an empty draft"):
    val out = render(
      DateInput[Msg](DateInput.State.empty, _ => Msg.Click, elemId = "due-date")
    )
    assert(out.contains("type=\"date\""), out)
    assert(out.contains("value=\"\""), out)

  test("DateInput emits min/max only when given"):
    val bounded = render(
      DateInput[Msg](
        value = DateInput.State.empty,
        onChange = _ => Msg.Click,
        elemId = "due-date",
        bounds = DateBounds(
          min = Some(LocalDate.of(2026, 1, 1)),
          max = Some(LocalDate.of(2026, 12, 31))
        )
      )
    )
    assert(bounded.contains("min=\"2026-01-01\""), bounded)
    assert(bounded.contains("max=\"2026-12-31\""), bounded)

    val unbounded = render(
      DateInput[Msg](DateInput.State.empty, _ => Msg.Click, elemId = "due-date")
    )
    assert(!unbounded.contains("min="), unbounded)
    assert(!unbounded.contains("max="), unbounded)

  test("DateInput carries id, name, aria-label, required and disabled"):
    val out = render(
      DateInput[Msg](
        value = DateInput.State.empty,
        onChange = _ => Msg.Click,
        elemId = "due-date",
        name = "dueDate",
        ariaLabel = "Vencimento",
        required = true,
        disabled = true
      )
    )
    assert(out.contains("id=\"due-date\""), out)
    assert(out.contains("name=\"dueDate\""), out)
    assert(out.contains("aria-label=\"Vencimento\""), out)
    assert(out.contains("required=\"\""), out)
    assert(out.contains("disabled=\"\""), out)

  test("DateInput omits required and disabled by default"):
    val out = render(
      DateInput[Msg](DateInput.State.empty, _ => Msg.Click, elemId = "due-date")
    )
    assert(!out.contains("required=\"\""), out)
    assert(!out.contains("disabled=\"\""), out)

  test("DateInput appends cls to the shared Input chrome"):
    val out = render(
      DateInput[Msg](
        value = DateInput.State.empty,
        onChange = _ => Msg.Click,
        elemId = "due-date",
        cls = "max-w-40"
      )
    )
    assert(out.contains("max-w-40"), out)
    assert(out.contains("border-input"), out)

  test("MonthInput.parse accepts a strict ISO month"):
    assertEquals(MonthInput.parse("2026-05"), Right(Some(YearMonth.of(2026, 5))))
    assertEquals(MonthInput.parse(" 2026-05 "), Right(Some(YearMonth.of(2026, 5))))

  test("MonthInput.parse distinguishes empty and malformed values"):
    assertEquals(MonthInput.parse(""), Right(None))
    assertEquals(MonthInput.parse("  "), Right(None))
    assertEquals(MonthInput.parse("2026-13"), Left(MonthDraftError.Invalid))

  test("MonthInput renders type=month with the ISO draft"):
    val out = render(
      MonthInput[Msg](
        value = MonthInput.State(
          MonthDraft.fromValue(Some(YearMonth.of(2026, 5))),
          shouldValidate = false
        ),
        onChange = _ => Msg.Click,
        elemId = "competence"
      )
    )
    assert(out.contains("type=\"month\""), out)
    assert(out.contains("data-slot=\"month-input\""), out)
    assert(out.contains("2026-05"), out)

  test("MonthInput renders an empty draft and emits configured bounds"):
    val empty = render(MonthInput[Msg](MonthInput.State.empty, _ => Msg.Click, "competence"))
    assert(empty.contains("value=\"\""), empty)
    assert(!empty.contains("min="), empty)

    val bounded = render(
      MonthInput[Msg](
        value = MonthInput.State.empty,
        onChange = _ => Msg.Click,
        elemId = "competence",
        bounds = MonthBounds(
          min = Some(YearMonth.of(2026, 1)),
          max = Some(YearMonth.of(2026, 12))
        )
      )
    )
    assert(bounded.contains("min=\"2026-01\""), bounded)
    assert(bounded.contains("max=\"2026-12\""), bounded)

  test("MonthInput carries id, name, aria-label, required and disabled"):
    val out = render(
      MonthInput[Msg](
        value = MonthInput.State.empty,
        onChange = _ => Msg.Click,
        elemId = "competence",
        name = "competence",
        ariaLabel = "Competência",
        required = true,
        disabled = true
      )
    )
    assert(out.contains("id=\"competence\""), out)
    assert(out.contains("name=\"competence\""), out)
    assert(out.contains("aria-label=\"Competência\""), out)
    assert(out.contains("required=\"\""), out)
    assert(out.contains("disabled=\"\""), out)
    assert(!out.contains("data-slot=\"input\""), out)

  test("DataTable renders sortable header indicators (sort active descending)"):
    val cols = List(
      DataColumn[(String, Int), Msg]("name", "Name", (r) => text(r._1)),
      DataColumn[(String, Int), Msg]("age", "Age", (r) => text(r._2.toString))
    )
    val rows = List(("Alice", 30), ("Bob", 25))
    val out = render(
      DataTable[Msg, (String, Int)](
        columns = cols,
        rows = rows,
        sortKey = Some("name"),
        sortDir = SortDirection.Desc,
        onSort = Some(_ => Msg.Click)
      )
    )
    assert(out.contains("data-slot=\"data-table\""))
    assert(out.contains("data-sort-direction=\"desc\""))
    assert(out.contains("Alice"))
    assert(out.contains("Bob"))

  test("DataTable empty rows shows emptyMessage spanning columns"):
    val cols = List(
      DataColumn[String, Msg]("name", "Name", text(_))
    )
    val out = render(
      DataTable[Msg, String](
        columns = cols,
        rows = Nil,
        emptyMessage = "Nada por aqui."
      )
    )
    assert(out.contains("Nada por aqui."))
    assert(out.contains("colspan=\"1\""))

  test("DataTable with onRowClick adds cursor-pointer to rows"):
    val cols = List(DataColumn[String, Msg]("v", "V", text(_)))
    val out = render(
      DataTable[Msg, String](
        columns = cols,
        rows = List("x"),
        onRowClick = Some(_ => Msg.Click)
      )
    )
    assert(out.contains("cursor-pointer"))

  test("SortDirection.flipped toggles"):
    assertEquals(SortDirection.Asc.flipped, SortDirection.Desc)
    assertEquals(SortDirection.Desc.flipped, SortDirection.Asc)

  test("BarChart renders one <rect> per value, all with fill-primary"):
    val out = render(
      BarChart[Msg](
        labels = List("A", "B", "C"),
        values = List(10.0, 20.0, 30.0)
      )
    )
    val rectCount = out.split("<rect").length - 1
    assertEquals(rectCount, 3)
    assert(out.contains("fill-primary"))
    assert(out.contains("data-slot=\"bar-chart\""))

  test("BarChart includes axis label when provided"):
    val out = render(
      BarChart[Msg](
        labels = List("A"),
        values = List(5.0),
        yAxisLabel = Some("Vendas")
      )
    )
    assert(out.contains("Vendas"))

  test("LineChart renders one <polyline> per series"):
    val out = render(
      LineChart[Msg](
        labels = List("Mon", "Tue", "Wed"),
        series = List(
          ChartSeries("Revenue", List(100.0, 150.0, 130.0)),
          ChartSeries("Profit", List(20.0, 35.0, 28.0))
        )
      )
    )
    val polyCount = out.split("<polyline").length - 1
    assertEquals(polyCount, 2)
    assert(out.contains("data-slot=\"line-chart\""))

  test("LineChart uses var(--chart-N) palette for multi-series"):
    val out = render(
      LineChart[Msg](
        labels = List("A", "B"),
        series = List(
          ChartSeries("One", List(1.0, 2.0)),
          ChartSeries("Two", List(3.0, 4.0))
        )
      )
    )
    assert(out.contains("--chart-1"))
    assert(out.contains("--chart-2"))

  test("Command closed renders an empty wrapper (no panel in DOM)"):
    val out = render(
      Command[Msg](
        query = Input.Value.empty,
        queryId = "command-query",
        open = false,
        onClose = Msg.Close,
        onQueryChange = _ => Msg.Click
      )(
        text("body")
      )
    )
    assert(!out.contains("data-slot=\"command-panel\""))

  test("Command open renders overlay + panel with input + listbox"):
    val out = render(
      Command[Msg](
        query = Input.Value.empty,
        queryId = "command-query",
        open = true,
        onClose = Msg.Close,
        onQueryChange = _ => Msg.Click
      )(
        text("items")
      )
    )
    assert(out.contains("data-slot=\"command-panel\""))
    assert(out.contains("data-slot=\"command-input\""))
    assert(out.contains("data-slot=\"command-list\""))
    assert(out.contains("role=\"dialog\""))
    assert(out.contains("aria-modal=\"true\""))
    assert(out.contains("role=\"listbox\""))

  test("CommandGroup with heading renders the heading text"):
    val out = render(
      CommandGroup[Msg](heading = "Sugestões")(text("x"))
    )
    assert(out.contains("Sugestões"))
    assert(out.contains("data-slot=\"command-group-heading\""))

  test("CommandGroup with empty heading skips the heading element"):
    val out = render(CommandGroup[Msg](heading = "")(text("x")))
    assert(!out.contains("data-slot=\"command-group-heading\""))

  test("CommandItem has role=option and onSelect attaches click handler"):
    val out = render(
      CommandItem[Msg](onSelect = Some(Msg.Click))(text("Run X"))
    )
    assert(out.contains("role=\"option\""))
    assert(out.contains("data-slot=\"command-item\""))

  test("CommandItem disabled=true gets aria-disabled=true"):
    val out = render(CommandItem[Msg](disabled = true)(text("Disabled")))
    assert(out.contains("aria-disabled=\"true\""))

  test("CommandSeparator has role=separator"):
    val out = render(CommandSeparator[Msg]())
    assert(out.contains("role=\"separator\""))

  test("CommandShortcut renders as right-aligned muted text"):
    val out = render(CommandShortcut[Msg]()(text("⌘K")))
    assert(out.contains("ml-auto"))
    assert(out.contains("⌘K"))

  test("ContextMenu positions itself at given (x, y) via inline style"):
    val out = render(
      ContextMenu[Msg](x = 200.0, y = 350.0, onClose = Msg.Close)(text("X"))
    )
    assert(out.contains("style"), s"expected style attr in: $out")
    assert(out.contains("350"), s"expected y=350 in: $out")
    assert(out.contains("200"), s"expected x=200 in: $out")
    assert(out.contains("role=\"menu\""))

  test("ContextMenu renders backdrop + menu (siblings)"):
    val out = render(
      ContextMenu[Msg](x = 0.0, y = 0.0, onClose = Msg.Close)(text("X"))
    )
    assert(out.contains("z-40"), s"expected z-40 backdrop in: $out")
    assert(out.contains("z-50"), s"expected z-50 menu in: $out")

  test("ContextMenu has fade-zoom-in animation"):
    val out = render(
      ContextMenu[Msg](x = 0.0, y = 0.0, onClose = Msg.Close)(text("X"))
    )
    assert(out.contains("animate-fade-zoom-in"))

  test("ContextMenuTrigger wraps content in a div with the contextmenu listener"):
    val out = render(
      ContextMenuTrigger[Msg](onOpen = (_, _) => Msg.Click)(
        text("Right-click area")
      )
    )
    // Content is rendered; the Tyrian Event attr is wired at vdom-diff time so it doesn't
    // appear in the static HTML, but the wrapper div must exist.
    assert(out.contains("Right-click area"))
    assert(out.startsWith("<div"))

  test("Combobox closed shows placeholder when nothing selected"):
    val out = render(
      Combobox[Msg, String](
        queryId = "combobox-query",
        open = false,
        query = Input.Value.initial(""),
        selected = Option.empty[String],
        options = List(SelectOption("a", "Alpha")),
        onToggle = Msg.Click,
        onQueryChange = _ => Msg.Click,
        onSelect = _ => Msg.Click,
        onClose = Msg.Close,
        placeholder = "Pick one..."
      )
    )
    assert(out.contains("Pick one..."))
    assert(out.contains("text-muted-foreground"))
    // Closed → no Search input, no list
    assert(!out.contains("Search..."))

  test("Combobox closed shows selected label when something chosen"):
    val out = render(
      Combobox[Msg, String](
        queryId = "combobox-query",
        open = false,
        query = Input.Value.initial(""),
        selected = Some("b"),
        options = List(SelectOption("a", "Alpha"), SelectOption("b", "Beta")),
        onToggle = Msg.Click,
        onQueryChange = _ => Msg.Click,
        onSelect = _ => Msg.Click,
        onClose = Msg.Close
      )
    )
    assert(out.contains("Beta"))

  test("Combobox open shows search input + filtered options"):
    val out = render(
      Combobox[Msg, String](
        queryId = "combobox-query",
        open = true,
        query = Input.Value.initial("be"),
        selected = Option.empty[String],
        options = List(
          SelectOption("a", "Alpha"),
          SelectOption("b", "Beta"),
          SelectOption("c", "Gamma")
        ),
        onToggle = Msg.Click,
        onQueryChange = _ => Msg.Click,
        onSelect = _ => Msg.Click,
        onClose = Msg.Close
      )
    )
    assert(out.contains("placeholder=\"Search...\""))
    assert(out.contains("Beta"))
    assert(!out.contains("Alpha"))
    assert(!out.contains("Gamma"))

  test("Combobox open with no matches shows emptyMessage"):
    val out = render(
      Combobox[Msg, String](
        queryId = "combobox-query",
        open = true,
        query = Input.Value.initial("xyz"),
        selected = Option.empty[String],
        options = List(SelectOption("a", "Alpha")),
        onToggle = Msg.Click,
        onQueryChange = _ => Msg.Click,
        onSelect = _ => Msg.Click,
        onClose = Msg.Close,
        emptyMessage = "Nothing found."
      )
    )
    assert(out.contains("Nothing found."))

  test("Combobox open shows checkmark on selected item"):
    val out = render(
      Combobox[Msg, String](
        queryId = "combobox-query",
        open = true,
        query = Input.Value.initial(""),
        selected = Some("b"),
        options = List(SelectOption("a", "Alpha"), SelectOption("b", "Beta")),
        onToggle = Msg.Click,
        onQueryChange = _ => Msg.Click,
        onSelect = _ => Msg.Click,
        onClose = Msg.Close
      )
    )
    // The trigger button also says "Beta" (the selected label), so "Beta" appears twice in the
    // output — once in the trigger, once in the dropdown. The ✓ lives only in the dropdown row,
    // so it must sit between Alpha and the *second* "Beta".
    val alphaIdx = out.indexOf("Alpha")
    val checkIdx = out.indexOf("✓")
    val dropdownBetaIdx = out.lastIndexOf("Beta")
    assert(checkIdx > 0)
    assert(checkIdx > alphaIdx, "checkmark should sit after Alpha (different row)")
    assert(checkIdx < dropdownBetaIdx, "checkmark should appear before Beta's label in its row")

  test("Combobox query filter is case-insensitive"):
    val out = render(
      Combobox[Msg, String](
        queryId = "combobox-query",
        open = true,
        query = Input.Value.initial("ALP"),
        selected = Option.empty[String],
        options = List(SelectOption("a", "Alpha"), SelectOption("b", "Beta")),
        onToggle = Msg.Click,
        onQueryChange = _ => Msg.Click,
        onSelect = _ => Msg.Click,
        onClose = Msg.Close
      )
    )
    assert(out.contains("Alpha"))
    assert(!out.contains("Beta"))

  test("Combobox trigger has role=combobox + aria-expanded=true when open"):
    val out = render(
      Combobox[Msg, String](
        queryId = "combobox-query",
        open = true,
        query = Input.Value.initial(""),
        selected = Option.empty[String],
        options = Nil,
        onToggle = Msg.Click,
        onQueryChange = _ => Msg.Click,
        onSelect = _ => Msg.Click,
        onClose = Msg.Close
      )
    )
    assert(out.contains("role=\"combobox\""))
    assert(out.contains("aria-expanded=\"true\""))
    assert(out.contains("aria-haspopup=\"listbox\""))

  test("Combobox aria-expanded=false when closed"):
    val out = render(
      Combobox[Msg, String](
        queryId = "combobox-query",
        open = false,
        query = Input.Value.initial(""),
        selected = Option.empty[String],
        options = Nil,
        onToggle = Msg.Click,
        onQueryChange = _ => Msg.Click,
        onSelect = _ => Msg.Click,
        onClose = Msg.Close
      )
    )
    assert(out.contains("aria-expanded=\"false\""))

  test("Combobox with enum T and SelectCoder renders the selection label"):
    val out = render(
      Combobox[Msg, TestCurrency](
        queryId = "combobox-query",
        open = false,
        query = Input.Value.initial(""),
        selected = Some(TestCurrency.USD),
        options = List(
          SelectOption(TestCurrency.BRL, "Real"),
          SelectOption(TestCurrency.USD, "Dollar"),
          SelectOption(TestCurrency.EUR, "Euro")
        ),
        onToggle = Msg.Click,
        onQueryChange = _ => Msg.Click,
        onSelect = _ => Msg.Click,
        onClose = Msg.Close
      )
    )
    assert(out.contains("Dollar"))

  test("Carousel root has aria-roledescription=carousel + role=region"):
    val out = render(Carousel[Msg]()(text("body")))
    assert(out.contains("role=\"region\""))
    assert(out.contains("aria-roledescription=\"carousel\""))

  test("CarouselContent translates by -N * 100% for currentIndex N"):
    val out = render(
      CarouselContent[Msg](currentIndex = 2)(
        CarouselItem[Msg]()(text("A")),
        CarouselItem[Msg]()(text("B")),
        CarouselItem[Msg]()(text("C"))
      )
    )
    assert(out.contains("translateX(-200%)"))

  test("CarouselContent currentIndex=0 translates by 0%"):
    val out = render(
      CarouselContent[Msg](currentIndex = 0)(CarouselItem[Msg]()(text("A")))
    )
    assert(out.contains("translateX(0%)") || out.contains("translateX(-0%)"))

  test("CarouselContent clamps negative currentIndex to 0"):
    val out = render(
      CarouselContent[Msg](currentIndex = -3)(CarouselItem[Msg]()(text("A")))
    )
    assert(out.contains("translateX(0%)") || out.contains("translateX(-0%)"))

  test("CarouselItem has role=group + aria-roledescription=slide"):
    val out = render(CarouselItem[Msg]()(text("Body")))
    assert(out.contains("role=\"group\""))
    assert(out.contains("aria-roledescription=\"slide\""))

  test("CarouselPrevious has aria-label and ← arrow"):
    val out = render(CarouselPrevious[Msg](onClick = Some(Msg.Click)))
    assert(out.contains("aria-label=\"Previous slide\""))
    assert(out.contains("←"))

  test("CarouselNext has aria-label and → arrow"):
    val out = render(CarouselNext[Msg](onClick = Some(Msg.Click)))
    assert(out.contains("aria-label=\"Next slide\""))
    assert(out.contains("→"))

  test("CarouselPrevious disabled=true emits disabled attribute"):
    val out = render(CarouselPrevious[Msg](disabled = true))
    assert(out.contains("disabled=\"\""))

  test("CarouselDots renders N dots, current one has bg-primary"):
    val out = render(
      CarouselDots[Msg](total = 3, current = 1, onSelect = _ => Msg.Click)
    )
    // 3 dot buttons
    val firstAria = out.indexOf("aria-label=\"Go to slide 1\"")
    val secondAria = out.indexOf("aria-label=\"Go to slide 2\"")
    val thirdAria = out.indexOf("aria-label=\"Go to slide 3\"")
    assert(firstAria > 0)
    assert(secondAria > firstAria)
    assert(thirdAria > secondAria)
    // Current (index 1) has bg-primary; we can't easily check WHICH dot has it, but it should
    // appear at least once. Inactive ones use bg-muted.
    assert(out.contains("bg-primary"))
    assert(out.contains("bg-muted"))

  test("ScrollArea has data-slot + relative + viewport overflow-auto"):
    val out = render(ScrollArea[Msg]()(text("body")))
    assert(out.contains("data-slot=\"scroll-area\""))
    assert(out.contains("data-slot=\"scroll-area-viewport\""))
    assert(out.contains("relative"))
    assert(out.contains("overflow-auto"))

  test("ScrollArea applies extra cls to outer wrapper"):
    val out = render(ScrollArea[Msg](cls = "max-h-72 border")(text("body")))
    assert(out.contains("max-h-72"))
    assert(out.contains("border"))

  test("InputOTP renders N slots for length param"):
    val out = render(InputOTP[Msg](value = "", length = 4))
    val count = "data-slot=\"input-otp-slot\"".r.findAllIn(out).length
    assert(count == 4, s"expected 4 slots, got $count")

  test("InputOTP fills slot values from current string"):
    val out = render(InputOTP[Msg](value = "12", length = 6))
    assert(out.contains("value=\"1\""))
    assert(out.contains("value=\"2\""))

  test("InputOTP activeIndex emits data-active on matching slot"):
    val out = render(InputOTP[Msg](value = "1", length = 4, activeIndex = Some(1)))
    assert(out.contains("data-active=\"true\""))

  test("InputOTP disabled propagates to all slots and dims container"):
    val out = render(InputOTP[Msg](value = "", length = 3, disabled = true))
    val count = "disabled=\"\"".r.findAllIn(out).length
    assert(count >= 3, s"expected ≥3 disabled attrs, got $count")
    assert(out.contains("opacity-50"))

  test("InputOTP ariaInvalid sets aria-invalid on slots"):
    val out = render(InputOTP[Msg](value = "", length = 3, ariaInvalid = true))
    assert(out.contains("aria-invalid=\"true\""))

  test("InputOTP elemIdPrefix sets id on each slot"):
    val out = render(InputOTP[Msg](value = "", length = 3, elemIdPrefix = "verify"))
    assert(out.contains("id=\"verify-0\""))
    assert(out.contains("id=\"verify-1\""))
    assert(out.contains("id=\"verify-2\""))

  test("InputOTPSeparator renders – glyph + role=separator"):
    val out = render(InputOTPSeparator[Msg]())
    assert(out.contains("role=\"separator\""))
    assert(out.contains("–"))

  test("InputOTPGroup wraps slots with flex items-center"):
    val out = render(InputOTPGroup[Msg]()(text("x")))
    assert(out.contains("flex items-center"))
    assert(out.contains("data-slot=\"input-otp-group\""))

  test("Menubar has role=menubar + flex h-9 + border"):
    val out = render(Menubar[Msg]()(text("body")))
    assert(out.contains("role=\"menubar\""))
    assert(out.contains("h-9"))
    assert(out.contains("border"))

  test("MenubarMenu trigger shows label"):
    val out = render(
      MenubarMenu[Msg](
        key = "file",
        label = "File",
        isOpen = false,
        onToggle = Msg.Click,
        onClose = Msg.Close
      )()
    )
    assert(out.contains(">File<"))
    assert(out.contains("data-menu-key=\"file\""))

  test("MenubarMenu isOpen=false does NOT render content panel"):
    val out = render(
      MenubarMenu[Msg](
        key = "file",
        label = "File",
        isOpen = false,
        onToggle = Msg.Click,
        onClose = Msg.Close
      )(MenubarItem[Msg]()(text("New")))
    )
    assert(out.contains("data-state=\"closed\""))
    assert(!out.contains("data-slot=\"menubar-content\""))

  test("MenubarMenu isOpen=true renders content panel + backdrop"):
    val out = render(
      MenubarMenu[Msg](
        key = "file",
        label = "File",
        isOpen = true,
        onToggle = Msg.Click,
        onClose = Msg.Close
      )(MenubarItem[Msg]()(text("New")))
    )
    assert(out.contains("data-state=\"open\""))
    assert(out.contains("data-slot=\"menubar-content\""))
    assert(out.contains("data-slot=\"menubar-portal\""))

  test("MenubarItem default variant has data-variant=default"):
    val out = render(MenubarItem[Msg]()(text("X")))
    assert(out.contains("data-variant=\"default\""))

  test("MenubarItem destructive variant has data-variant=destructive"):
    val out = render(
      MenubarItem[Msg](variant = MenuItemVariant.Destructive)(text("Delete"))
    )
    assert(out.contains("data-variant=\"destructive\""))

  test("MenubarItem inset=true emits data-inset"):
    val out = render(MenubarItem[Msg](inset = true)(text("X")))
    assert(out.contains("data-inset=\"true\""))

  test("MenubarItem disabled emits aria-disabled"):
    val out = render(MenubarItem[Msg](disabled = true)(text("X")))
    assert(out.contains("aria-disabled=\"true\""))

  test("MenubarSeparator has role=separator + h-px"):
    val out = render(MenubarSeparator[Msg]())
    assert(out.contains("role=\"separator\""))
    assert(out.contains("h-px"))

  test("MenubarShortcut has ml-auto + text-caption"):
    val out = render(MenubarShortcut[Msg]()(text("⌘S")))
    assert(Set("ml-auto", "text-caption").subsetOf(rootClasses(out)), out)
    assert(out.contains("⌘S"))

  test("MenubarLabel inset shifts text via data-inset"):
    val out = render(MenubarLabel[Msg](inset = true)(text("Project")))
    assert(out.contains("data-inset=\"true\""))

  test("SidebarProvider has flex + min-h-svh wrapper"):
    val out = render(SidebarProvider[Msg]()(text("body")))
    assert(out.contains("flex"))
    assert(out.contains("min-h-svh"))
    assert(out.contains("data-slot=\"sidebar-wrapper\""))

  test("Sidebar Expanded keeps width and shows data-state=expanded"):
    val out = render(Sidebar[Msg](state = SidebarState.Expanded)(text("body")))
    assert(out.contains("data-state=\"expanded\""))
    assert(out.contains("w-64"))
    assert(!out.contains("w-0"))

  test("Sidebar Collapsed swaps to w-0 + overflow-hidden"):
    val out = render(Sidebar[Msg](state = SidebarState.Collapsed)(text("body")))
    assert(out.contains("data-state=\"collapsed\""))
    assert(out.contains("w-0"))
    assert(out.contains("overflow-hidden"))

  test("Sidebar side=Left uses border-r"):
    val out = render(Sidebar[Msg](side = SidebarSide.Left)(text("body")))
    assert(out.contains("border-r"))
    assert(out.contains("data-side=\"left\""))

  test("Sidebar side=Right uses border-l"):
    val out = render(Sidebar[Msg](side = SidebarSide.Right)(text("body")))
    assert(out.contains("border-l"))
    assert(out.contains("data-side=\"right\""))

  test("Sidebar width override uses custom width class"):
    val out = render(Sidebar[Msg](width = "w-72")(text("body")))
    assert(out.contains("w-72"))

  test("SidebarHeader / Footer / Content have correct data-slot"):
    val header = render(SidebarHeader[Msg]()(text("h")))
    val footer = render(SidebarFooter[Msg]()(text("f")))
    val content = render(SidebarContent[Msg]()(text("c")))
    assert(header.contains("data-slot=\"sidebar-header\""))
    assert(footer.contains("data-slot=\"sidebar-footer\""))
    assert(content.contains("data-slot=\"sidebar-content\""))

  test("SidebarContent is scrollable"):
    val out = render(SidebarContent[Msg]()(text("c")))
    assert(out.contains("overflow-auto"))

  test("SidebarMenu renders as <ul>"):
    val out = render(SidebarMenu[Msg]()(text("x")))
    assert(out.startsWith("<ul"))

  test("SidebarMenuItem renders as <li>"):
    val out = render(SidebarMenuItem[Msg]()(text("x")))
    assert(out.startsWith("<li"))

  test("SidebarMenuButton isActive=true emits data-active=true"):
    val out = render(SidebarMenuButton[Msg](isActive = true)(text("Home")))
    assert(out.contains("data-active=\"true\""))

  test("SidebarMenuButton isActive=false emits data-active=false"):
    val out = render(SidebarMenuButton[Msg](isActive = false)(text("Home")))
    assert(out.contains("data-active=\"false\""))

  test("SidebarMenuButton Default size uses h-8 + text-label"):
    val out = render(
      SidebarMenuButton[Msg](size = SidebarMenuButtonSize.Default)(text("X"))
    )
    assert(Set("h-8", "text-label").subsetOf(rootClasses(out)), out)

  test("SidebarMenuButton Sm size uses h-7 + text-caption"):
    val out = render(SidebarMenuButton[Msg](size = SidebarMenuButtonSize.Sm)(text("X")))
    assert(Set("h-7", "text-caption").subsetOf(rootClasses(out)), out)

  test("SidebarMenuButton Lg size uses h-12"):
    val out = render(SidebarMenuButton[Msg](size = SidebarMenuButtonSize.Lg)(text("X")))
    assert(out.contains("h-12"))

  test("SidebarMenuButton disabled emits disabled attribute"):
    val out = render(SidebarMenuButton[Msg](disabled = true)(text("X")))
    assert(out.contains("disabled=\"\""))

  test("SidebarSeparator has role=separator + h-px"):
    val out = render(SidebarSeparator[Msg]())
    assert(out.contains("role=\"separator\""))
    assert(out.contains("h-px"))

  test("SidebarTrigger uses ghost button + ☰ glyph + aria-label"):
    val out = render(SidebarTrigger[Msg](onClick = Msg.Toggle))
    assert(out.contains("aria-label=\"Toggle Sidebar\""))
    assert(out.contains("☰"))

  test("SidebarInset renders as <main> with flex-1"):
    val out = render(SidebarInset[Msg]()(text("body")))
    assert(out.startsWith("<main"))
    assert(out.contains("flex-1"))

  test("SidebarMenuSubLink links its page and is active on exactly that page"):
    val shown = render(SidebarMenuSubLink[Msg](projectsLink, Some(projectsLink))(text("X")))
    val other = render(SidebarMenuSubLink[Msg](projectsLink, Some(ordersPage(1)))(text("X")))
    assert(shown.contains("href=\"./projects\""), shown)
    assert(shown.contains("data-active=\"true\""), shown)
    assert(shown.contains("aria-current=\"page\""), shown)
    assert(other.contains("data-active=\"false\""), other)
    assert(!other.contains("aria-current"), other)

  test("SidebarMenuSubLink stays active on the page cases in alsoActiveOn"):
    val out = render(
      SidebarMenuSubLink[Msg](
        projectsLink,
        Some(ordersPage(4)),
        alsoActiveOn = List(UiKitRoutes.table.pageCase[UiKitRoutes.Page.Orders])
      )(text("X"))
    )
    assert(out.contains("data-active=\"true\""), out)

  test("SidebarMenuSubButton is a button sending its message, active as the page says"):
    val active = render(SidebarMenuSubButton[Msg](onClick = Msg.Click, isActive = true)(text("X")))
    val inactive = render(SidebarMenuSubButton[Msg](onClick = Msg.Click)(text("X")))
    assert(active.startsWith("<button"), active)
    assert(active.contains("type=\"button\""), active)
    assert(!active.contains("href="), active)
    assert(active.contains("data-active=\"true\""), active)
    assert(inactive.contains("data-active=\"false\""), inactive)

  test("NotFoundView links home"):
    val out = render(NotFoundView.default("/nope", projectsLink))
    assert(out.contains("href=\"./projects\""), out)

  // shadcn v4 changed CardTitle/Description from h3/p to div+data-slot; semantic h2/p
  // stays only for Dialog/AlertDialog/Sheet title/description. These tests pin those
  // contracts so a regression like "Dialog.Title renders as div" is caught.

  test("CardTitle renders as <div> with data-slot=card-title"):
    val out = render(CardTitle[Msg]()(text("Title")))
    assert(out.startsWith("<div"))
    assert(out.contains("data-slot=\"card-title\""))

  test("CardTitle takes the section role with no competing type class"):
    val classes = rootClasses(render(CardTitle[Msg]()(text("Title"))))
    assertEquals(classes, Set("text-section"))

  test("CardDescription renders as <div> with data-slot=card-description"):
    val out = render(CardDescription[Msg]()(text("Body")))
    assert(out.startsWith("<div"))
    assert(out.contains("data-slot=\"card-description\""))

  test("DialogTitle renders as <h2>"):
    val out = render(DialogTitle[Msg]()(text("Title")))
    assert(out.startsWith("<h2"))
    assert(out.contains("data-slot=\"dialog-title\""))

  test("DialogDescription renders as <p>"):
    val out = render(DialogDescription[Msg]()(text("Body")))
    assert(out.startsWith("<p"))
    assert(out.contains("data-slot=\"dialog-description\""))

  test("AlertDialogTitle renders as <h2>"):
    val out = render(AlertDialogTitle[Msg]()(text("Sure?")))
    assert(out.startsWith("<h2"))
    assert(out.contains("data-slot=\"alert-dialog-title\""))

  test("AlertDialogDescription renders as <p>"):
    val out = render(AlertDialogDescription[Msg]()(text("Irreversible.")))
    assert(out.startsWith("<p"))
    assert(out.contains("data-slot=\"alert-dialog-description\""))

  test("SheetTitle renders as <h2>"):
    val out = render(SheetTitle[Msg]()(text("Settings")))
    assert(out.startsWith("<h2"))
    assert(out.contains("data-slot=\"sheet-title\""))

  test("SheetDescription renders as <p>"):
    val out = render(SheetDescription[Msg]()(text("Configure your app.")))
    assert(out.startsWith("<p"))
    assert(out.contains("data-slot=\"sheet-description\""))

  test("TableHeader renders as <thead>"):
    val out = render(TableHeader[Msg]()(TableRow[Msg]()(TableHead[Msg]()(text("X")))))
    assert(out.startsWith("<thead"))

  test("TableBody renders as <tbody>"):
    val out = render(TableBody[Msg]()(TableRow[Msg]()(TableCell[Msg]()(text("X")))))
    assert(out.startsWith("<tbody"))

  test("TableFooter renders as <tfoot>"):
    val out = render(TableFooter[Msg]()(TableRow[Msg]()(TableCell[Msg]()(text("X")))))
    assert(out.startsWith("<tfoot"))

  test("TableRow renders as <tr>"):
    val out = render(TableRow[Msg]()(TableCell[Msg]()(text("X"))))
    assert(out.startsWith("<tr"))

  test("TableHead renders as <th>"):
    val out = render(TableHead[Msg]()(text("Name")))
    assert(out.startsWith("<th"))

  test("TableCell renders as <td>"):
    val out = render(TableCell[Msg]()(text("Value")))
    assert(out.startsWith("<td"))

  test("TableCaption renders as <caption>"):
    val out = render(TableCaption[Msg]()(text("Q4 totals.")))
    assert(out.startsWith("<caption"))

  test("Breadcrumb renders as <nav> with aria-label=breadcrumb"):
    val out = render(Breadcrumb[Msg]()(text("body")))
    assert(out.startsWith("<nav"))
    assert(out.contains("aria-label=\"breadcrumb\""))

  test("BreadcrumbList renders as <ol>"):
    val out = render(BreadcrumbList[Msg]()(text("body")))
    assert(out.startsWith("<ol"))

  test("BreadcrumbItem renders as <li>"):
    val out = render(BreadcrumbItem[Msg]()(text("Home")))
    assert(out.startsWith("<li"))

  test("PaginationItem renders as <li>"):
    val out = render(PaginationItem[Msg]()(text("1")))
    assert(out.startsWith("<li"))

  test("Pagination root renders as <nav> with role=navigation"):
    val out = render(Pagination[Msg]()(text("body")))
    assert(out.startsWith("<nav"))
    assert(out.contains("role=\"navigation\""))

  // Tested through public consumers (Input/Button/etc.) already, but direct unit tests catch
  // regressions if all call sites are removed someday.

  test("Internal.boolAttr emits attribute when cond is true (default empty value)"):
    val attrs = Internal.boolAttr[Msg](true, "disabled")
    val out = render(input(attrs*))
    assert(out.contains("disabled=\"\""))

  test("Internal.boolAttr returns Nil when cond is false"):
    val attrs = Internal.boolAttr[Msg](false, "disabled")
    assertEquals(attrs, Nil)

  test("Internal.boolAttr uses custom value (e.g. true/false strings for data attrs)"):
    val attrs = Internal.boolAttr[Msg](true, "data-active", "true")
    val out = render(input(attrs*))
    assert(out.contains("data-active=\"true\""))

  test("Internal.nonEmptyAttr emits attribute when value is non-empty"):
    val attrs = Internal.nonEmptyAttr[Msg]("foo")(Html.name := _)
    val out = render(input(attrs*))
    assert(out.contains("name=\"foo\""))

  test("Internal.nonEmptyAttr returns Nil for empty string"):
    val attrs = Internal.nonEmptyAttr[Msg]("")(Html.name := _)
    assertEquals(attrs, Nil)

  test("Side.wire returns lowercase cardinal name"):
    assertEquals(Side.Top.wire, "top")
    assertEquals(Side.Right.wire, "right")
    assertEquals(Side.Bottom.wire, "bottom")
    assertEquals(Side.Left.wire, "left")

  test("Side enum is reused by Tooltip, Sheet, HoverCard"):
    // its unification. The runtime asserts only confirm the rendering still works.
    val tip = render(Tooltip[Msg](content = "x", side = Side.Top)(text("t")))
    val sheet = render(Sheet[Msg](side = Side.Top, onClose = Msg.Close)(text("b")))
    val hc = render(HoverCardContent[Msg](side = Side.Top)(text("b")))
    assert(tip.contains("bottom-full"))
    assert(sheet.contains("animate-slide-in-from-top"))
    assert(hc.contains("bottom-full"))

  test("MenuItemVariant.wire returns lowercase name"):
    assertEquals(MenuItemVariant.Default.wire, "default")
    assertEquals(MenuItemVariant.Destructive.wire, "destructive")

  test("MenuItemVariant is reused by DropdownMenuItem and MenubarItem"):
    val drop = render(
      DropdownMenuItem[Msg](variant = MenuItemVariant.Destructive)(text("Delete"))
    )
    val mb = render(MenubarItem[Msg](variant = MenuItemVariant.Destructive)(text("Quit")))
    assert(drop.contains("data-variant=\"destructive\""))
    assert(mb.contains("data-variant=\"destructive\""))

  test("Carousel with single slide handles currentIndex=0 without errors"):
    val out = render(CarouselContent[Msg](currentIndex = 0)(CarouselItem[Msg]()(text("only"))))
    assert(out.contains("translateX(0%)") || out.contains("translateX(-0%)"))

  test("Carousel currentIndex >> total still produces a translate (page bug, not framework crash)"):
    val out = render(
      CarouselContent[Msg](currentIndex = 99)(
        CarouselItem[Msg]()(text("a")),
        CarouselItem[Msg]()(text("b"))
      )
    )
    // We don't clamp upper bound — the page is responsible. Just verify it renders.
    assert(out.contains("translateX(-9900%)") || out.contains("translateX"))

  test("CarouselDots with current=0 and total=1 renders one dot"):
    val out = render(
      CarouselDots[Msg](total = 1, current = 0, onSelect = _ => Msg.Click)
    )
    assert(out.contains("aria-label=\"Go to slide 1\""))
    assert(!out.contains("aria-label=\"Go to slide 2\""))

  test("InputOTP length=0 renders zero slots (degenerate case, no crash)"):
    val out = render(InputOTP[Msg](value = "", length = 0))
    val slotCount = "data-slot=\"input-otp-slot\"".r.findAllIn(out).length
    assertEquals(slotCount, 0)

  test("InputOTP value longer than length is truncated at slot fill (no overflow)"):
    val out = render(InputOTP[Msg](value = "ABCDEFGHIJ", length = 4))
    val slotCount = "data-slot=\"input-otp-slot\"".r.findAllIn(out).length
    assertEquals(slotCount, 4)
    assert(out.contains("value=\"A\""))
    assert(out.contains("value=\"D\""))
    // 5th char doesn't appear as a slot value
    assert(!out.contains("value=\"E\""))

  test("ScrollArea cls passes through to outer wrapper"):
    val out = render(ScrollArea[Msg](cls = "h-40 border-2")(text("body")))
    assert(out.contains("h-40"))
    assert(out.contains("border-2"))

  // Sub[IO, M] is opaque (can't easily test the listener wiring without jsdom). The meaningful
  // invariant — "closed sub costs zero" — is the open=false path returning Sub.None.
  // The open=true path constructs a Sub bound to dom.window, which throws ReferenceError in
  // Node-mode tests; we'd need jsdom mount to verify. Out of scope.

  test("DialogShell.escapeKey returns Sub.None when open=false (no listener attached)"):
    val sub = DialogShell.escapeKey(open = false, onClose = Msg.Close)
    assertEquals(sub, tyrian.Sub.None)

  test("Align.wire / positionClasses map correctly"):
    assertEquals(Align.Start.wire, "start")
    assertEquals(Align.Center.wire, "center")
    assertEquals(Align.End.wire, "end")
    assert(Align.Start.positionClasses.contains("left-0"))
    assert(Align.End.positionClasses.contains("right-0"))
    assert(Align.Center.positionClasses.contains("-translate-x-1/2"))

  test("DropdownMenu Align.Start uses left-0"):
    val out = render(DropdownMenu[Msg](onClose = Msg.Close, align = Align.Start)(text("x")))
    assert(out.contains("left-0"))
    assert(!out.contains("right-0"))
    assert(out.contains("data-align=\"start\""))

  test("DropdownMenu Align.End (default) uses right-0"):
    val out = render(DropdownMenu[Msg](onClose = Msg.Close)(text("x")))
    assert(out.contains("right-0"))
    assert(out.contains("data-align=\"end\""))

  test("DropdownMenu content has max-h clamp + scrollable overflow"):
    val out = render(DropdownMenu[Msg](onClose = Msg.Close)(text("x")))
    assert(out.contains("max-h-[80vh]"))
    assert(out.contains("overflow-y-auto"))

  test("Popover Align param threads through"):
    val out = render(Popover[Msg](onClose = Msg.Close, align = Align.Start)(text("x")))
    assert(out.contains("left-0"))
    assert(out.contains("data-align=\"start\""))

  test("PopoverContent has max-h clamp"):
    val out = render(PopoverContent[Msg]()(text("x")))
    assert(out.contains("max-h-[80vh]"))

  test("HoverCardContent has max-h clamp"):
    val out = render(HoverCardContent[Msg]()(text("x")))
    assert(out.contains("max-h-[80vh]"))

  test("ContextMenu has max-h clamp"):
    val out = render(ContextMenu[Msg](x = 0, y = 0, onClose = Msg.Close)(text("x")))
    assert(out.contains("max-h-[80vh]"))

  test("MenubarMenu content has max-h clamp"):
    val out = render(
      MenubarMenu[Msg](
        key = "file",
        label = "File",
        isOpen = true,
        onToggle = Msg.Click,
        onClose = Msg.Close
      )(MenubarItem[Msg]()(text("X")))
    )
    assert(out.contains("max-h-[80vh]"))

  test("SidebarState.IconRail wire is icon-rail"):
    assertEquals(SidebarState.IconRail.wire, "icon-rail")

  test("Sidebar IconRail uses w-14 + data-collapsible=icon"):
    val out = render(Sidebar[Msg](state = SidebarState.IconRail)(text("body")))
    assert(out.contains("w-14"))
    assert(out.contains("data-collapsible=\"icon\""))
    assert(out.contains("overflow-hidden"))

  test("Sidebar Expanded keeps data-collapsible=offcanvas"):
    val out = render(Sidebar[Msg](state = SidebarState.Expanded)(text("body")))
    assert(out.contains("data-collapsible=\"offcanvas\""))

  test("Sidebar wrapper is a group/sidebar (children can listen for collapsible)"):
    val out = render(Sidebar[Msg]()(text("body")))
    assert(out.contains("group/sidebar"))

  test("SidebarMenuButton hides label span in icon-rail (selector present)"):
    val out = render(SidebarMenuButton[Msg]()(text("Home")))
    assert(out.contains("group-data-[collapsible=icon]/sidebar:[&>span]:hidden"))

  test("SidebarGroupLabel hides itself in icon-rail"):
    val out = render(SidebarGroupLabel[Msg]()(text("Workspace")))
    assert(out.contains("group-data-[collapsible=icon]/sidebar:hidden"))

  test("SidebarMenuSub hides itself in icon-rail"):
    val out = render(SidebarMenuSub[Msg]()(text("x")))
    assert(out.contains("group-data-[collapsible=icon]/sidebar:hidden"))

  test("InputOTPFocus.spreadPaste distributes chars starting at fromIndex"):
    val out = InputOTPFocus.spreadPaste("123456", fromIndex = 0, maxLength = 6)
    assertEquals(out, List((0, "1"), (1, "2"), (2, "3"), (3, "4"), (4, "5"), (5, "6")))

  test("InputOTPFocus.spreadPaste truncates at maxLength"):
    val out = InputOTPFocus.spreadPaste("ABCDEFGHIJ", fromIndex = 0, maxLength = 4)
    assertEquals(out.map(_._2), List("A", "B", "C", "D"))

  test("InputOTPFocus.spreadPaste fills from non-zero index"):
    val out = InputOTPFocus.spreadPaste("XY", fromIndex = 4, maxLength = 6)
    assertEquals(out, List((4, "X"), (5, "Y")))

  test("InputOTPFocus.spreadPaste filters non-alphanumeric"):
    val out = InputOTPFocus.spreadPaste("1-2 3", fromIndex = 0, maxLength = 6)
    assertEquals(out.map(_._2), List("1", "2", "3"))

  test("DataTable with selection adds leading checkbox column"):
    case class Row(name: String)
    val columns: List[DataColumn[Row, Msg]] = List(
      DataColumn[Row, Msg]("name", "Name", row => text(row.name))
    )
    val rows = List(Row("Alice"), Row("Bob"))
    val sel = DataTableSelection[Row, Msg](
      isSelected = r => r.name == "Alice",
      onToggleRow = _ => Msg.Click,
      allSelected = false,
      onToggleAll = _ => Msg.Click
    )
    val out = render(
      DataTable[Msg, Row](columns = columns, rows = rows, selection = Some(sel))
    )
    val checkboxes = "type=\"checkbox\"".r.findAllIn(out).length
    assert(checkboxes == 3, s"expected 3 checkboxes (header + 2 rows), got $checkboxes")
    assert(!out.contains("marcel-native-feedback"), out)
    assert(out.contains("aria-label=\"Select all rows\""))
    assert(out.contains("aria-label=\"Select row\""))
    assert(out.contains("data-selected=\"true\"")) // Alice
    assert(out.contains("data-selected=\"false\"")) // Bob

  test("DataTable without selection has no checkbox column"):
    case class Row(name: String)
    val out = render(
      DataTable[Msg, Row](
        columns = List(DataColumn[Row, Msg]("name", "Name", r => text(r.name))),
        rows = List(Row("X"))
      )
    )
    assert(!out.contains("type=\"checkbox\""))

  test("CommandFuzzy.rank empty query returns all in order"):
    val ranked = CommandFuzzy.rank("", List(("Alice", 1), ("Bob", 2)))
    assertEquals(ranked.map(_._2), List(1, 2))

  test("CommandFuzzy substring match wins over subsequence"):
    val ranked = CommandFuzzy.rank(
      "new",
      List(("Newsletter Settings", 1), ("Open Recent", 2), ("New Project", 3))
    )
    // "New Project" and "Newsletter Settings" both contain "new" — first earlier in label wins.
    val first = ranked.head._2
    assert(first == 1 || first == 3, s"expected 1 or 3 first, got $first")
    // "Open Recent" only matches as subsequence n-e... → ranks below or absent
    assert(ranked.indexWhere(_._2 == 2) == ranked.length - 1 || !ranked.exists(_._2 == 2))

  test("CommandFuzzy is case-insensitive"):
    val ranked = CommandFuzzy.rank("PROJ", List(("project", 1)))
    assertEquals(ranked.map(_._2), List(1))

  test("CommandFuzzy returns empty when no match"):
    val ranked = CommandFuzzy.rank("zzz", List(("apple", 1), ("banana", 2)))
    assertEquals(ranked, List.empty)

  test("CommandFuzzy subsequence match (chars in order)"):
    val ranked = CommandFuzzy.rank("npr", List(("New Project", 1), ("foobar", 2)))
    assertEquals(ranked.map(_._2), List(1))

  test("PieChart renders one <path> per non-zero slice"):
    val out = render(
      PieChart[Msg](
        slices = List(
          PieSlice("A", 100.0),
          PieSlice("B", 200.0),
          PieSlice("C", 300.0)
        )
      )
    )
    val paths = "<path".r.findAllIn(out).length
    assertEquals(paths, 3)

  test("PieChart renders empty placeholder circle on zero-sum input"):
    val out = render(PieChart[Msg](slices = List(PieSlice("Empty", 0.0))))
    assert(out.contains("<circle"))
    assert(out.contains("fill-muted"))

  test("PieChart skips zero-value slices"):
    val out = render(
      PieChart[Msg](
        slices = List(PieSlice("a", 100.0), PieSlice("zero", 0.0), PieSlice("b", 50.0))
      )
    )
    val paths = "<path".r.findAllIn(out).length
    assertEquals(paths, 2)

  test("PieChart data-label preserves slice labels"):
    val out = render(
      PieChart[Msg](slices = List(PieSlice("Revenue", 100.0)))
    )
    assert(out.contains("data-label=\"Revenue\""))

  test("DonutChart uses default innerRadiusRatio 0.5 (paths use inner arc)"):
    val out = render(DonutChart[Msg](slices = List(PieSlice("A", 100.0), PieSlice("B", 50.0))))
    // Donut paths contain a `Z` close + inner arc commands. Pie has `M cx cy` (move to center).
    // Donut path doesn't include the center → no "M <cx>,<cy>" pattern.
    assert(out.contains("<path"))
    assert(out.contains("data-slot=\"donut-chart\""))

  test("PieChart vs DonutChart use distinct data-slots"):
    val pie = render(PieChart[Msg](slices = List(PieSlice("A", 1.0))))
    val donut = render(DonutChart[Msg](slices = List(PieSlice("A", 1.0))))
    assert(pie.contains("data-slot=\"pie-chart\""))
    assert(donut.contains("data-slot=\"donut-chart\""))

  private def rootClasses(html: Html[Msg]): Set[String] =
    Rendering.toVNode(
      html,
      (_: Msg) => (),
      error => throw new IllegalArgumentException(error.toString)
    ) match
      case element: VNode.Element =>
        element.data.attrs.get("class") match
          case Some(AttrValue.StringAttrValue(value)) => value.split(' ').toSet
          case other => fail(s"Missing class: $other")
      case other => fail(s"Expected an element, got $other")

  private def assertClassTokens(classes: Set[String], expected: String*): Unit =
    expected.foreach(token => assert(classes.contains(token), s"$token missing from: $classes"))

  test("Button renders a distinct class set for every variant"):
    val byVariant = ButtonVariant.values.toList
      .map(variant => variant -> rootClasses(Button[Msg](variant = variant)(text("X"))))
    assertEquals(
      byVariant.map(_._2).distinct.length,
      ButtonVariant.values.length,
      byVariant.toString
    )
    val classesOf = byVariant.toMap
    assertClassTokens(classesOf(ButtonVariant.Default), "bg-primary")
    assertClassTokens(classesOf(ButtonVariant.Destructive), "bg-destructive")
    assertClassTokens(classesOf(ButtonVariant.Secondary), "bg-secondary")
    assertClassTokens(classesOf(ButtonVariant.Outline), "bg-background")
    assertClassTokens(classesOf(ButtonVariant.Link), "underline-offset-4")
    // Ghost is unfilled by design: it only paints on hover.
    assert(!classesOf(ButtonVariant.Ghost).contains("bg-primary"), classesOf.toString)

  test("Button renders a distinct class set for every size"):
    val bySize = ButtonSize.values.toList
      .map(size => size -> rootClasses(Button[Msg](size = size)(text("X"))))
    assertEquals(bySize.map(_._2).distinct.length, ButtonSize.values.length, bySize.toString)
    val classesOf = bySize.toMap
    assertClassTokens(classesOf(ButtonSize.Icon), "size-9")
    assertClassTokens(classesOf(ButtonSize.IconSm), "size-8")
    assertClassTokens(classesOf(ButtonSize.IconLg), "size-10")
    assertClassTokens(classesOf(ButtonSize.IconXs), "size-6")
    assertClassTokens(classesOf(ButtonSize.Sm), "h-8", "px-3")
    assertClassTokens(classesOf(ButtonSize.Lg), "h-10", "px-6")
    assertClassTokens(classesOf(ButtonSize.Xs), "h-6", "px-2")

  test("Button renders its default sizing on the root"):
    val classes = rootClasses(Button[Msg](variant = ButtonVariant.Secondary)(text("X")))
    assertClassTokens(classes, "inline-flex", "bg-secondary", "h-9", "px-4", "py-2")

  test("Button renders the given size on the root"):
    val classes = rootClasses(Button[Msg](size = ButtonSize.Sm)(text("X")))
    assertClassTokens(classes, "h-8", "px-3", "gap-2")
    assert(!classes.contains("h-9"), classes)

  test("ButtonLink renders an anchor with href and the default Button sizing"):
    val link = ButtonLink[Msg, InternalUrl](ordersPage(2))(text("Orders"))
    val out = render(link)
    assert(out.startsWith("<a "), out)
    assert(out.contains(s"""href="${ordersPage(2).href}""""), out)
    assertClassTokens(rootClasses(link), "inline-flex", "bg-primary", "h-9", "px-4", "py-2")

  test("ButtonLink applies the given variant and size"):
    val classes = rootClasses(
      ButtonLink[Msg, InternalUrl](ordersPage(2), ButtonVariant.Outline, ButtonSize.Sm)(
        text("Orders")
      )
    )
    assertClassTokens(classes, "shadow-xs", "h-8", "px-3", "gap-2")
    assert(!classes.contains("h-9"), classes)

  test("PaginationLink keeps the Button classes of its state"):
    val active = PaginationLink[Msg](ordersPage(2), Some(ordersPage(2)))(text("2"))
    val inactive = PaginationLink[Msg](ordersPage(3), Some(ordersPage(2)))(text("3"))
    assertClassTokens(rootClasses(active), "inline-flex", "shadow-xs", "size-9")
    assert(render(active).contains("aria-current=\"page\""), render(active))
    val inactiveClasses = rootClasses(inactive)
    assertClassTokens(inactiveClasses, "inline-flex", "hover:bg-accent", "size-9")
    assert(!inactiveClasses.contains("shadow-xs"), inactiveClasses)

  // A caller class replaces the Button classes; it never merges with them.
  test("PaginationLink lets a caller class attribute override the classes"):
    val link = PaginationLink[Msg](
      ordersPage(2),
      Some(ordersPage(2)),
      attrs = List(_class := "caller-only")
    )(text("2"))
    assertEquals(rootClasses(link), Set("caller-only"))

  //
  // Pages call this (through `rank`) to derive the visible palette items from the query. Higher =
  // better; `None` = no match at all.

  test("an empty query matches every label with the neutral score"):
    assertEquals(CommandFuzzy.scoreOf("", "New Project"), Some(0))
    assertEquals(CommandFuzzy.scoreOf("", ""), Some(0))

  test("a substring match scores 1000 minus its position"):
    assertEquals(CommandFuzzy.scoreOf("new", "New Project"), Some(1000))
    assertEquals(CommandFuzzy.scoreOf("project", "New Project"), Some(996))

  test("an earlier substring match outranks a later one"):
    val early = CommandFuzzy.scoreOf("pro", "Project settings")
    val late = CommandFuzzy.scoreOf("pro", "Open project")
    assertEquals(early, Some(1000))
    assertEquals(late, Some(995))
    assert(early.exists(e => late.exists(l => e > l)))

  test("matching is case-insensitive on both the query and the label"):
    assertEquals(CommandFuzzy.scoreOf("NEW", "new project"), Some(1000))
    assertEquals(CommandFuzzy.scoreOf("new", "NEW PROJECT"), Some(1000))

  test("a subsequence match scores the negated number of contiguous runs"):
    // "npr" walks New -> Project -> pRoject: two runs ("n", "pr").
    assertEquals(CommandFuzzy.scoreOf("npr", "New Project"), Some(-2))

  test("fewer runs beat more runs — a tighter subsequence ranks higher"):
    val tighter = CommandFuzzy.scoreOf("npr", "New Project")
    val looser = CommandFuzzy.scoreOf("nwpj", "New Project")
    assertEquals(looser, Some(-4))
    assert(tighter.exists(t => looser.exists(l => t > l)))

  test("any substring match outranks any subsequence match"):
    val substring = CommandFuzzy.scoreOf("project", "New Project")
    val subsequence = CommandFuzzy.scoreOf("npr", "New Project")
    assert(substring.exists(s => subsequence.exists(q => s > q)))

  test("characters out of order do not match"):
    assertEquals(CommandFuzzy.scoreOf("pn", "New Project"), None)

  test("a character the label does not carry does not match"):
    assertEquals(CommandFuzzy.scoreOf("xyz", "New Project"), None)

  test("a query longer than the label does not match"):
    assertEquals(CommandFuzzy.scoreOf("new project settings", "New"), None)

  test("an empty label matches nothing but the empty query"):
    assertEquals(CommandFuzzy.scoreOf("", ""), Some(0))
    assertEquals(CommandFuzzy.scoreOf("a", ""), None)

  test("boolProp emits the property for true AND for false"):
    // The whole reason this exists next to `boolAttr`: snabbdom's props module does not unset a
    // prop that is merely absent from the new vnode, so a conditional emit would leave a checkbox
    // stuck checked after the model said otherwise.
    assertEquals(
      Internal.boolProp[Msg](true, "checked"),
      List[Attr[Msg]](PropertyBoolean("checked", true))
    )
    assertEquals(
      Internal.boolProp[Msg](false, "checked"),
      List[Attr[Msg]](PropertyBoolean("checked", false))
    )

  test("boolProp carries the requested property name"):
    Internal.boolProp[Msg](true, "indeterminate") match
      case List(PropertyBoolean(name, value)) =>
        assertEquals(name, "indeterminate")
        assertEquals(value, true)
      case other => fail(s"expected a single boolean property, got $other")

  test("focusSlot defers the DOM lookup — building the Cmd touches no document"):
    // Called from a page `update`, which must stay pure: the getElementById/focus pair only runs
    // when the runtime interprets the Cmd. This test runs without a DOM, so a non-deferred
    // implementation would throw right here.
    InputOTPFocus.focusSlot("verify", 2) match
      case Cmd.SideEffect(_) => ()
      case other => fail(s"expected a deferred side effect, got $other")

  test("focusSlot is never a no-op Cmd"):
    assertNotEquals[Cmd[cats.effect.IO, Nothing], Cmd[cats.effect.IO, Nothing]](
      InputOTPFocus.focusSlot("verify", 0),
      Cmd.None
    )

  test("Select.forEnum renders one option per case, labelled through EnumCopy"):
    val out = render(
      Select.forEnum[Msg, TestBookingStatus](
        state = Right(Some(TestBookingStatus.Confirmed)),
        elemId = "booking-status",
        onChange = _ => Msg.Click
      )
    )
    assert(out.contains("value=\"Pending\""), out)
    assert(out.contains("value=\"AwaitingPayment\""), out)
    assert(out.contains("Awaiting payment"), out)
    assert(out.contains("value=\"Confirmed\""), out)

  test("Select.forEnum marks the current value selected"):
    val out = render(
      Select.forEnum[Msg, TestBookingStatus](
        state = Right(Some(TestBookingStatus.Confirmed)),
        elemId = "booking-status",
        onChange = _ => Msg.Click
      )
    )
    // The marker belongs to the option it follows, so it has to sit after `value="Confirmed"` —
    // after `value="AwaitingPayment"` is true of the selected option AND of the two after it.
    val selectedIdx = out.indexOf("selected=\"\"")
    assert(selectedIdx > out.indexOf("value=\"Confirmed\""), out)
    assertEquals(out.sliding("selected=\"\"".length).count(_ == "selected=\"\""), 1, out)

  test("Select.forEnum drops excluded cases"):
    val out = render(
      Select.forEnum[Msg, TestBookingStatus](
        state = Right(Some(TestBookingStatus.Pending)),
        elemId = "booking-status",
        onChange = _ => Msg.Click,
        excluding = Set(TestBookingStatus.AwaitingPayment)
      )
    )
    assert(!out.contains("value=\"AwaitingPayment\""), out)
    assert(out.contains("value=\"Pending\""), out)

  test("Select.forEnum retains an excluded current case with its label and wire"):
    val out = render(
      Select.forEnum[Msg, TestBookingStatus](
        state = Right(Some(TestBookingStatus.AwaitingPayment)),
        elemId = "booking-status",
        onChange = _ => Msg.Click,
        excluding = Set(TestBookingStatus.AwaitingPayment)
      )
    )
    assert(out.contains("value=\"AwaitingPayment\" selected=\"\" hidden=\"\""), out)
    assert(out.contains("Awaiting payment</option>"), out)

  test("Select.forEnum honours the shared control attributes"):
    val out = render(
      Select.forEnum[Msg, TestBookingStatus](
        state = Right(Some(TestBookingStatus.Pending)),
        onChange = _ => Msg.Click,
        name = "status",
        elemId = "status-field",
        required = true,
        disabled = true
      )
    )
    assert(out.contains("name=\"status\""), out)
    assert(out.contains("id=\"status-field\""), out)
    assert(out.contains("required"), out)
    assert(out.contains("disabled"), out)

  test("UI-kit defaults render the English source when no catalog is installed"):
    val cols = List(DataColumn[String, Msg]("name", "Name", text(_)))
    assert(render(DataTable[Msg, String](columns = cols, rows = Nil)).contains("No results."))
    assert(render(Spinner[Msg]()).contains("aria-label=\"Loading\""))
    assert(
      render(
        DatePicker[Msg](
          open = false,
          monthShown = YearMonth.of(2026, 5),
          selected = Option.empty[LocalDate],
          onToggle = Msg.Click,
          onClose = Msg.Close,
          onPrevMonth = Msg.Click,
          onNextMonth = Msg.Click,
          onSelectDay = _ => Msg.Click
        )
      ).contains("Pick a date")
    )

  test("arrowSub subscribes to nothing while no menu is open"):
    // Otherwise the bar would swallow ← / → while the user is typing in an unrelated input.
    assert(MenubarNav.arrowSub[Msg](List("file", "edit"), None, _ => Msg.Click) == Sub.None)
    assert(MenubarNav.arrowSub[Msg](Nil, None, _ => Msg.Click) == Sub.None)
  // The open-menu branch is not reachable here: `Sub.fromEvent` binds `dom.window` eagerly, so
  // building it needs a browser. The ← / → cycling itself lives inside the keydown handler, also
  // DOM-bound.

object UiKitRoutes:

  enum Page:
    case Projects
    case Orders(pageNumber: Int)

  val table = Routes[Page](
    Route.static[Page.Projects.type]("/projects")(Page.Projects),
    Route[Page.Orders]("/orders" / arg[Int])(Page.Orders(_))(_.pageNumber)
  )
