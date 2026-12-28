package marcel.ui

import marcel.values.UrlString
import munit.FunSuite
import tyrian.*
import tyrian.Html.*

class ClassNamesSpec extends FunSuite:
  private def classes[M](html: Html[M]): Set[String] = html match
    case tag: Tag[M] =>
      tag.attributes
        .collectFirst { case Attribute("class", value) => value.split(' ').toSet }
        .getOrElse(Set.empty)
    case _ => fail("expected a root tag")

  private def findSlot[M](html: Elem[M], slot: String): Option[Tag[M]] = html match
    case tag: Tag[M] =>
      if tag.attributes.contains(Attribute("data-slot", slot)) then Some(tag)
      else tag.children.iterator.flatMap(child => findSlot(child, slot)).nextOption()
    case _ => None

  test("later classes win within the same Tailwind group"):
    assertEquals(ClassNames("bg-primary bg-success"), "bg-success")
    assertEquals(ClassNames("py-6 p-2"), "p-2")
    assertEquals(ClassNames("p-4 px-2"), "p-4 px-2")
    assertEquals(ClassNames("rounded-xl rounded-none"), "rounded-none")
    assertEquals(ClassNames("flex grid gap-6 gap-2"), "grid gap-2")

  test("semantic roles share font-size and coexist with text color and font family"):
    List("display", "title", "section", "body", "label", "caption").foreach { role =>
      assertEquals(ClassNames(s"text-xl text-$role text-success"), s"text-$role text-success")
    }
    assertEquals(ClassNames("text-section text-display"), "text-display")
    assertEquals(ClassNames("text-body text-success text-title"), "text-success text-title")
    assertEquals(ClassNames("text-display font-mono"), "text-display font-mono")
    assertEquals(ClassNames("text-caption text-xl"), "text-xl")
    assertEquals(ClassNames("text-xl text-caption"), "text-caption")

  test("framework shadows and animations share their Tailwind geometry groups"):
    assertEquals(ClassNames("shadow-sm shadow-lift shadow-red-500"), "shadow-lift shadow-red-500")
    assertEquals(ClassNames("shadow-soft shadow-lift"), "shadow-lift")
    assertEquals(ClassNames("animate-fade-in animate-spin"), "animate-spin")
    assertEquals(
      ClassNames("animate-spin animate-slide-in-from-right"),
      "animate-slide-in-from-right"
    )

  test("modifiers conflict only within their own variant"):
    assertEquals(
      ClassNames("hover:bg-primary bg-card hover:bg-success md:p-4 md:p-2 p-6"),
      "bg-card hover:bg-success md:p-2 p-6"
    )
    assertEquals(ClassNames("w-4 w-[42px] custom-component"), "w-[42px] custom-component")

  test("component cls replaces defaults at the rendered element"):
    val title = render(CardTitle[Nothing](cls = "text-display")(text("Title")))
    assert(title.contains("class=\"text-display\""), title)
    val button = render(Button[Nothing](cls = "bg-success")(text("Save")))
    assert(button.contains("bg-success"), button)
    assert(!button.split(' ').contains("bg-primary"), button)
    assert(button.contains("inline-flex shrink-0 items-center justify-center"), button)
    val card = render(Card[Nothing](cls = "p-2")())
    assert(card.contains("p-2"), card)
    assert(!card.contains("py-6"), card)

  test("forwarded link and ToggleGroupItem classes retain caller precedence"):
    val link = render(
      BreadcrumbLink[Nothing, UrlString](
        UrlString("https://example.com"),
        cls = "hover:text-success"
      )(text("Home"))
    )
    assert(link.startsWith("<a "), link)
    assert(link.contains("class=\"transition-colors hover:text-success\""), link)
    val toggle = render(ToggleGroupItem[Nothing](cls = "w-full")(text("Item")))
    assert(toggle.contains("w-full"), toggle)
    assert(!toggle.contains("w-auto"), toggle)

  test("nested Sheet content resolves its caller classes on the content element"):
    val sheet = render(Sheet[Unit](onClose = (), cls = "w-full gap-2")())
    assert(sheet.contains("w-full"), sheet)
    assert(sheet.contains("gap-2"), sheet)
    assert(!sheet.contains("w-3/4"), sheet)
    assert(!sheet.contains("gap-4"), sheet)
    assert(sheet.contains("fixed inset-0 z-50 bg-black/50"), sheet)

  test("small button defaults retain their previous gap and icon dimensions"):
    List(ButtonSize.Xs, ButtonSize.Sm, ButtonSize.IconXs).foreach { size =>
      List("", "custom-app-control").foreach { cls =>
        val html = classes(Button[Nothing](size = size, cls = cls)(text("Save")))
        assert(html.contains("gap-2"), html)
        assert(html.contains("[&_svg:not([class*='size-'])]:size-4"), html)
      }
      val html =
        classes(Button[Nothing](size = size, cls = "gap-3 [&_svg:not([class*='size-'])]:size-5")())
      assert(html.contains("gap-3"), html)
      assert(!html.contains("gap-2"), html)
      assert(html.contains("[&_svg:not([class*='size-'])]:size-5"), html)
      assert(!html.contains("[&_svg:not([class*='size-'])]:size-4"), html)
    }

  test("destructive focus and outline defaults keep their previous CSS winners"):
    List("", "custom-app-control").foreach { cls =>
      val button = classes(Button[Nothing](variant = ButtonVariant.Destructive, cls = cls)())
      val badge = classes(Badge[Nothing](variant = BadgeVariant.Destructive, cls = cls)())
      List(button, badge).foreach { html =>
        assert(html.contains("focus-visible:ring-ring/50"), html)
        assert(!html.contains("focus-visible:ring-destructive/20"), html)
        assert(html.contains("dark:focus-visible:ring-destructive/40"), html)
      }
      val outline = classes(Badge[Nothing](variant = BadgeVariant.Outline, cls = cls)())
      assert(outline.contains("border-transparent"), outline)
      assert(!outline.contains("border-border"), outline)
      val toggle = classes(Toggle[Nothing](variant = ToggleVariant.Outline, cls = cls)())
      assert(toggle.contains("hover:bg-muted"), toggle)
      assert(toggle.contains("hover:text-muted-foreground"), toggle)
      assert(!toggle.contains("hover:text-accent-foreground"), toggle)
    }
    val button = classes(
      Button[Nothing](variant = ButtonVariant.Destructive, cls = "focus-visible:ring-success/20")()
    )
    assert(button.contains("focus-visible:ring-success/20"), button)
    assert(!button.contains("focus-visible:ring-ring/50"), button)
    val badge = classes(Badge[Nothing](variant = BadgeVariant.Outline, cls = "border-success")())
    assert(badge.contains("border-success"), badge)
    assert(!badge.contains("border-transparent"), badge)
    val toggle = classes(
      Toggle[Nothing](
        variant = ToggleVariant.Outline,
        cls = "hover:text-success hover:bg-success"
      )()
    )
    assert(toggle.contains("hover:text-success"), toggle)
    assert(toggle.contains("hover:bg-success"), toggle)
    assert(!toggle.contains("hover:text-muted-foreground"), toggle)
    assert(!toggle.contains("hover:bg-muted"), toggle)

  test("forwarded wrapper defaults preserve the previous CSS winners"):
    List("", "custom-app-control").foreach { cls =>
      List(CarouselPrevious[Nothing](cls = cls), CarouselNext[Nothing](cls = cls)).foreach { html =>
        val tokens = classes(html)
        assert(tokens.contains("size-9"), tokens)
        assert(tokens.contains("rounded-md"), tokens)
        assert(!tokens.contains("size-8"), tokens)
        assert(!tokens.contains("rounded-full"), tokens)
      }
      assert(classes(SidebarTrigger((), cls)).contains("size-8"))
      List(PaginationPrevious((), cls), PaginationNext((), cls)).foreach { html =>
        val tokens = classes(html)
        assert(tokens.contains("gap-2"), tokens)
        assert(tokens.contains("px-4"), tokens)
        assert(!tokens.contains("gap-1"), tokens)
        assert(!tokens.contains("px-2.5"), tokens)
      }
      assert(classes(PaginationPrevious((), cls)).contains("sm:pl-2.5"))
      assert(classes(PaginationNext((), cls)).contains("sm:pr-2.5"))
      List(ToggleSize.Default -> "min-w-9", ToggleSize.Sm -> "min-w-8", ToggleSize.Lg -> "min-w-10")
        .foreach { (size, minimum) =>
          val tokens = classes(ToggleGroupItem[Nothing](size = size, cls = cls)())
          assert(tokens.contains(minimum), tokens)
          assert(!tokens.contains("min-w-0"), tokens)
        }
    }
    val carousel = classes(CarouselNext[Nothing](cls = "size-12 rounded-none"))
    assert(carousel.contains("size-12"), carousel)
    assert(carousel.contains("rounded-none"), carousel)
    assert(!carousel.contains("size-9"), carousel)
    val sidebar = classes(SidebarTrigger((), "size-12"))
    assert(sidebar.contains("size-12"), sidebar)
    assert(!sidebar.contains("size-8"), sidebar)
    val pagination = classes(PaginationNext((), "gap-3 px-6 sm:pr-6"))
    assert(pagination.contains("gap-3"), pagination)
    assert(pagination.contains("px-6"), pagination)
    assert(pagination.contains("sm:pr-6"), pagination)
    assert(!pagination.contains("gap-2"), pagination)
    assert(!pagination.contains("px-4"), pagination)
    assert(!pagination.contains("sm:pr-2.5"), pagination)
    val toggle = classes(ToggleGroupItem[Nothing](cls = "min-w-0")())
    assert(toggle.contains("min-w-0"), toggle)
    assert(!toggle.contains("min-w-9"), toggle)

  test("Command input retains its previous height and keyboard focus ring"):
    val command = Command[Unit](
      open = true,
      onClose = (),
      query = Input.Value.empty,
      queryId = "query",
      onQueryChange = _ => ()
    )()
    val input = findSlot(command, "command-input").getOrElse(fail("missing Command input"))
    val tokens = classes(input)
    assert(tokens.contains("h-9"), tokens)
    assert(!tokens.contains("h-11"), tokens)
    assert(tokens.contains("focus-visible:ring-[3px]"), tokens)
    assert(!tokens.contains("focus-visible:ring-0"), tokens)
