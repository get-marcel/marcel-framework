package marcel.test

import cats.effect.IO
import marcel.interop.*
import munit.FunSuite
import tyrian.{Cmd, Sub}

/** Node has no DOM, so building any of these `Cmd`s would throw if the browser call happened while
  * `update` was assembling it: constructing one without running it is itself the assertion.
  */
class BrowserPortsSpec extends FunSuite:

  enum Msg:
    case Pasted(reply: ClipboardReply)
    case Focused(reply: ElementReply)
    case Resized(size: ViewportSize)
    case Pressed(press: KeyPress)

  // `Cmd.Run` hides the reply type it carries; the cast is on the FUNCTION, which is erased.
  private def replyMapper[Reply](cmd: Cmd[IO, Msg]): Reply => Msg = cmd match
    case Cmd.Run(_, toMessage) => toMessage.asInstanceOf[Reply => Msg]
    case other => fail(s"expected a Cmd.Run, got $other")

  private def assertIsSideEffect(cmd: Cmd[IO, Nothing]): Unit = cmd match
    case _: Cmd.SideEffect[?, ?] => ()
    case other => fail(s"expected a Cmd.SideEffect, got $other")

  test("a reply the page acts on is a Cmd.Run carrying the page's own message"):
    assertEquals(
      replyMapper[ClipboardReply](ClipboardPort.request(ClipboardCommand.Read)(Msg.Pasted(_)))(
        ClipboardReply.Text("copied")
      ),
      Msg.Pasted(ClipboardReply.Text("copied"))
    )

  test("a reply the page has nothing to do with is a Cmd.SideEffect and raises no message"):
    assertIsSideEffect(ClipboardPort.run(ClipboardCommand.Write("hello")))
    assertIsSideEffect(ElementPort.run(ElementCommand.Focus("search-input")))

  test("an element command carries the elemId the page gave the element it rendered"):
    assertEquals(ElementCommand.Focus("search-input").elemId, "search-input")
    assertEquals(ElementCommand.Blur("search-input").elemId, "search-input")
    assertEquals(ElementCommand.ScrollIntoView("row-7").elemId, "row-7")
    assertEquals(ElementCommand.SelectText("coupon").elemId, "coupon")

  test("asking an element port about a missing element still names it"):
    assertEquals(
      replyMapper[ElementReply](ElementPort.request(ElementCommand.Focus("gone"))(Msg.Focused(_)))(
        ElementReply.Missing("gone")
      ),
      Msg.Focused(ElementReply.Missing("gone"))
    )

  test("each built-in subscription port is one Sub under its own derived identity"):
    assertEquals(ViewportResizePort.portName.value, "port/viewport-resize-port")
    assertEquals(KeyPressPort.portName.value, "port/key-press-port")
    ViewportResizePort.subscribe.map(Msg.Resized(_)) match
      case Sub.Observe(id, _, _) => assertEquals(id, "port/viewport-resize-port")
      case other => fail(s"expected a single observable subscription, got $other")
    KeyPressPort.subscribe.map(Msg.Pressed(_)) match
      case Sub.Observe(id, _, _) => assertEquals(id, "port/key-press-port")
      case other => fail(s"expected a single observable subscription, got $other")

  test("a key press carries the modifiers a shortcut is matched on"):
    val saved = KeyPress(
      "s",
      isAltDown = false,
      isControlDown = true,
      isMetaDown = false,
      isShiftDown = false
    )
    assert(saved.isControlDown && !saved.isMetaDown)
    assertEquals(saved.key, "s")
    assertEquals(ViewportSize(1280, 720).widthPx, 1280)
