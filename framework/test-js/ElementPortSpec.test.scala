package marcel.test

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import marcel.interop.{ElementCommand, ElementPort, ElementReply}
import munit.FunSuite
import scala.scalajs.js
import tyrian.Cmd

class ElementPortSpec extends FunSuite:
  // Node has no DOM, so tests supply element ownership explicitly.
  private def withElements(command: ElementCommand, setup: String): IO[(ElementReply, String)] =
    IO.defer:
      val globals = js.Dynamic.global.globalThis
      val saved = List("HTMLElement", "document").map(name => name -> globals.selectDynamic(name))
      val elements = js
        .eval("""
        (() => {
          let focused = "previous";
          class HTMLElement {
            constructor(id, parent = null) {
              this.id = id; this.parent = parent; this.isConnected = true;
            }
            contains(element) { return element.parent === this; }
            focus() { focused = this.id; }
          }
          const owner = new HTMLElement("owner");
          const target = new HTMLElement("target", owner);
          const nodes = new Map([["owner", owner], ["target", target]]);
          let shouldRemoveOwnerAfterLookup = false;
          return {
            HTMLElement,
            owner,
            target,
            nodes,
            document: { getElementById(id) {
              const node = nodes.get(id) ?? null;
              if (id === "owner" && shouldRemoveOwnerAfterLookup) nodes.delete("owner");
              return node;
            } },
            focusId() { return focused; },
            removeOwnerAfterLookup() { shouldRemoveOwnerAfterLookup = true; }
          };
        })()
      """)
        .asInstanceOf[js.Dynamic]
      globals.updateDynamic("HTMLElement")(elements.HTMLElement)
      globals.updateDynamic("document")(elements.document)
      val configure =
        js.eval(s"(elements) => { $setup }").asInstanceOf[js.Function1[js.Dynamic, Unit]]
      val action = IO(configure(elements)) *> (ElementPort.request(command)(identity) match
        case Cmd.Run(task, toReply) => task.map(toReply)
        case other =>
          IO.raiseError(new IllegalStateException(s"Expected native request, got $other")))
      action
        .map(reply => (reply, elements.focusId().asInstanceOf[String]))
        .guarantee(IO(saved.foreach { (name, value) =>
          if js.isUndefined(value) then js.special.delete(globals, name)
          else globals.updateDynamic(name)(value)
        }))

  test("scoped focus reaches its connected target inside the rendered owner"):
    withElements(ElementCommand.FocusWithin("target", "owner"), "")
      .map(actual => assertEquals(actual, (ElementReply.Done, "target")))
      .unsafeToFuture()

  test("unscoped focus retains its existing target behavior"):
    withElements(ElementCommand.Focus("target"), "elements.target.parent = null;")
      .map(actual => assertEquals(actual, (ElementReply.Done, "target")))
      .unsafeToFuture()

  test("scoped focus rejects a target belonging to another rendered owner"):
    withElements(ElementCommand.FocusWithin("target", "owner"), "elements.target.parent = null;")
      .map(actual => assertEquals(actual, (ElementReply.Missing("target"), "previous")))
      .unsafeToFuture()

  test("scoped focus rejects a disconnected target"):
    withElements(
      ElementCommand.FocusWithin("target", "owner"),
      "elements.target.isConnected = false;"
    )
      .map(actual => assertEquals(actual, (ElementReply.Missing("target"), "previous")))
      .unsafeToFuture()

  test("scoped focus rejects a disconnected owner"):
    withElements(
      ElementCommand.FocusWithin("target", "owner"),
      "elements.owner.isConnected = false;"
    )
      .map(actual => assertEquals(actual, (ElementReply.Missing("target"), "previous")))
      .unsafeToFuture()

  test("scoped focus rechecks the owner after its initial lookup"):
    withElements(
      ElementCommand.FocusWithin("target", "owner"),
      "elements.removeOwnerAfterLookup();"
    )
      .map(actual => assertEquals(actual, (ElementReply.Missing("target"), "previous")))
      .unsafeToFuture()
