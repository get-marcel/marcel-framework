package marcel.test

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import io.circe.{Codec, Decoder, Encoder}
import marcel.interop.{ImperativeWidget, Widget}
import munit.FunSuite
import org.scalajs.dom
import tyrian.Tag

import scala.collection.mutable
import scala.concurrent.duration.*

private enum OnMount derives Codec.AsObject:
  case Plain, StartEffect, ThrowAfterStartingEffect, RemoveItself

private final case class RecordingProps(revision: Int, onMount: OnMount) derives Codec.AsObject

private given Codec[Int] = Codec.from(Decoder.decodeInt, Encoder.encodeInt)

private final class RecordingWidget extends ImperativeWidget[RecordingProps, Int]:
  val log = mutable.ListBuffer.empty[String]

  def mount(props: RecordingProps): Unit =
    record(s"mount ${props.revision}")
    props.onMount match
      case OnMount.Plain => ()
      case OnMount.StartEffect => startEffect()
      case OnMount.ThrowAfterStartingEffect =>
        startEffect()
        throw IllegalStateException("mount failed")
      case OnMount.RemoveItself => remove()

  def propsChanged(props: RecordingProps): Unit = record(s"propsChanged ${props.revision}")

  def unmount(): Unit = record("unmount")

  private def startEffect(): Unit =
    runUntilUnmount(
      IO(record("effect started")) *> IO.never[Unit].onCancel(IO(record("effect cancelled")))
    )

  private def record(entry: String): Unit = log.addOne(entry): Unit

private object Recording extends Widget[RecordingWidget]

class ImperativeWidgetSpec extends FunSuite:

  override def beforeAll(): Unit = FakeCustomElements.install()

  override def afterAll(): Unit = FakeCustomElements.uninstall()

  private def created(props: RecordingProps): RecordingWidget =
    Recording(props)(identity) match
      case tag: Tag[?] => FakeCustomElements.create(tag).asInstanceOf[RecordingWidget]
      case other => fail(s"a widget renders as one tag, not $other")

  private def changeProps(widget: RecordingWidget, props: RecordingProps): Unit =
    widget.setAttribute(
      ImperativeWidget.PropsAttribute,
      summon[Codec[RecordingProps]](props).noSpaces
    )

  private def logged(widget: RecordingWidget, entry: String): IO[Unit] =
    (IO.sleep(1.milli) *> IO(widget.log.contains(entry)))
      .iterateUntil(identity)
      .void
      .timeout(2.seconds)

  private def removedForATask(widget: dom.Element): Unit =
    widget.remove()
    FakeCustomElements.runMicrotasks()

  test("a widget moved within one task keeps its mount and its running effect"):
    val widget = created(RecordingProps(1, OnMount.StartEffect))
    FakeCustomElements.insert(widget)
    val moved =
      for
        _ <- logged(widget, "effect started")
        _ <- IO:
          widget.remove()
          FakeCustomElements.insert(widget)
          FakeCustomElements.runMicrotasks()
        _ <- IO.sleep(20.millis)
      yield assertEquals(widget.log.toList, List("mount 1", "effect started"))
    moved.unsafeToFuture()

  test("a widget out of the document for a whole task unmounts once and cancels its effect"):
    val widget = created(RecordingProps(1, OnMount.StartEffect))
    FakeCustomElements.insert(widget)
    val removed =
      for
        _ <- logged(widget, "effect started")
        _ <- IO(removedForATask(widget))
        _ <- logged(widget, "effect cancelled")
        _ <- IO(FakeCustomElements.runMicrotasks())
      yield assertEquals(
        widget.log.toList,
        List("mount 1", "effect started", "unmount", "effect cancelled")
      )
    removed.unsafeToFuture()

  test("a widget inserted again after it unmounted mounts afresh"):
    val widget = created(RecordingProps(1, OnMount.Plain))
    FakeCustomElements.insert(widget)
    removedForATask(widget)
    FakeCustomElements.insert(widget)
    assertEquals(widget.log.toList, List("mount 1", "unmount", "mount 1"))

  test("props reach propsChanged while the widget is mounted or detaching, and only then"):
    val widget = created(RecordingProps(1, OnMount.Plain))
    changeProps(widget, RecordingProps(2, OnMount.Plain))
    FakeCustomElements.insert(widget)
    widget.remove()
    changeProps(widget, RecordingProps(3, OnMount.Plain))
    FakeCustomElements.runMicrotasks()
    changeProps(widget, RecordingProps(4, OnMount.Plain))
    assertEquals(widget.log.toList, List("mount 2", "propsChanged 3", "unmount"))

  test("a mount that throws after starting an effect still unmounts and cancels on removal"):
    val widget = created(RecordingProps(1, OnMount.ThrowAfterStartingEffect))
    val failure = intercept[IllegalStateException](FakeCustomElements.insert(widget))
    assertEquals(failure.getMessage, "mount failed")
    val removed =
      for
        _ <- logged(widget, "effect started")
        _ <- IO(removedForATask(widget))
        _ <- logged(widget, "effect cancelled")
      yield assertEquals(
        widget.log.toList,
        List("mount 1", "effect started", "unmount", "effect cancelled")
      )
    removed.unsafeToFuture()

  test("a mount that removes its own element unmounts at the end of the task"):
    val widget = created(RecordingProps(1, OnMount.RemoveItself))
    FakeCustomElements.insert(widget)
    assertEquals(widget.log.toList, List("mount 1"))
    FakeCustomElements.runMicrotasks()
    assertEquals(widget.log.toList, List("mount 1", "unmount"))
    assert(!widget.isConnected)
