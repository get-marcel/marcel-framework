package marcel.interop

import cats.effect.IO
import marcel.runtime.*
import org.scalajs.dom
import tyrian.{Cmd, Sub}

opaque type PortName = String

object PortName:
  private[marcel] val Prefix = "port/"

  private[marcel] def fromObjectClassName(className: String): PortName =
    Prefix + KebabCase.fromClassName(className)

  extension (portName: PortName) def value: String = portName

abstract class RequestPort[Command, Reply]:

  protected def handle(command: Command): IO[Reply]

  final def request[Msg](command: Command)(toMsg: Reply => Msg): Cmd[IO, Msg] =
    Cmd.Run(answer(command), toMsg)

  /** For a command whose reply the page has nothing to do with. A failure the page must ACT on is
    * still a case of `Reply`, and acting on it means `request`.
    */
  final def run(command: Command): Cmd[IO, Nothing] = Cmd.SideEffect(answer(command).void)

  // Deferred so an eager browser call runs with the `Cmd`, not in `update`; logged because Tyrian
  // drops a raised task error silently, leaving the page waiting on a reply that never comes.
  private def answer(command: Command): IO[Reply] =
    IO.defer(handle(command)).onError { error =>
      IO(dom.console.error(s"[marcel] ${getClass.getName} raised instead of answering: $error"))
    }

abstract class SubscriptionPort[PortEvent]:

  final val portName: PortName = PortName.fromObjectClassName(getClass.getName)

  protected def start(emit: PortEvent => Unit): IO[IO[Unit]]

  final def subscribe: Sub[IO, PortEvent] =
    Sub.make[IO, PortEvent, IO[Unit]](portName.value)(emit =>
      start(message => emit(Right(message)))
    )(release => release)
