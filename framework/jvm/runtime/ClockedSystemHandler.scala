package marcel.runtime

import marcel.core.*
import marcel.forms.*
import marcel.handlers.*
import marcel.read.*

import marcel.effects.{Clock, ReadEffect}

import java.time.Instant

private[marcel] abstract class ClockedSystemHandler[A, P](
    commandSpec: CommandSpec[Any, Any, A, P]
)(using argsValidator: MarcelValidator[A])
    extends CommandHandler[Any, Any, Any, A, P](commandSpec),
      SystemHandlerMarker:

  protected def decide(args: A, proof: P, now: Instant)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]]

  override private[marcel] final def handleAt(args: A, proof: P, ports: Any, clock: Clock)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    given ReadEffect = ReadEffect.grant
    decide(args, proof, clock.now_!())

  final def handle(args: A, proof: P, ports: Any)(using
      db: TypedDb[Any]
  ): Either[OperationError, List[EventDraft]] =
    throw IllegalStateException("Clocked handlers run only through handleAt")
