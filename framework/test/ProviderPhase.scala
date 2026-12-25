package marcel.test

import marcel.core.*
import marcel.read.*
import marcel.effects.{EffectCall, PortFailure}

object ProviderPhase:

  def withConstantCompletion[Err](
      result: Either[PortFailure[Err], List[EventDraft]]
  ): Either[PortFailure[Err], TypedDb[Any] => List[EventDraft]] =
    result.map(drafts => _ => drafts)

  /** Records `answer` as the attempt's one registered `NonIdempotentWriteEffect` port call. */
  def registeredAnswer[Err, A](answer: Either[PortFailure[Err], A]): Either[PortFailure[Err], A] =
    EffectCall.unsafeProviderOperation("provider", "call_!")(answer)
