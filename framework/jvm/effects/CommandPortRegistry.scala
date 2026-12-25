package marcel.effects

import cats.data.NonEmptyList

import scala.annotation.publicInBinary

/** An app's command ports with the call tracing and the `Clock` and `Random` pinning derived from
  * their registry type. Build it where the registry type is concrete; [[map]] keeps the derivation:
  *
  * {{{
  * appOptions.copy(commandPorts = appOptions.commandPorts.map(_.copy(chatLlm = FakeChatLlm)))
  * }}}
  */
final class CommandPortRegistry[Ports] private (
    val ports: Ports,
    derivation: CommandPortRegistry.Derivation[Ports]
):

  def map(change: Ports => Ports): CommandPortRegistry[Ports] =
    new CommandPortRegistry(change(ports), derivation)

  private[marcel] def transactionClock: Clock =
    derivation.substitution.portOf[Clock](ports).fold(SystemClock)(_._2)

  private[marcel] def substitute(
      fakesByPortType: Map[String, Any]
  ): Either[NonEmptyList[RegisteredPort], CommandPortRegistry[Ports]] =
    PortSubstitution
      .substitute(derivation.substitution, ports, fakesByPortType)
      .map(faked => map(_ => faked))

  private[effects] def pinnedTo(clock: Clock): JournalEvaluation => Ports =
    val substitution = derivation.substitution
    val clockIndex = substitution.portOf[Clock](ports).map((index, _) => index)
    val tape =
      substitution.portOf[Random](ports).map((index, random) => index -> RandomTape(random))
    evaluation =>
      val pinned =
        clockIndex.map(_ -> clock).toMap ++ tape.map((index, tape) => index -> tape.replay())
      derivation.rewire.rewire(substitution.withFakes(ports, pinned), evaluation)

object CommandPortRegistry:

  def apply[Ports](ports: Ports)(using derivation: Derivation[Ports]): CommandPortRegistry[Ports] =
    new CommandPortRegistry(ports, derivation)

  // Deriving this inside the framework makes the compiler loop forever.
  private[marcel] val withoutPorts: CommandPortRegistry[Unit] =
    new CommandPortRegistry((), new Derivation(EffectRewire.noop, PortSubstitution.noop))

  /** The call tracing and port locations of one registry type, derived where it is concrete. */
  final class Derivation[Ports] @publicInBinary private[effects] (
      private[effects] val rewire: EffectRewire[Ports],
      private[effects] val substitution: PortSubstitution[Ports]
  )

  object Derivation:
    inline given derived[Ports]: Derivation[Ports] =
      new Derivation(EffectRewire.derived[Ports], PortSubstitution.derived[Ports])
