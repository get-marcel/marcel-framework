package marcel.effects

/** Routes registered port calls through one evaluation of a command invocation's journal. */
trait EffectRewire[Ports]:
  def rewire(ports: Ports, evaluation: JournalEvaluation): Ports

object EffectRewire:
  def noop[Ports]: EffectRewire[Ports] = (ports, _) => ports

  // Keep generated wrappers at the top splice level for -Xcheck-macros.
  def fromFunction[Ports](f: (Ports, JournalEvaluation) => Ports): EffectRewire[Ports] =
    (ports, evaluation) => f(ports, evaluation)

  inline given derived[Ports]: EffectRewire[Ports] = ${ EffectRewireMacro.impl[Ports] }
