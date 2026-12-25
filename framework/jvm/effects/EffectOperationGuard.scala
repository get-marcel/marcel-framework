package marcel.effects

/** Tracks one unsafe registered-port operation per effect attempt. */
trait EffectOperationGuard[Ports]:
  def guard(ports: Ports): Ports

object EffectOperationGuard:
  def noop[Ports]: EffectOperationGuard[Ports] = ports => ports

  def fromFunction[Ports](f: Ports => Ports): EffectOperationGuard[Ports] = ports => f(ports)

  inline given derived[Ports]: EffectOperationGuard[Ports] =
    ${ EffectRewireMacro.operationGuardImpl[Ports] }
