package marcel.effects

import cats.data.NonEmptyList
import marcel.auth.{InvitationLinks, PasswordResetSettings}

final case class FrameworkEffectPorts(emailSender: EmailSender):

  def isPlatformEmailAvailable: Boolean = emailSender match
    case PlatformEmailSender.Unconfigured => false
    case _ => true

object FrameworkEffectPorts:
  val unconfigured: FrameworkEffectPorts = FrameworkEffectPorts(PlatformEmailSender.Unconfigured)

object FrameworkEffectHandlers:
  def all(
      links: InvitationLinks,
      resetSettings: PasswordResetSettings
  ): List[EffectHandler[?, FrameworkEffectPorts, ?, ?]] =
    List(
      new MarcelPasswordResetEmailHandler,
      new MarcelFirstPasswordEmailHandler(resetSettings),
      new MarcelInvitationEmailHandler(links)
    )

sealed abstract class FrameworkEffects:

  private[marcel] def handlers: List[EffectHandler[?, ?, ?, ?]]

  private[marcel] def portsValue: Any

  private[marcel] def substitute(
      fakesByPortType: Map[String, Any]
  ): Either[NonEmptyList[RegisteredPort], FrameworkEffects]

  private[marcel] def boundHandlerFor(effectType: String): Option[BoundEffectHandler]

  private[marcel] def isPlatformEmailAvailable: Boolean

  private[marcel] def withPasswordResetSettings(
      settings: PasswordResetSettings
  ): FrameworkEffects

object FrameworkEffects:

  def production(ports: FrameworkEffectPorts, links: InvitationLinks): FrameworkEffects =
    registered(
      settings => FrameworkEffectHandlers.all(links, settings),
      ports,
      _.isPlatformEmailAvailable
    )

  private[marcel] def of[FrameworkPorts](
      handlers: List[EffectHandler[?, FrameworkPorts, ?, ?]],
      ports: FrameworkPorts
  )(using
      operationGuard: EffectOperationGuard[FrameworkPorts],
      substitution: PortSubstitution[FrameworkPorts]
  )(using EffectRegistry[FrameworkPorts]): FrameworkEffects =
    registered(_ => handlers, ports, _ => false)

  private def registered[FrameworkPorts](
      handlersFor: PasswordResetSettings => List[EffectHandler[?, FrameworkPorts, ?, ?]],
      ports: FrameworkPorts,
      isPlatformEmailAvailable: FrameworkPorts => Boolean,
      resetSettings: PasswordResetSettings = PasswordResetSettings.Unavailable
  )(using
      operationGuard: EffectOperationGuard[FrameworkPorts],
      substitution: PortSubstitution[FrameworkPorts]
  ): FrameworkEffects =
    Registered(
      handlersFor,
      ports,
      operationGuard,
      substitution,
      isPlatformEmailAvailable,
      resetSettings
    )

  private[marcel] val none: FrameworkEffects = NoFrameworkEffects

  private object NoFrameworkEffects extends FrameworkEffects:
    private[marcel] def handlers: List[EffectHandler[?, ?, ?, ?]] = Nil
    private[marcel] def portsValue: Any = ()
    private[marcel] def isPlatformEmailAvailable: Boolean = false
    private[marcel] def withPasswordResetSettings(
        settings: PasswordResetSettings
    ): FrameworkEffects = this
    private[marcel] def substitute(
        fakesByPortType: Map[String, Any]
    ): Either[NonEmptyList[RegisteredPort], FrameworkEffects] = Right(this)
    private[marcel] def boundHandlerFor(effectType: String): Option[BoundEffectHandler] = None

  private final class Registered[FrameworkPorts](
      handlersFor: PasswordResetSettings => List[EffectHandler[?, FrameworkPorts, ?, ?]],
      ports: FrameworkPorts,
      operationGuard: EffectOperationGuard[FrameworkPorts],
      substitution: PortSubstitution[FrameworkPorts],
      isPlatformEmailAvailableOn: FrameworkPorts => Boolean,
      resetSettings: PasswordResetSettings
  ) extends FrameworkEffects:

    private val typedHandlers = handlersFor(resetSettings)

    private val handlerByEffectType: Map[String, EffectHandler[?, FrameworkPorts, ?, ?]] =
      typedHandlers.map(handler => handler.meta.effectType -> handler).toMap

    private lazy val guardedPorts: FrameworkPorts = operationGuard.guard(ports)

    private[marcel] def handlers: List[EffectHandler[?, ?, ?, ?]] = typedHandlers

    private[marcel] def portsValue: Any = ports

    private[marcel] def isPlatformEmailAvailable: Boolean = isPlatformEmailAvailableOn(ports)

    private[marcel] def withPasswordResetSettings(
        settings: PasswordResetSettings
    ): FrameworkEffects =
      Registered(
        handlersFor,
        ports,
        operationGuard,
        substitution,
        isPlatformEmailAvailableOn,
        settings
      )

    private[marcel] def substitute(
        fakesByPortType: Map[String, Any]
    ): Either[NonEmptyList[RegisteredPort], FrameworkEffects] =
      PortSubstitution
        .substitute(substitution, ports, fakesByPortType)
        .map(
          Registered(
            handlersFor,
            _,
            operationGuard,
            substitution,
            isPlatformEmailAvailableOn,
            resetSettings
          )
        )

    private[marcel] def boundHandlerFor(effectType: String): Option[BoundEffectHandler] =
      handlerByEffectType.get(effectType).map(BoundEffectHandler(_, guardedPorts))

private[marcel] trait BoundEffectHandler:
  type Ports

  def ports: Ports

  def callProvider(effect: TrackedEffect, ctx: EffectCtx)(using
      NonIdempotentWriteEffect
  ): Either[HandlerFailure, LocalCompletion]

  def reconciliationMode(effect: TrackedEffect): ReconciliationMode[Ports]

private[marcel] object BoundEffectHandler:
  def apply[P](handler: EffectHandler[?, P, ?, ?], boundPorts: P): BoundEffectHandler =
    new BoundEffectHandler:
      type Ports = P

      def ports: P = boundPorts

      def callProvider(effect: TrackedEffect, ctx: EffectCtx)(using
          NonIdempotentWriteEffect
      ): Either[HandlerFailure, LocalCompletion] =
        handler.callProviderTracked(effect, ctx, boundPorts)

      def reconciliationMode(effect: TrackedEffect): ReconciliationMode[P] =
        handler.reconciliationMode(effect)
