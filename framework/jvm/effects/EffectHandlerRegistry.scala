package marcel.effects

import marcel.async.PersistedAsyncDataMode

private[marcel] final class EffectHandlerRegistry[AppPorts](
    appHandlers: List[EffectHandler[?, AppPorts, ?, ?]],
    frameworkEffects: FrameworkEffects
):

  private val appHandlerByType: Map[String, EffectHandler[?, AppPorts, ?, ?]] =
    appHandlers.map(handler => handler.meta.effectType -> handler).toMap

  val handlerByType: Map[String, EffectHandler[?, ?, ?, ?]] =
    appHandlerByType ++ frameworkEffects.handlers.map(handler => handler.meta.effectType -> handler)

  def effectTypes: Set[String] = handlerByType.keySet

  def hasHandlers: Boolean = handlerByType.nonEmpty

  def deliveryModes: Map[String, EffectDeliveryMode] =
    handlerByType.view.mapValues(_.meta.deliveryMode).toMap

  def persistedDataModes: Map[String, PersistedAsyncDataMode] =
    handlerByType.view.mapValues(_.meta.persistedDataMode).toMap

  def handlerFor(effectType: String): Option[EffectHandler[?, ?, ?, ?]] =
    handlerByType.get(effectType)

  def boundHandlerFor(effectType: String, appPorts: AppPorts): Option[BoundEffectHandler] =
    frameworkEffects
      .boundHandlerFor(effectType)
      .orElse(appHandlerByType.get(effectType).map(BoundEffectHandler(_, appPorts)))

  def registrationErrors: List[EffectRegistrationError] =
    val frameworkTypes = frameworkEffects.handlers.map(_.meta.effectType)
    val appTypes = appHandlers.map(_.meta.effectType)
    val frameworkTypeSet = frameworkTypes.toSet
    val (appTypesCollidingWithFramework, otherReservedAppTypes) = appTypes.distinct.sorted
      .filter(effectType =>
        frameworkTypeSet(effectType) || TrackedEffect.isReservedEffectType(effectType)
      )
      .partition(frameworkTypeSet)
    repeated(appTypes).map(EffectRegistrationError.AppTypeDuplicated(_)) ++
      repeated(frameworkTypes).map(EffectRegistrationError.FrameworkTypeDuplicated(_)) ++
      frameworkTypes.distinct.sorted
        .filterNot(TrackedEffect.isReservedEffectType)
        .map(EffectRegistrationError.FrameworkTypeNotReserved(_)) ++
      appTypesCollidingWithFramework.map(EffectRegistrationError.AppTypeCollides(_)) ++
      otherReservedAppTypes.map(EffectRegistrationError.AppTypeReserved(_))

  private def repeated(effectTypes: List[String]): List[String] =
    effectTypes
      .groupBy(identity)
      .collect { case (effectType, occurrences) if occurrences.sizeIs > 1 => effectType }
      .toList
      .sorted

private[marcel] enum EffectRegistrationError:
  case AppTypeDuplicated(effectType: String)
  case FrameworkTypeDuplicated(effectType: String)
  case FrameworkTypeNotReserved(effectType: String)
  case AppTypeCollides(effectType: String)
  case AppTypeReserved(effectType: String)

  def operatorMessage: String = this match
    case AppTypeDuplicated(effectType) =>
      s"effect handler type '$effectType' is registered more than once in " +
        "RuntimeOptions.effectHandlers; effect types must be unique"
    case FrameworkTypeDuplicated(effectType) =>
      s"framework effect type '$effectType' is registered more than once"
    case FrameworkTypeNotReserved(effectType) =>
      s"framework effect type '$effectType' must start with 'Marcel' and an uppercase letter"
    case AppTypeCollides(effectType) =>
      s"app effect handler type '$effectType' collides with a framework effect type; " +
        "rename the app effect"
    case AppTypeReserved(effectType) =>
      s"app effect handler type '$effectType' starts with 'Marcel' and an uppercase letter, " +
        "which is reserved for framework effects; rename the app effect"
