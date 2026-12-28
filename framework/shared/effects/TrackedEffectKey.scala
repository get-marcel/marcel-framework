package marcel.effects

import marcel.core.{EntityInstance, RawDb, Ref}
import marcel.entity.MarcelEntity
import marcel.read.{EntityRows, RowLookup}

import io.circe.DecodingFailure

private[marcel] enum TrackedEffectKey:
  case OfType(effectType: String, deliveryMode: EffectDeliveryMode)
  case About(effectType: String, ref: Ref)

  /** Not terminal. */
  case Pending

  /** Not terminal, and found by `key`. */
  case PendingAnd(key: TrackedEffectKey.Trait)

  /** Of a record that breaks a rule every effect keeps, whatever the app declares. */
  case Flawed

private[marcel] object TrackedEffectKey:
  /** What a query asks of an effect, whether it is pending or not. */
  type Trait = OfType | About

  private val entity = MarcelEntity.of[TrackedEffect].name

  val lookup: RowLookup[TrackedEffectKey] =
    RowLookup(entity, TrackedEffectCodec.decodeFromMap(_).toOption.map(keysOf))(partsOf)

  private def partsOf(key: TrackedEffectKey): List[String] = key match
    case OfType(effectType, mode) => List("type", effectType, mode.toString)
    case About(effectType, ref) => List("about", effectType, ref.value)
    case Pending => List("pending")
    case PendingAnd(key) => "pending" :: partsOf(key)
    case Flawed => List("flawed")

  def keysOf(effect: TrackedEffect): Set[TrackedEffectKey] =
    val isFlawed = effect.executionErrors.nonEmpty || effect.recordErrors.nonEmpty
    val traits = Set[Trait](OfType(effect.effectType, effect.deliveryMode)) ++
      effect.context.map[Trait](About(effect.effectType, _))
    // Combined keys go once the effect ends: a pending search reads no history.
    val pendingKeys =
      if effect.status.isTerminal then Nil else traits.map(PendingAnd(_)) + Pending
    traits ++ pendingKeys ++ Option.when(isFlawed)(Flawed)

  def rowsOf(db: RawDb): Map[Ref, EntityInstance] = db.getOrElse(entity, Map.empty)

  /** The effects under one of `keys`, and those that do not decode. */
  def effectsIn(
      rows: Map[Ref, EntityInstance],
      keys: TrackedEffectKey*
  ): List[(Ref, Either[DecodingFailure, TrackedEffect])] =
    keys.toList
      .flatMap(EntityRows.foundBy(rows, lookup, _))
      .distinctBy(_._1)
      .map((ref, row) => ref -> TrackedEffectCodec.decodeFromMap(row))
