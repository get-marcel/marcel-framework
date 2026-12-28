package marcel.effects

import marcel.core.{EntityInstance, EntityName, RawDb, Ref}
import marcel.read.{EntityRows, RowLookup}

import io.circe.DecodingFailure

/** What the framework finds effects by. */
private[marcel] enum TrackedEffectKey:
  case OfType(effectType: String, deliveryMode: EffectDeliveryMode)

  /** Not terminal. */
  case Pending
  case About(effectType: String, ref: Ref)

  /** Of a record that breaks a rule every effect keeps, whatever the app declares. */
  case Flawed

private[marcel] object TrackedEffectKey:
  private val entity = EntityName("trackedEffect")

  val lookup: RowLookup[TrackedEffectKey] =
    RowLookup(entity, TrackedEffectCodec.decodeFromMap(_).toOption.map(keysOf)) {
      case OfType(effectType, mode) => List("type", effectType, mode.toString)
      case Pending => List("pending")
      case About(effectType, ref) => List("about", effectType, ref.value)
      case Flawed => List("flawed")
    }

  def keysOf(effect: TrackedEffect): Set[TrackedEffectKey] =
    val isFlawed = effect.executionErrors.nonEmpty || effect.recordErrors.nonEmpty
    Set[TrackedEffectKey](OfType(effect.effectType, effect.deliveryMode)) ++
      Option.when(!effect.status.isTerminal)(Pending) ++
      Option.when(isFlawed)(Flawed) ++
      effect.context.map(About(effect.effectType, _))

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

  /** The effects of `effectType`, only those about a ref if one is given. */
  def ofType(
      rows: Map[Ref, EntityInstance],
      effectType: String,
      about: Option[Ref]
  ): List[(Ref, Either[DecodingFailure, TrackedEffect])] =
    val keys = about.fold[List[TrackedEffectKey]](
      EffectDeliveryMode.values.toList.map(OfType(effectType, _))
    )(ref => List(About(effectType, ref)))
    effectsIn(rows, keys*)
