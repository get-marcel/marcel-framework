package marcel.schema

import marcel.core.*
import marcel.read.*

final case class StateDecodeFailure(entity: EntityName, ref: Ref, cause: QueryDecodeFailure):
  def message: String =
    s"${entity.value}/${ref.value}: ${cause.toString}"

object StateDecoding:

  /** Verify that every projected row can be decoded by its current EntityDef.
    *
    * Writer validation proves the row being written decodes after each append. This boot-time check
    * covers historical rows that became undecodable after a schema migration, codec change, or
    * manual log fixture change. It deliberately runs over the projected state after migrations have
    * had a chance to repair old shapes.
    */
  def validateState(
      defs: Map[EntityName, EntityDef[?]],
      state: RawDb
  ): Either[List[StateDecodeFailure], Unit] =
    val failures =
      defs.values.toList
        .flatMap(ed => validateEntity(ed, state))
    if failures.isEmpty then Right(())
    else Left(failures.sortBy(f => (f.entity.value, f.ref.value)))

  def formatFailures(failures: List[StateDecodeFailure], maxShown: Int = 8): String =
    val shown = failures.take(maxShown).map(_.message).mkString("; ")
    val remaining = failures.size - maxShown
    if remaining > 0 then s"$shown; ... and $remaining more"
    else shown

  private def validateEntity(
      ed: EntityDef[?],
      state: RawDb
  ): List[StateDecodeFailure] =
    state
      .getOrElse(ed.name, Map.empty[Ref, EntityInstance])
      .toList
      .flatMap { case (ref, inst) =>
        decodeInstance(inst)(using ed.decoder) match
          case Right(_) => Nil
          case Left(failure) =>
            List(StateDecodeFailure(ed.name, ref, failure))
      }
