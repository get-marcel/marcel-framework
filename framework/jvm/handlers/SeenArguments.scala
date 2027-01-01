package marcel.handlers

import marcel.core.*
import marcel.entity.*
import marcel.policy.RowReader
import marcel.read.{TypedDb, decodeInstance}
import marcel.transport.SeenArgument

import cats.data.NonEmptyList
import io.circe.Json

/** What the form showed for each plain argument, keyed by argument. */
private[marcel] final case class SeenArguments(
    arguments: Map[String, SeenArgument],
    entityDefs: Map[EntityName, EntityDef[?]],
    past: PastRows
):
  import SeenArguments.*

  /** Compares only a value that an argument of the same name holds. */
  def conflictsIn(
      args: Json,
      drafts: List[EventDraft],
      db: TypedDb[?],
      actor: Option[User],
      reader: RowReader,
      sensitive: Set[String],
      canRefuse: Boolean
  ): ArgumentConflicts =
    val sent = args.asObject.fold(Map.empty[String, SentArgument])(
      _.toMap
        .removedAll(sensitive)
        .flatMap((name, value) =>
          arguments.get(name).map(shown => name -> SentArgument(name, value, shown))
        )
    )
    val writes =
      if sent.isEmpty then Nil
      else
        drafts.flatMap {
          case EventDraft.FieldUpdated(entity, ref, data, _) =>
            definitionOf(entity).toList.flatMap(writesTo(_, ref, data, sent, db, reader))
          case _ => Nil
        }
    val creations =
      if sent.isEmpty then Nil
      else
        drafts.flatMap {
          case EventDraft.EntityCreated(entity, data, _) =>
            definitionOf(entity).map { entityDef =>
              // The writer stamps the owner only after the handler.
              val owner = entityDef.ownership.zip(actor.map(user => Json.fromString(user.id.value)))
              val stored =
                sent.values.filter(argument => data.get(argument.name).contains(argument.value))
              Creation(entityDef, data ++ owner, stored.toList)
            }
          case _ => None
        }
    val perArgument = writes.groupBy(_.argument.name).toList.sortBy(_._1).map(_._2).map(settled)
    ArgumentConflicts(
      changes = perArgument.flatMap(_.left.getOrElse(Nil)),
      outdated = perArgument.flatMap(_.toOption),
      compared = (writes.map(_.argument.name) ++ creations.flatMap(_.stored.map(_.name))).toSet,
      wasRowRemoved = canRefuse && creations.exists(replacesRemovedRow(_, reader))
    )

  // An ephemeral entity leaves nothing in the log to compare with.
  private def definitionOf(entity: EntityName): Option[EntityDef[?]] =
    entityDefs.get(entity).filterNot(_.ephemeral)

  private def settled(
      writes: List[Write]
  ): Either[List[ConflictFacts.Change], ArgumentConflicts.Outdated] =
    val (agreeing, differing) = writes.partition(_.isStored)
    val newer = differing.headOption.collect {
      case Write(argument, Some(row))
          if argument.shown.wasLeftAlone && agreeing.isEmpty && differing.forall(write =>
            write.row.exists(other => other.hasShown(argument.value) && other.holds(row.current))
          ) =>
        ArgumentConflicts.Outdated(argument.name, argument.value, row.current)
    }
    newer.toRight(
      for
        write <- differing
        row <- write.row
        if !row.lastShown.exists(row.holds)
      yield ConflictFacts.Change(write.argument.name, row.lastShown, row.current)
    )

  // A draft leaves out a field whose row holds the value already.
  private def writesTo[E](
      entityDef: EntityDef[E],
      ref: Ref,
      data: Map[String, Json],
      sent: Map[String, SentArgument],
      db: TypedDb[?],
      reader: RowReader
  ): List[Write] =
    db.findOne(entityDef, ref).toOption.toList.flatMap { row =>
      val stored = encodeAsMap(row)(using entityDef.encoder)
      // Never compare a row the sender may not read: a refusal would reveal it.
      val canRead = reader.canRead(entityDef, row)
      sent.values.toList
        .filter(argument => entityDef.fields.contains(argument.name))
        .flatMap { argument =>
          val isSame = isSameIn(entityDef, stored, argument.name)
          val current = stored.getOrElse(argument.name, Json.Null)
          val written = data.getOrElse(argument.name, current)
          if !isSame(written, argument.value) then None
          else if !canRead then Option.when(data.contains(argument.name))(Write(argument, None))
          else
            past
              .shownSince(entityDef, ref, argument.shown.at)
              .map { rows =>
                val shown = rows.map(
                  _.filter(isReadable(entityDef, _, reader))
                    .map(_.getOrElse(argument.name, Json.Null))
                )
                Write(argument, Some(ComparedRow(current, shown, isSame)))
              }
        }
    }

  private def replacesRemovedRow(creation: Creation, reader: RowReader): Boolean =
    val Creation(entityDef, created, stored) = creation
    entityDef.uniqueness.nonEmpty &&
    stored.map(_.shown.at).distinct.exists { position =>
      past.deletedLike(entityDef, created, position).exists { ref =>
        past.shownSince(entityDef, ref, position).exists { shown =>
          shown.last.isDefined && shown.head.exists(row =>
            entityDef.uniqueness.exists(Uniqueness.holdSameKey(entityDef, _, row, created)) &&
              isReadable(entityDef, row, reader)
          )
        }
      }
    }

private[marcel] object SeenArguments:
  private final case class SentArgument(name: String, value: Json, shown: SeenArgument)

  /** `row` is `None` when the sender may not read it. */
  private final case class Write(argument: SentArgument, row: Option[ComparedRow]):
    def isStored: Boolean = row.exists(_.holds(argument.value))

  /** `shown` holds each value that the sender's tab showed, oldest first. */
  private final case class ComparedRow(
      current: Json,
      shown: NonEmptyList[Option[Json]],
      isSame: (Json, Json) => Boolean
  ):
    def holds(value: Json): Boolean = isSame(current, value)
    def hasShown(value: Json): Boolean = shown.exists(_.exists(isSame(_, value)))
    def lastShown: Option[Json] = shown.last

  private final case class Creation(
      entityDef: EntityDef[?],
      data: EntityInstance,
      stored: List[SentArgument]
  )

  private def isSameIn(entityDef: EntityDef[?], row: EntityInstance, field: String)(
      left: Json,
      right: Json
  ): Boolean =
    EncodedValue.areSame(left, right)(value =>
      decodeInstance(row.updated(field, value))(using entityDef.decoder)
    )

  private def isReadable[E](
      entityDef: EntityDef[E],
      row: EntityInstance,
      reader: RowReader
  ): Boolean =
    decodeInstance(row)(using entityDef.decoder).exists(reader.canRead(entityDef, _))
