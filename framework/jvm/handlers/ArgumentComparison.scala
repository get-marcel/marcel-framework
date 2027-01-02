package marcel.handlers

import marcel.core.*
import marcel.entity.*
import marcel.policy.RowReader
import marcel.read.{QueryDecodeFailure, TypedDb, decodeInstance}
import marcel.transport.{SeenArgument, SeenForm}

import cats.data.NonEmptyList
import cats.syntax.all.*
import io.circe.Json

/** Compares what the form showed with the rows that a command writes. */
private[marcel] final case class ArgumentComparison(
    arguments: Map[String, SeenArgument],
    patchPositions: Map[String, EventId],
    entityDefs: Map[EntityName, EntityDef[?]],
    past: PastRows
) extends ShownRows:
  import ArgumentComparison.*

  def rowsAtPositions[E](
      paths: Set[String],
      entityDef: EntityDef[E],
      ref: Ref,
      current: EntityInstance,
      reader: RowReader
  ): Map[String, Option[EntityInstance]] =
    val placed =
      if entityDef.ephemeral then Map.empty
      else patchPositions.filter((path, _) => paths(path))
    placed.groupMap(_._2)(_._1).flatMap { (position, placedThere) =>
      val row = past
        .rowAt(entityDef, ref, position, current)
        .flatMap(readable(entityDef, reader)(_).toOption.flatten)
      placedThere.map(_ -> row)
    }

  /** Compares only a field that an argument of the same name fills. */
  def conflictsIn(
      args: Json,
      drafts: List[EventDraft],
      db: TypedDb[?],
      actor: Option[User],
      reader: RowReader,
      sensitive: Set[String]
  ): ArgumentConflicts =
    val sent = args.asObject.fold(Map.empty[String, SentArgument])(
      _.toMap
        .removedAll(sensitive)
        .flatMap((name, value) => arguments.get(name).map(name -> SentArgument(name, value, _)))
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
              val kept =
                sent.values.filter(argument => data.get(argument.name).contains(argument.value))
              Creation(entityDef, data ++ owner, kept.toList)
            }
          case _ => None
        }
    val perArgument = writes.groupBy(_.argument.name).toList.sortBy(_._1).map(_._2).map(settled)
    ArgumentConflicts(
      changes = perArgument.flatMap(_.left.getOrElse(Nil)),
      outdated = perArgument.flatMap(_.toOption),
      compared = (writes.map(_.argument.name) ++ creations.flatMap(_.kept.map(_.name))).toSet,
      replaced = writes.filterNot(_.wasStored).map(_.argument.name).toSet,
      wasRowRemoved = creations.exists(replacesRemovedRow(_, reader))
    )

  // An ephemeral entity leaves nothing in the log to compare with.
  private def definitionOf(entity: EntityName): Option[EntityDef[?]] =
    entityDefs.get(entity).filterNot(_.ephemeral)

  private def settled(
      writes: List[Write]
  ): Either[List[ConflictFacts.Change], ArgumentConflicts.Outdated] =
    val differing = writes.filterNot(_.wasStored)
    val newer = differing.headOption.collect {
      case Write(argument, Some(row))
          if argument.seen.wasLeftAlone && differing.forall(write =>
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
      val current = encodeAsMap(row)(using entityDef.encoder)
      def currentOf(field: String): Json = current.getOrElse(field, Json.Null)
      val written = sent.values.toList.filter(argument =>
        entityDef.fields.contains(argument.name) && isSameIn(entityDef, current, argument.name)(
          data.getOrElse(argument.name, currentOf(argument.name)),
          argument.value
        )
      )
      // Never compare a row the sender may not read: a refusal would reveal it.
      if !reader.canRead(entityDef, row) then
        written.filter(argument => data.contains(argument.name)).map(Write(_, None))
      else
        for
          (position, arguments) <- written.groupBy(_.seen.at).toList
          rows <- shownRows(entityDef, ref, position, Some(current), reader).toList
          argument <- arguments
        yield
          val shown = rows.map(_.map(_.getOrElse(argument.name, Json.Null)))
          val isSame = isSameIn(entityDef, current, argument.name)
          Write(argument, Some(ComparedRow(currentOf(argument.name), shown, isSame)))
    }

  // None when a past row no longer decodes, which leaves nothing to compare.
  private def shownRows[E](
      entityDef: EntityDef[E],
      ref: Ref,
      position: EventId,
      current: Option[EntityInstance],
      reader: RowReader
  ): Option[NonEmptyList[Option[EntityInstance]]] =
    past
      .shownSince(entityDef, ref, position, current)
      .flatMap(_.traverse(_.flatTraverse(readable(entityDef, reader))).toOption)

  private def readable[E](entityDef: EntityDef[E], reader: RowReader)(
      row: EntityInstance
  ): Either[QueryDecodeFailure, Option[EntityInstance]] =
    decodeInstance(row)(using entityDef.decoder).map(decoded =>
      Option.when(reader.canRead(entityDef, decoded))(
        encodeAsMap(decoded)(using entityDef.encoder)
      )
    )

  private def replacesRemovedRow(creation: Creation, reader: RowReader): Boolean =
    val Creation(entityDef, created, kept) = creation
    entityDef.uniqueness.nonEmpty &&
    kept.map(_.seen.at).distinct.exists { position =>
      past.deletedLike(entityDef, created, position).exists { ref =>
        shownRows(entityDef, ref, position, None, reader).exists { shown =>
          shown.last.exists(row =>
            entityDef.uniqueness.exists(Uniqueness.holdSameKey(entityDef, _, row, created))
          )
        }
      }
    }

private[marcel] object ArgumentComparison:
  def of(
      form: SeenForm,
      entityDefs: Map[EntityName, EntityDef[?]],
      past: PastRows
  ): ArgumentComparison =
    val (arguments, patchPositions) = SeenArgument.split(form.arguments)
    ArgumentComparison(arguments, patchPositions, entityDefs, past)

  private final case class SentArgument(name: String, value: Json, seen: SeenArgument)

  /** `row` is `None` when the sender may not read it. */
  private final case class Write(argument: SentArgument, row: Option[ComparedRow]):
    def wasStored: Boolean = row.exists(_.isSent(argument.value))

  /** `shown` holds each value that the sender's tab showed, oldest first. */
  private final case class ComparedRow(
      current: Json,
      shown: NonEmptyList[Option[Json]],
      isSame: (Json, Json) => Boolean
  ):
    def holds(value: Json): Boolean = isSame(current, value)
    def isSent(value: Json): Boolean = isSentFor(current, value)
    def hasShown(value: Json): Boolean = shown.exists(_.exists(isSentFor(_, value)))
    def lastShown: Option[Json] = shown.last

    // A form strips each text, and sends null for an empty one.
    private def isSentFor(stored: Json, value: Json): Boolean =
      isSame(stored, value) || stored.asString
        .map(_.strip)
        .exists(text => value == (if text.isEmpty then Json.Null else Json.fromString(text)))

  private final case class Creation(
      entityDef: EntityDef[?],
      data: EntityInstance,
      // The arguments that the new row stores as they came.
      kept: List[SentArgument]
  )

  private def isSameIn(entityDef: EntityDef[?], row: EntityInstance, field: String)(
      left: Json,
      right: Json
  ): Boolean =
    EncodedValue.areSame(left, right)(value =>
      decodeInstance(row.updated(field, value))(using entityDef.decoder)
    )
