package marcel.handlers

import marcel.core.*
import marcel.entity.*
import marcel.policy.RowReader
import marcel.read.TypedDb
import marcel.transport.SeenPosition

import io.circe.Json

/** Reads rows as they stood at an earlier log position. */
private[marcel] trait PastRows:
  /** The row `ref` as a form filled at `position` showed it; `None` when it showed no such row. */
  def rowAt(entityDef: EntityDef[?], ref: Ref, position: SeenPosition): Option[EntityInstance]

  /** The rows of `entity` deleted after `position`, newest first. */
  def deletedSince(entity: EntityName, position: SeenPosition): List[Ref]

/** What the form that sent a command showed for each plain argument, keyed by argument. */
private[marcel] final case class SeenArguments(
    positions: Map[String, SeenPosition],
    entityDefs: Map[EntityName, EntityDef[?]],
    past: PastRows
):
  /** The conflicts of the `drafts` that a command produced from `args` over `db`. Only a value that
    * an argument of the same name holds counts, so what the command works out itself never does.
    */
  def conflictsIn(
      args: Json,
      drafts: List[EventDraft],
      db: TypedDb[?],
      actor: Option[User],
      reader: RowReader,
      sensitive: Set[String]
  ): ArgumentConflicts.Found =
    if positions.isEmpty then ArgumentConflicts.Found.nothing
    else
      val argument = args.hcursor
      val compared = positions.removedAll(sensitive)
      def sent(data: Map[String, Json]): List[(String, Json)] =
        data.toList
          .filter((name, value) =>
            compared.contains(name) &&
              argument.downField(name).focus.getOrElse(Json.Null) == value
          )
          .sortBy(_._1)
      drafts
        .map {
          case EventDraft.FieldUpdated(entity, ref, data, _) =>
            definitionOf(entity).fold(ArgumentConflicts.Found.nothing)(
              updated(_, ref, sent(data), db, reader)
            )
          case EventDraft.EntityCreated(entity, data, _) =>
            val positionsSent = sent(data).map((name, _) => positions(name)).distinct
            val wasRemoved = definitionOf(entity).exists { entityDef =>
              // The writer stamps the owner only after the handler.
              val owner = entityDef.ownership.zip(actor.map(user => Json.fromString(user.id.value)))
              positionsSent.exists(
                showedRemovedRow(entityDef, owner.toList.toMap ++ data, _, reader)
              )
            }
            if wasRemoved then ArgumentConflicts.Found.removed
            else ArgumentConflicts.Found.nothing
          case _ => ArgumentConflicts.Found.nothing
        }
        .foldLeft(ArgumentConflicts.Found.nothing)(_ ++ _)

  // An ephemeral entity leaves nothing in the log to compare with.
  private def definitionOf(entity: EntityName): Option[EntityDef[?]] =
    entityDefs.get(entity).filterNot(_.ephemeral)

  private def updated[E](
      entityDef: EntityDef[E],
      ref: Ref,
      sent: List[(String, Json)],
      db: TypedDb[?],
      reader: RowReader
  ): ArgumentConflicts.Found =
    // Never compare a row the sender may not read: a refusal would reveal it.
    db.findOne(entityDef, ref)
      .toOption
      .filter(reader.canRead(entityDef, _))
      .fold(ArgumentConflicts.Found.nothing) { row =>
        val stored = encodeAsMap(row)(using entityDef.encoder)
        sent
          .filter((name, value) => stored.getOrElse(name, Json.Null) != value)
          .groupBy((name, _) => positions(name))
          .toList
          .flatMap { (position, fields) =>
            val shown = past.rowAt(entityDef, ref, position)
            fields.map { (name, value) =>
              val current = stored.getOrElse(name, Json.Null)
              shown.map(_.getOrElse(name, Json.Null)) match
                case Some(seen) if seen == current => ArgumentConflicts.Found.nothing
                case Some(seen) if seen == value =>
                  ArgumentConflicts.Found.untouched(name, current, value)
                case seen => ArgumentConflicts.Found.changed(name, seen, current)
            }
          }
          .foldLeft(ArgumentConflicts.Found.nothing)(_ ++ _)
      }

  private def showedRemovedRow[E](
      entityDef: EntityDef[E],
      created: EntityInstance,
      position: SeenPosition,
      reader: RowReader
  ): Boolean =
    entityDef.uniqueness.nonEmpty &&
      past.deletedSince(entityDef.name, position).exists { ref =>
        past.rowAt(entityDef, ref, position).exists { shown =>
          entityDef.uniqueness.exists(Uniqueness.holdSameKey(entityDef, _, shown, created)) &&
          entityDef.decoder
            .decodeJson(Json.fromFields(shown))
            .exists(reader.canRead(entityDef, _))
        }
      }

private[marcel] object SeenArguments:
  /** A command no form sent, or sent from a tab older than this check. */
  val none: SeenArguments = SeenArguments(
    Map.empty,
    Map.empty,
    new PastRows:
      def rowAt(entityDef: EntityDef[?], ref: Ref, position: SeenPosition) = None
      def deletedSince(entity: EntityName, position: SeenPosition) = Nil
  )

private[marcel] object ArgumentConflicts:
  /** `sentValues` holds what the person sent for each untouched argument. */
  final case class Found(
      kind: Conflict.Kind,
      changes: List[ConflictFacts.Change],
      untouched: List[ConflictFacts.Untouched],
      sentValues: Map[String, Json]
  ):
    def ++(other: Found): Found =
      Found(
        List(Conflict.Kind.Removed, Conflict.Kind.Created)
          .find(kind => this.kind == kind || other.kind == kind)
          .getOrElse(Conflict.Kind.Changed),
        (changes ++ other.changes).distinctBy(_.field),
        (untouched ++ other.untouched).distinctBy(_.field),
        sentValues ++ other.sentValues
      )

    /** Counts as changed an untouched argument whose newer value the command could not take. */
    def settlingUntouched: Found =
      untouched
        .map(value => Found.changed(value.field, sentValues.get(value.field), value.current))
        .foldLeft(copy(untouched = Nil))(_ ++ _)

  object Found:
    val nothing: Found = Found(Conflict.Kind.Changed, Nil, Nil, Map.empty)
    val removed: Found = nothing.copy(kind = Conflict.Kind.Removed)

    def changed(field: String, seen: Option[Json], current: Json): Found =
      nothing.copy(
        kind = if seen.isEmpty then Conflict.Kind.Created else Conflict.Kind.Changed,
        changes = List(ConflictFacts.Change(field, seen, current))
      )

    def untouched(field: String, current: Json, sent: Json): Found =
      nothing.copy(
        untouched = List(ConflictFacts.Untouched(field, current)),
        sentValues = Map(field -> sent)
      )
