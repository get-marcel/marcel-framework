package marcel.sync

import marcel.core.*
import marcel.read.*

private[marcel] object SyncCacheProjection:
  enum Miss:
    case Format, Identity, Schema, Principal, Position, Coverage

  def principal[A](viewer: AuthorizedViewer[A]): CachedPrincipal = viewer match
    case AuthorizedViewer.Anonymous(_) => CachedPrincipal.Anonymous
    case AuthorizedViewer.Admitted(user, _) => CachedPrincipal.Admitted(user.id)

  def validate[A](
      record: SyncCacheRecordV2[A],
      identity: SyncIdentity,
      schemaHash: SyncSchemaHash
  ): Either[Miss, SyncCacheRecordV2[A]] =
    if record.v != 2 then Left(Miss.Format)
    else if record.identity != identity then Left(Miss.Identity)
    else if record.schemaHash != schemaHash then Left(Miss.Schema)
    else if record.principal != principal(record.snapshot.viewer) then Left(Miss.Principal)
    else Right(record)

  def durable[A](
      snapshot: HeldSnapshot[A],
      ephemeral: Set[EntityName]
  ): HeldSnapshot[A] =
    snapshot.copy(
      rows = snapshot.rows.filterNot((entity, _) => ephemeral.contains(entity)),
      covers = CoverState(
        snapshot.covers.keys.filterNot(key => ephemeral.contains(key.entityName)),
        snapshot.covers.latestExhausted.filterNot(ephemeral.contains)
      )
    )

  def offer[A](record: SyncCacheRecordV2[A]): CacheOffer =
    CacheOffer(
      record.snapshot.position,
      record.identity,
      record.schemaHash,
      record.principal,
      record.snapshot.covers
    )

  def reuse[A](
      result: SyncBootstrap.ReuseCache[A],
      record: SyncCacheRecordV2[A],
      ephemeral: Set[EntityName]
  ): Either[Miss, AuthorizedSnapshot[A]] =
    if result.position != record.snapshot.position then Left(Miss.Position)
    else if durable(
        HeldSnapshot(result.position, result.cursor, Map.empty, result.viewer, result.covers),
        ephemeral
      ).covers != record.snapshot.covers
    then Left(Miss.Coverage)
    else if principal(result.viewer) != record.principal then Left(Miss.Principal)
    else
      Right(
        AuthorizedSnapshot(
          result.position,
          result.cursor,
          result.ephemeral.foldLeft(record.snapshot.rows) { case (rows, (entity, fresh)) =>
            rows.updated(entity, fresh)
          },
          result.viewer,
          result.covers,
          result.liveResults,
          result.histories,
          result.commandOutcomes
        )
      )

  def anonymousPaint[A](record: SyncCacheRecordV2[A]): Option[HeldSnapshot[A]] =
    Option.when(
      record.identity == SyncIdentity.of(
        None
      ) && record.principal == CachedPrincipal.Anonymous && record.snapshot.viewer.actor.isEmpty
    )(record.snapshot)
