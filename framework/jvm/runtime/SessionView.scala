package marcel.runtime

import marcel.core.*
import marcel.entity.*
import marcel.policy.{ReadPolicy, ViewerChange, ViewerRows}
import marcel.sync.*

/** A published state and the rows one session's viewer may read there. */
private[marcel] final case class SessionView[A] private (
    published: PublishedState,
    rows: ViewerRows[A]
):
  def viewer: AuthorizedViewer[A] = rows.viewer

  def includes(publication: PublishedCommit): Boolean =
    PublishedPosition.compare(publication.position, published.position).exists(_ <= 0)

  /** A publication queued before this view opened never moves it back. */
  def advance(
      publication: PublishedCommit,
      subject: Option[RefTo[User]],
      policy: ReadPolicy.Aux[?, A],
      defs: Map[EntityName, EntityDef[?]]
  ): (SessionView[A], ViewerChange[A]) =
    val change = policy.viewerChange(subject, rows, publication.commit, defs)
    val next =
      if includes(publication) then this
      else
        SessionView(
          PublishedState(publication.commit.afterState, publication.position),
          change.rows
        )
    (next, change)

private[marcel] object SessionView:
  def at[A](
      published: PublishedState,
      subject: Option[RefTo[User]],
      policy: ReadPolicy.Aux[?, A],
      defs: Map[EntityName, EntityDef[?]]
  ): SessionView[A] =
    SessionView(published, policy.viewerRows(subject, published.db, defs))
