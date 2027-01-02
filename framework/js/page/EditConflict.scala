package marcel.page

import marcel.core.{ClientReqId, Ref}
import marcel.effects.{BrowserClock, ReadEffect}
import marcel.entity.{ConflictFacts, PatchConflicts}
import marcel.i18n.Message

import java.time.Instant

private[marcel] final case class EditConflict(
    reqId: ClientReqId,
    rows: Set[Ref],
    message: Message,
    facts: Option[ConflictFacts],
    refusedAt: Instant
):
  // A double click must not confirm a conflict nobody has read.
  def isUnread(args: Any): Boolean =
    val elapsed = EditConflict.now.toEpochMilli - refusedAt.toEpochMilli
    elapsed >= 0 && elapsed < EditConflict.DoubleClickMillis && EditConflict.rowsIn(args) == rows

private[marcel] object EditConflict:
  private val DoubleClickMillis = 1000L

  def refused(
      reqId: ClientReqId,
      rows: Set[Ref],
      message: Message,
      facts: Option[ConflictFacts]
  ): EditConflict = EditConflict(reqId, rows, message, facts, now)

  def rowsIn(args: Any): Set[Ref] =
    PatchConflicts.patchesIn(args).map((_, patch) => patch.rowRef.toRef).toSet

  private def now: Instant = BrowserClock.now_!()(using ReadEffect.grant)
