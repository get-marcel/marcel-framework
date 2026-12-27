package marcel.platform

import marcel.core.*
import marcel.read.*
import marcel.i18n.CopyText

/** Full-collection reads for `@unbounded` entities on the JVM. Use `db.comments.asFull.find(ref)`
  * for an `Option` or `db.comments.asFull.referencing(_.taskId, ref)` for a `List`.
  */
trait PartialEntityViewPlatform:

  extension [A](view: PartialEntityView[A])

    /** The unrestricted view of the same rows — the server holds the full projection. */
    def asFull: EntityView[A] = new EntityView[A](view.source, view.ed)

    /** The record's committed history up to the db's log position, oldest first. */
    def readHistory(ref: RefTo[A])(using HasHistory[A]): List[HistoryEntry[A]] =
      view.asFull.readHistory(ref)

    def all: List[A] = view.asFull.all

    inline def where(inline p: A => Boolean): List[A] = view.asFull.where(p)

    def count: Int = view.asFull.count
    inline def count(inline p: A => Boolean): Int = view.asFull.count(p)

    def findByRef(ref: Ref): Option[A] = view.asFull.findByRef(ref)

    def findOrReject(ref: RefTo[A], code: String): Either[OperationError, A] =
      view.asFull.findOrReject(ref, code)

    def findOrReject(
        ref: RefTo[A],
        code: String,
        reason: CopyText[EmptyTuple]
    ): Either[OperationError, A] =
      view.asFull.findOrReject(ref, code, reason)

    def findByRefOrReject(ref: Ref, code: String): Either[OperationError, A] =
      view.asFull.findByRefOrReject(ref, code)

    def findByRefOrReject(
        ref: Ref,
        code: String,
        reason: CopyText[EmptyTuple]
    ): Either[OperationError, A] =
      view.asFull.findByRefOrReject(ref, code, reason)

    def findOrReject(ref: RefTo[A], err: => OperationError): Either[OperationError, A] =
      view.asFull.findOrReject(ref, err)

    def requireExists(ref: RefTo[A], err: => OperationError): Either[OperationError, Unit] =
      view.asFull.requireExists(ref, err)

    inline def firstOrReject(code: String, reason: CopyText[EmptyTuple])(
        inline p: A => Boolean
    ): Either[OperationError, A] =
      view.asFull.firstOrReject(code, reason)(p)

trait EntityViewPlatform:

  extension [A](view: EntityView[A])

    /** The record's committed history up to the db's log position, oldest first; empty when the
      * record has no entry there. Reads the event log from disk, and makes a command re-run when
      * any other commit lands. Throws [[HistoryReadException]] where the db cannot answer (see
      * [[HistoryReadFailure]]).
      */
    def readHistory(ref: RefTo[A])(using HasHistory[A]): List[HistoryEntry[A]] =
      view.history(ref) match
        case SliceOne.Found(entries) => entries.toList
        case SliceOne.Absent => Nil
        case SliceOne.Pending =>
          throw IllegalStateException("a server db answered history with Pending")
