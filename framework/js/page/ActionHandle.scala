package marcel.page

import io.circe.Json
import marcel.core.*
import marcel.entity.*
import marcel.read.*
import marcel.effects.BrowserClock
import marcel.i18n.{t, FrameworkCopy, Message}

final case class ActionHandle[S, AuthContext, A](
    spec: CommandSpec[S, AuthContext, A, Any],
    pending: Boolean = false,
    lastReqId: Option[ClientReqId] = None,
    lastError: Option[String] = None,
    confirmed: Boolean = false,
    private[marcel] val submissions: Map[Json, ActionHandle.Submission] = Map.empty,
    private[marcel] val editConflict: Option[ClientReqId] = None
):
  /** Once retry is offered, the same arguments resend the original request. Different arguments
    * start an independent request on this handle.
    */
  def run(
      args: A,
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  ): (ActionHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext]) =
    if pending then (this, PageEffect.None)
    else
      val encoded = spec.argsEncoder(args)
      submissions.get(encoded) match
        case Some(submission) =>
          submission.recovery match
            case Some(phase) if phase.canRetry =>
              dispatch(
                args,
                encoded,
                submission.copy(recovery = Some(CommandRecoveryPhase.Retrying))
              )
            case recovery =>
              val active = copy(
                lastReqId = Some(submission.id),
                pending = true,
                lastError = None,
                confirmed = false,
                editConflict = None
              )
              (recovery.fold(active)(phase => active.withRecoveryFeedback(phase)), PageEffect.None)
        case None =>
          val errors =
            spec.validate(args, db, BrowserClock) ++ spec.authorize(args, actor, db, authContext)
          errors.headOption match
            case Some(err) =>
              (
                copy(
                  lastReqId = None,
                  lastError = Some(t(OperationError.message(err))),
                  confirmed = false,
                  editConflict = None
                ),
                PageEffect.None
              )
            case None =>
              dispatch(args, encoded, ActionHandle.Submission(ClientReqId.fresh()))

  private def dispatch(
      args: A,
      encoded: Json,
      submission: ActionHandle.Submission
  ): (ActionHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext]) =
    (
      copy(
        pending = true,
        lastReqId = Some(submission.id),
        lastError = None,
        confirmed = false,
        submissions = submissions.updated(encoded, submission),
        editConflict = None
      ),
      PageEffect.Command(spec, args, reqId = Some(submission.id))
    )

  def confirm(clientReqId: ClientReqId): ActionHandle[S, AuthContext, A] =
    settle(clientReqId, isConfirmed = true, None, isEditConflict = false)

  def reject(
      clientReqId: ClientReqId,
      errors: List[OperationError]
  ): ActionHandle[S, AuthContext, A] =
    settle(
      clientReqId,
      isConfirmed = false,
      Some(
        errors.headOption.fold(t(FrameworkCopy.actionRejected))(error =>
          t(OperationError.message(error))
        )
      ),
      isEditConflict = errors.exists(OperationError.code(_) == FrameworkErrors.EditConflict)
    )

  def fail(clientReqId: ClientReqId, message: Message): ActionHandle[S, AuthContext, A] =
    settle(clientReqId, isConfirmed = false, Some(t(message)), isEditConflict = false)

  private def settle(
      clientReqId: ClientReqId,
      isConfirmed: Boolean,
      error: => Option[String],
      isEditConflict: Boolean
  ): ActionHandle[S, AuthContext, A] =
    val remaining = submissions.filterNot((_, submission) => submission.id == clientReqId)
    if lastReqId.contains(clientReqId) then
      copy(
        pending = false,
        lastReqId = None,
        lastError = error,
        confirmed = isConfirmed,
        submissions = remaining,
        editConflict = Option.when(isEditConflict)(clientReqId)
      )
    else if remaining.size == submissions.size then this
    else
      copy(
        submissions = remaining,
        editConflict = Option.when(isEditConflict)(clientReqId).orElse(editConflict)
      )

  private[marcel] def retains(clientReqId: ClientReqId): Boolean =
    submissions.valuesIterator.exists(_.id == clientReqId)

  private[marcel] def recovering(
      clientReqId: ClientReqId,
      phase: CommandRecoveryPhase
  ): ActionHandle[S, AuthContext, A] =
    val observed = submissions
      .find((_, submission) => submission.id == clientReqId)
      .fold(this) { (encoded, submission) =>
        copy(submissions = submissions.updated(encoded, submission.copy(recovery = Some(phase))))
      }
    if lastReqId.contains(clientReqId) then observed.withRecoveryFeedback(phase) else observed

  private def withRecoveryFeedback(phase: CommandRecoveryPhase): ActionHandle[S, AuthContext, A] =
    val message =
      if phase.canRetry then Message(FrameworkCopy.actionRetryOriginal) else phase.message
    copy(pending = !phase.canRetry, lastError = Some(t(message)))

  def clearError: ActionHandle[S, AuthContext, A] = copy(lastError = None, editConflict = None)

  def clearConfirmed: ActionHandle[S, AuthContext, A] = copy(confirmed = false)

object ActionHandle:
  private[marcel] final case class Submission(
      id: ClientReqId,
      recovery: Option[CommandRecoveryPhase] = None
  )

  def unapply[S, AuthContext, A](handle: ActionHandle[S, AuthContext, A]) =
    (handle.spec, handle.pending, handle.lastReqId, handle.lastError, handle.confirmed)

extension [S, AuthContext, A, P](spec: CommandSpec[S, AuthContext, A, P])
  def action: ActionHandle[S, AuthContext, A] = ActionHandle(spec)
