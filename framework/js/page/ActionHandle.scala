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
    private[marcel] val failure: Option[ActionHandle.Failure] = None,
    confirmed: Boolean = false,
    private[marcel] val submissions: Map[Json, ActionHandle.Submission[A]] = Map.empty,
    private[marcel] val editConflict: Option[EditConflict] = None,
    // Of a run that is not the last one, so `lastError` does not tell it.
    private[marcel] val earlierRefusal: Option[FieldRefusal] = None
):
  /** Why the last run failed, in the user's language. Reading it while the page is drawn counts as
    * showing it, so the shell gives no other notice of a refusal: read it only to draw it.
    */
  def lastError: Option[String] =
    failure.map { failed =>
      failed.cause match
        case ActionHandle.Cause.Fields(refusal) => FieldRefusals.show(refusal, refusal.fields)
        case ActionHandle.Cause.EditConflict(clientReqId) => ShownConflicts.show(clientReqId)
        case ActionHandle.Cause.Other => ()
      failed.text
    }

  private[marcel] def fieldRefusals: List[FieldRefusal] =
    failure.flatMap(_.cause.fieldRefusal).toList ++ earlierRefusal

  /** Once retry is offered, the same arguments resend the original request. Different arguments
    * start an independent request on this handle. After a refusal as an edit conflict, a run on the
    * same row within a second is taken for a double click and emits nothing.
    */
  def run(
      args: A,
      actor: Option[User],
      db: TypedDb[S],
      authContext: AuthContext
  ): (ActionHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext]) =
    if pending || editConflict.exists(_.isUnread(args)) then (this, PageEffect.None)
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
                failure = None,
                confirmed = false,
                editConflict = None,
                earlierRefusal = None
              )
              (recovery.fold(active)(phase => active.withRecoveryFeedback(phase)), PageEffect.None)
        case None =>
          val errors =
            spec.validate(args, db, BrowserClock) ++ spec.authorize(args, actor, db, authContext)
          Rejection.shownBy(spec, args, errors, HookFailures.report).headOption match
            case Some(rejection) =>
              (
                copy(
                  lastReqId = None,
                  failure = Some(
                    ActionHandle.Failure(
                      t(rejection.message),
                      causeOf(errors, isOutdatedPage = false)
                    )
                  ),
                  confirmed = false,
                  editConflict = None,
                  earlierRefusal = None
                ),
                PageEffect.None
              )
            case None =>
              dispatch(
                args,
                encoded,
                ActionHandle.Submission(ClientReqId.fresh(), args)
              )

  private def dispatch(
      args: A,
      encoded: Json,
      submission: ActionHandle.Submission[A]
  ): (ActionHandle[S, AuthContext, A], PageEffect[Nothing, S, AuthContext]) =
    (
      copy(
        pending = true,
        lastReqId = Some(submission.id),
        failure = None,
        confirmed = false,
        submissions = submissions.updated(encoded, submission),
        editConflict = None,
        earlierRefusal = None
      ),
      PageEffect.Command(spec, args, reqId = Some(submission.id))
    )

  def confirm(clientReqId: ClientReqId): ActionHandle[S, AuthContext, A] =
    settle(clientReqId, ActionHandle.Outcome.Confirmed)

  def reject(
      clientReqId: ClientReqId,
      errors: List[OperationError]
  ): ActionHandle[S, AuthContext, A] =
    refuse(clientReqId, errors, isOutdatedPage = false)

  private[marcel] def refuse(
      clientReqId: ClientReqId,
      errors: List[OperationError],
      isOutdatedPage: Boolean
  ): ActionHandle[S, AuthContext, A] =
    val rejections = submissions.valuesIterator
      .find(_.id == clientReqId)
      .fold(errors.map(Rejection.of[A](_)))(sent =>
        Rejection.shownBy(spec, sent.args, errors, HookFailures.report)
      )
    val message =
      rejections.headOption.fold(Message(FrameworkCopy.actionRejected))(_.message)
    val cause =
      if errors.exists(OperationError.code(_) == FrameworkErrors.EditConflict) then
        ActionHandle.Cause.EditConflict(clientReqId)
      else causeOf(errors, isOutdatedPage)
    settle(clientReqId, ActionHandle.Outcome.Failed(message, cause))

  private def causeOf(
      errors: List[OperationError],
      isOutdatedPage: Boolean
  ): ActionHandle.Cause =
    FieldRefusal
      .of(
        spec.name,
        errors.flatMap(_.fieldName).toSet,
        isOutdatedPage,
        customizedFields = Set.empty
      )
      .fold(ActionHandle.Cause.Other)(ActionHandle.Cause.Fields(_))

  def fail(clientReqId: ClientReqId, message: Message): ActionHandle[S, AuthContext, A] =
    settle(clientReqId, ActionHandle.Outcome.Failed(message, ActionHandle.Cause.Other))

  private def settle(
      clientReqId: ClientReqId,
      outcome: ActionHandle.Outcome
  ): ActionHandle[S, AuthContext, A] =
    val (settled, remaining) =
      submissions.partition((_, submission) => submission.id == clientReqId)
    val conflict = outcome match
      case ActionHandle.Outcome.Failed(message, ActionHandle.Cause.EditConflict(_)) =>
        settled.values.headOption
          .map(sent =>
            EditConflict.refused(clientReqId, EditConflict.rowsIn(sent.args), message, facts = None)
          )
      case ActionHandle.Outcome.Confirmed | ActionHandle.Outcome.Failed(_, _) => None
    val failed = outcome match
      case ActionHandle.Outcome.Failed(message, cause) =>
        Some(ActionHandle.Failure(t(message), cause))
      case ActionHandle.Outcome.Confirmed => None
    if lastReqId.contains(clientReqId) then
      copy(
        pending = false,
        lastReqId = None,
        failure = failed,
        confirmed = outcome == ActionHandle.Outcome.Confirmed,
        submissions = remaining,
        editConflict = conflict
      )
    else if settled.isEmpty then this
    else
      copy(
        submissions = remaining,
        editConflict = conflict.orElse(editConflict),
        earlierRefusal = failed.flatMap(_.cause.fieldRefusal).orElse(earlierRefusal)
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
    copy(
      pending = !phase.canRetry,
      failure = Some(ActionHandle.Failure(t(message), ActionHandle.Cause.Other))
    )

  def clearError: ActionHandle[S, AuthContext, A] =
    copy(failure = None, editConflict = None, earlierRefusal = None)

  def clearConfirmed: ActionHandle[S, AuthContext, A] = copy(confirmed = false)

object ActionHandle:
  private[marcel] final case class Failure(text: String, cause: Cause)

  private[marcel] enum Cause:
    case Fields(refusal: FieldRefusal)
    case EditConflict(clientReqId: ClientReqId)
    case Other

    def fieldRefusal: Option[FieldRefusal] = this match
      case Fields(refusal) => Some(refusal)
      case EditConflict(_) | Other => None

  private enum Outcome:
    case Confirmed
    case Failed(message: Message, cause: Cause)

  private[marcel] final case class Submission[+A](
      id: ClientReqId,
      args: A,
      recovery: Option[CommandRecoveryPhase] = None
  )

  def unapply[S, AuthContext, A](handle: ActionHandle[S, AuthContext, A]) =
    (handle.spec, handle.pending, handle.lastReqId, handle.failure.map(_.text), handle.confirmed)

extension [S, AuthContext, A, P](spec: CommandSpec[S, AuthContext, A, P])
  def action: ActionHandle[S, AuthContext, A] = ActionHandle(spec)
