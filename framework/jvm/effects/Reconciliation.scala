package marcel.effects

import marcel.core.AppCodeFailure
import marcel.read.TypedDb

/** How a handler settles an attempt whose provider outcome is unknown; handlers default to
  * `Manual`.
  *
  * {{{
  * override def reconciliation = Reconciliation.automatic() { (req, ctx, ports) =>
  *   ports.payments.findCharge_!(ctx.callReference).map(_.flatMap(charge =>
  *     charge.state match
  *       case ChargeState.Paid => Some(ReconciledOutcome.Succeeded(charge.id))
  *       case ChargeState.Declined(error) => Some(ReconciledOutcome.Failed(error))
  *       case ChargeState.Pending => None
  *   ))
  * }
  * }}}
  */
enum Reconciliation[-S, -Ports, -Call, +Err, +Result]:

  /** An operator resolves every parked unknown outcome on the jobs page. */
  case Manual

  /** `find` looks up the call `execute` made by `ctx.callReference`, which `execute` must mark the
    * call with: a call that reached the provider without it cannot be found. It receives the
    * request for a captured handler, the request and prepared value for a materialized one, and
    * only reads. Each of at most `policy.maxAttempts` attempts runs it once, spaced by `policy`'s
    * delays counted from each lookup's start; `Right(None)`, for no record or a pending call, and
    * `Left`, for a failed lookup, both look again, and the effect parks for a person once `policy`
    * ends. A concurrent write that changes what `find` read ends its attempt, which still counts. A
    * person's confirmed success gets one lookup.
    */
  case Automatic(policy: RetryPolicy, find: ReconciliationLookup[S, Ports, Call, Err, Result])

object Reconciliation:

  /** Up to eight lookups over roughly an hour, without jitter. */
  val defaultPolicy: RetryPolicy =
    RetryPolicy.exponential(
      maxAttempts = 8,
      baseDelayMs = 30_000L,
      maxDelayMs = 1_800_000L,
      jitter = false
    )

  def automatic[S, Ports, Call, Err, Result](policy: RetryPolicy = defaultPolicy)(
      find: ReconciliationLookup[S, Ports, Call, Err, Result]
  ): Reconciliation[S, Ports, Call, Err, Result] =
    Automatic(policy, find)

  /** `declared` with the stored `call` it looks up; a throw from either cannot run. */
  private[marcel] def resolved[S, Ports, Call, Err, Result](
      declared: => Reconciliation[S, Ports, Call, Err, Result],
      call: => Either[HandlerFailure.Unrunnable, Call],
      encode: Err => EncodedKnownError
  )(onFound: (Call, Result, EffectCtx) => LocalCompletion): ReconciliationMode[Ports] =
    evaluated("the reconciliation declaration", declared) match
      case Left(detail) => ReconciliationMode.Unrunnable(detail)
      case Right(Manual) => ReconciliationMode.Manual
      case Right(Automatic(policy, find)) =>
        evaluated("preparing the stored call", call).flatMap(_.left.map(_.detail)) match
          case Left(detail) => ReconciliationMode.Unrunnable(detail)
          case Right(made) =>
            ReconciliationMode.Automatic(
              policy,
              (ctx, ports, db) => lookedUp(find, made, ctx, ports, db, encode)(onFound)
            )

  private def lookedUp[S, Ports, Call, Err, Result](
      find: ReconciliationLookup[S, Ports, Call, Err, Result],
      made: Call,
      ctx: EffectCtx,
      ports: Ports,
      db: TypedDb[Any],
      encode: Err => EncodedKnownError
  )(onFound: (Call, Result, EffectCtx) => LocalCompletion): LookupAnswer =
    given TypedDb[S] = db.as[S]
    given ReadEffect = new ReadEffect()
    val answer = AppCodeFailure.caught:
      find(made, ctx, ports) match
        case Right(Some(ReconciledOutcome.Succeeded(result))) =>
          LookupAnswer.Succeeded(onFound(made, result, ctx))
        case Right(Some(ReconciledOutcome.Failed(error))) =>
          LookupAnswer.Failed(described(encode(error)))
        case Right(None) => LookupAnswer.NoRecord
        case Left(failure) => LookupAnswer.Unanswered(failure.mapKnown(encode))
    answer.fold(LookupAnswer.Threw(_), identity)

  // The writer requires a nonblank provider failure.
  private def described(error: EncodedKnownError): EncodedKnownError =
    if error.description.trim.nonEmpty then error
    else error.copy(description = "the provider reported that the call failed")

  private def evaluated[A](what: String, value: => A): Either[String, A] =
    AppCodeFailure
      .caught(value)
      .left
      .map(thrown =>
        s"$what threw ${thrown.getClass.getSimpleName}: " +
          Option(thrown.getMessage).getOrElse("")
      )

/** What a handler can do about one stored effect's unknown outcome, resolved once per attempt. */
private[marcel] enum ReconciliationMode[-Ports]:
  case Manual
  case Automatic(policy: RetryPolicy, lookup: (EffectCtx, Ports, TypedDb[Any]) => LookupAnswer)
  case Unrunnable(detail: String)

/** One lookup of what became of a call whose outcome is unknown. */
type ReconciliationLookup[-S, -Ports, -Call, +Err, +Result] =
  (Call, EffectCtx, Ports) => (TypedDb[S], ReadEffect) ?=> Either[
    PortFailure[Err],
    Option[ReconciledOutcome[Err, Result]]
  ]

/** A final outcome of this exact call; never "not found" or "pending". */
enum ReconciledOutcome[+Err, +Result]:
  /** The call took effect; the effect settles as `Sent` and `onSucceeded` runs with `result`. When
    * the hook cannot run or its drafts are rejected, the effect gets a repair mark instead.
    */
  case Succeeded(result: Result)

  /** The call ended with `error`; the effect settles as `Failed` and `onTerminalFailure` runs. When
    * the hook cannot run or its drafts are rejected, the effect gets a repair mark instead.
    */
  case Failed(error: Err)

final case class PreparedCall[+E, +Prepared](request: E, prepared: Prepared)

/** Whether a handler's `Result` carries data a person cannot supply when confirming success without
  * a lookup. For `Unit` that confirmation runs `onSucceeded`; for any other result it marks the
  * effect for local repair.
  */
sealed trait ResultShape[A]:
  private[marcel] def withoutData: Option[A]

object ResultShape extends LowPriorityResultShape:
  given unit: ResultShape[Unit] with
    private[marcel] def withoutData: Option[Unit] = Some(())

trait LowPriorityResultShape:
  given carriesData[A]: ResultShape[A] with
    private[marcel] def withoutData: Option[A] = None

private[marcel] enum LookupAnswer:
  case Succeeded(completion: LocalCompletion)
  case Failed(error: EncodedKnownError)
  case NoRecord
  case Unanswered(failure: PortFailure[EncodedKnownError])
  case Threw(thrown: Throwable)
