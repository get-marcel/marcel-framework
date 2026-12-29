package marcel.handlers

import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*

import io.circe.Json

import scala.util.control.NonFatal

/** A [[LiveQuerySpec]] plus the computation of its result from the full published state.
  *
  * `run` receives the proof the spec's `access` rule returned and reads only `db`: it has no ports
  * and no clock. The server runs it again after a commit changes an entity it or its access rule
  * read, so the result must depend only on `db`, `args` and the proof. It may also give one result
  * to readers whose proofs are equal. A throw reaches the watching page as a failed run and leaves
  * the subscription in place.
  *
  * A spec anyone may read uses [[PublicLiveQueryHandler]].
  */
abstract class LiveQueryHandler[-S, -AuthContext, A, P, R](
    val spec: LiveQuerySpec[S, AuthContext, A, P, R]
):
  def run(args: A, proof: P)(using db: TypedDb[S]): R

  private[marcel] final def admit(
      key: LiveQueryKey,
      actor: Option[User],
      authContext: AuthContext,
      db: TypedDb[Any]
  ): Either[LiveQueryFault, AdmittedLiveQuery] =
    spec.argsDecoder
      .decodeJson(key.args)
      .left
      .map(_ => LiveQueryFault.UndecodableArguments)
      .flatMap { args =>
        LiveQueryFault
          .caught(spec.access.prove(args, AccessCtx(actor, db.as[S], authContext)))
          .flatMap(_.left.map(_ => LiveQueryFault.AccessDenied))
          .map(proof =>
            AdmittedLiveQuery(
              proof,
              from => LiveQueryFault.caught(spec.resultEncoder(run(args, proof)(using from.as[S])))
            )
          )
      }

abstract class PublicLiveQueryHandler[-S, -AuthContext, A, R](
    publicSpec: LiveQuerySpec[S, AuthContext, A, Unit, R]
) extends LiveQueryHandler[S, AuthContext, A, Unit, R](publicSpec):
  def run(args: A)(using db: TypedDb[S]): R

  final def run(args: A, proof: Unit)(using db: TypedDb[S]): R = run(args)

private[marcel] enum LiveQueryFault:
  case UnknownQuery
  case UndecodableArguments
  case AccessDenied
  case HandlerError(cause: Throwable)

  def failure: LiveQueryFailure = this match
    case AccessDenied => LiveQueryFailure.Denied
    case UnknownQuery | UndecodableArguments | HandlerError(_) => LiveQueryFailure.Failed

private[marcel] object LiveQueryFault:
  def caught[A](body: => A): Either[LiveQueryFault, A] =
    try Right(AppCodeFailure.contained(body))
    catch case NonFatal(error) => Left(HandlerError(error))

  /** The wire outcome of a run: a denial stays distinct, every other fault is `Failed`. */
  def outcomeOf(result: Either[LiveQueryFault, Json]): LiveQueryOutcome =
    result.fold(fault => LiveQueryOutcome.Failure(fault.failure), LiveQueryOutcome.Ready(_))

/** Each `resultFrom` runs the handler again; readers with equal proofs may share its result. */
private[marcel] final case class AdmittedLiveQuery(
    proof: Any,
    resultFrom: TypedDb[Any] => Either[LiveQueryFault, Json]
)

/** Decides a subject's access to a live query against a state; every fault is returned as data. */
private[marcel] type LiveQueryAdmission =
  (LiveQueryKey, Option[RefTo[User]], TypedDb[Any]) => Either[LiveQueryFault, AdmittedLiveQuery]

/** Runs a live query as `subject` against a state; every fault is returned as data. */
private[marcel] type LiveQueryEvaluator =
  (LiveQueryKey, Option[RefTo[User]], TypedDb[Any]) => Either[LiveQueryFault, Json]
