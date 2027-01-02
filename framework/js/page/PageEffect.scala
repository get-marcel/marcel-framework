package marcel.page

import cats.effect.IO
import marcel.core.*
import marcel.entity.*
import marcel.read.*
import marcel.transport.SeenArgument
import marcel.ui.ToastIntent
import tyrian.Cmd

/** One typed instruction from a page to the shell. */
sealed trait PageEffect[+Msg, -S, -AuthContext]:
  /** Lift page-local messages into the app's `PageMsg` sum. */
  final def map[NextMsg](f: Msg => NextMsg): PageEffect[NextMsg, S, AuthContext] =
    this match
      case PageEffect.None => PageEffect.None
      case PageEffect.Run(command) => PageEffect.Run(command.map(f))
      case PageEffect.Batch(first, second) =>
        PageEffect.Batch(first.map(f), second.map(f))
      case PageEffect.Error(message) => PageEffect.Error(message)
      case PageEffect.Logout => PageEffect.Logout
      case PageEffect.Navigation(destination) => PageEffect.Navigation(destination)
      case command @ PageEffect.Command(_, _, _) => command
      case PageEffect.Query(spec, args, reqId) => PageEffect.Query(spec, args, reqId)
      case PageEffect.Toast(intent) => PageEffect.Toast(intent)
      case PageEffect.SetPresence(secret) => PageEffect.SetPresence(secret)

object PageEffect:
  case object None extends PageEffect[Nothing, Any, Any]

  /** Run browser work scoped to the current page epoch. */
  final case class Run[Msg](command: Cmd[IO, Msg]) extends PageEffect[Msg, Any, Any]

  /** Interpret two simultaneous effects from left to right. */
  final case class Batch[Msg, S, AuthContext] private[marcel] (
      first: PageEffect[Msg, S, AuthContext],
      second: PageEffect[Msg, S, AuthContext]
  ) extends PageEffect[Msg, S, AuthContext]

  def batch[Msg, S, AuthContext](
      first: PageEffect[Msg, S, AuthContext],
      second: PageEffect[Msg, S, AuthContext]
  ): PageEffect[Msg, S, AuthContext] =
    Batch(first, second)

  final case class Error(message: String) extends PageEffect[Nothing, Any, Any]

  /** Sign out through the shell's canonical teardown. */
  case object Logout extends PageEffect[Nothing, Any, Any]

  /** App pages open as their URL does; other targets load in this tab. */
  object Navigate:
    def apply[Target](to: Target)(using
        navigationTarget: NavigationTarget[Target]
    ): PageEffect[Nothing, Any, Any] =
      Navigation(navigationTarget.destinationOf(to))

  private[marcel] final case class Navigation(destination: Destination)
      extends PageEffect[Nothing, Any, Any]

  /** Dispatch a command created by a framework handle. */
  final case class Command[S, AuthContext, A] private[marcel] (
      spec: CommandSpec[S, AuthContext, A, Any],
      args: A,
      reqId: Option[ClientReqId] = Option.empty,
      private[marcel] val seen: Map[String, SeenArgument] = Map.empty
  ) extends PageEffect[Nothing, S, AuthContext]:
    def authorizeForUi(
        actor: Option[User],
        db: TypedDb[S],
        authContext: AuthContext
    ): List[OperationError] =
      spec.authorize(args, actor, db, authContext)

    def canRun(actor: Option[User], db: TypedDb[S], authContext: AuthContext): Boolean =
      authorizeForUi(actor, db, authContext).isEmpty

  object Command:
    def unapply[S, AuthContext, A](
        command: Command[S, AuthContext, A]
    ): Some[(CommandSpec[S, AuthContext, A, Any], A, Option[ClientReqId])] =
      Some((command.spec, command.args, command.reqId))

  /** Dispatch a read-only query created by `QueryHandle.run`. */
  final case class Query[S, AuthContext, A, R] private[marcel] (
      spec: QuerySpec[S, AuthContext, A, Any, R],
      args: A,
      reqId: ClientReqId
  ) extends PageEffect[Nothing, S, AuthContext]:
    def authorizeForUi(
        actor: Option[User],
        db: TypedDb[S],
        authContext: AuthContext
    ): List[OperationError] =
      spec.authorize(args, actor, db, authContext)

  /** Show a transient toast. The shell owns the queue and automatic dismissal. */
  final case class Toast(intent: ToastIntent) extends PageEffect[Nothing, Any, Any]

  /** Bind or clear this session's presence secret on the commits WebSocket. */
  final case class SetPresence(secret: Option[String]) extends PageEffect[Nothing, Any, Any]
