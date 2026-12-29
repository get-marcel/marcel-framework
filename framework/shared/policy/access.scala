package marcel.policy

import marcel.core.*
import marcel.entity.*
import marcel.read.*

import marcel.i18n.{CopyText, FrameworkCopy, Message}

final case class AccessCtx[+S, +AuthContext](
    actor: Option[User],
    db: TypedDb[S],
    authContext: AuthContext
)

type CommandAccessCtx[+S] = AccessCtx[S, Unit]

// These flags derive auth reachability without inspecting opaque check lambdas.
final class AccessRule[-S, -AuthContext, -Target, +P] private[marcel] (
    val check: (Target, AccessCtx[S, AuthContext]) => Either[List[OperationError], P],
    val anonReachable: Boolean = true,
    val authReachable: Boolean = true
):
  // Metadata may hide the first-admin hint, but it never grants access.
  def requiresAuth: Boolean = !anonReachable && authReachable

  def prove(target: Target, ctx: AccessCtx[S, AuthContext]): Either[List[OperationError], P] =
    AppCodeFailure.contained(check(target, ctx))

  def authorize(target: Target, ctx: AccessCtx[S, AuthContext]): List[OperationError] =
    prove(target, ctx).fold(identity, _ => Nil)

  def allows(target: Target, ctx: AccessCtx[S, AuthContext]): Boolean =
    prove(target, ctx).isRight

  def and[S1 <: S, A1 <: AuthContext, Target1 <: Target](
      other: AccessRule[S1, A1, Target1, Any]
  ): AccessRule[S1, A1, Target1, P] =
    new AccessRule(
      (target, ctx) =>
        check(target, ctx) match
          case Left(errs) => Left(errs)
          case Right(proof) =>
            other.check(target, ctx) match
              case Left(errs) => Left(errs)
              case Right(_) => Right(proof),
      anonReachable = this.anonReachable && other.anonReachable,
      authReachable = this.authReachable && other.authReachable
    )

  def or[S1 <: S, A1 <: AuthContext, Target1 <: Target, P2](
      other: AccessRule[S1, A1, Target1, P2]
  ): AccessRule[S1, A1, Target1, P | P2] =
    new AccessRule(
      (target, ctx) =>
        check(target, ctx) match
          case Right(proof) => Right(proof)
          case Left(firstErrs) =>
            other.check(target, ctx) match
              case Right(proof2) => Right(proof2)
              case Left(secondErrs) => Left(firstErrs ++ secondErrs),
      anonReachable = this.anonReachable || other.anonReachable,
      authReachable = this.authReachable || other.authReachable
    )

object AccessRule:
  def apply[S, AuthContext, Target](
      check: (Target, AccessCtx[S, AuthContext]) => List[OperationError]
  ): AccessRule[S, AuthContext, Target, Unit] =
    new AccessRule((t, ctx) =>
      check(t, ctx) match
        case Nil => Right(())
        case errs => Left(errs)
    )

  // Custom checks default to anonymous-reachable unless framework-built.
  def proving[S, AuthContext, Target, P](
      check: (Target, AccessCtx[S, AuthContext]) => Either[List[OperationError], P]
  ): AccessRule[S, AuthContext, Target, P] =
    new AccessRule(check)

  // Actor-only rules use Any so contravariance accepts every app auth context.
  def public[S, Target]: AccessRule[S, Any, Target, Unit] =
    AccessRule((_, _) => Nil)

  def publicWithOptionalActor[S, Target]: AccessRule[S, Any, Target, Option[User]] =
    AccessRule.proving((_, ctx) => Right(ctx.actor))

  def authenticated[S, Target]: AccessRule[S, Any, Target, User] =
    new AccessRule(
      { (_, ctx) =>
        ctx.actor match
          case Some(user) => Right(user)
          case None => Left(List(loginRequired))
      },
      anonReachable = false,
      authReachable = true
    )

  def deny[S, Target](
      code: String = FrameworkErrors.Forbidden,
      message: Message = Message(FrameworkCopy.forbidden)
  ): AccessRule[S, Any, Target, Nothing] =
    new AccessRule(
      (_, _) => Left(List(OperationError.Permission(code, message))),
      anonReachable = false,
      authReachable = false
    )

  def deny[S, Target](
      code: String,
      message: CopyText[EmptyTuple]
  ): AccessRule[S, Any, Target, Nothing] =
    deny(code, Message(message))

  def when[S, AuthContext, Target](
      predicate: (Target, AccessCtx[S, AuthContext]) => Boolean,
      error: OperationError = permissionDenied
  ): AccessRule[S, AuthContext, Target, Unit] =
    AccessRule((target, ctx) => if predicate(target, ctx) then Nil else List(error))

  def sameUser[S, Target](
      userOf: Target => RefTo[User]
  ): AccessRule[S, Any, Target, User] =
    authenticated[S, Target].and(
      when(
        (target, ctx) => ctx.actor.exists(_.id == userOf(target)),
        OperationError.Permission(FrameworkErrors.NotOwner, Message(FrameworkCopy.notOwner))
      )
    )

  def requireScope[S, Target](
      scope: PermissionScope
  ): AccessRule[S, Any, Target, User] =
    requireScopes(_.has(scope))

  def requireScope[S, Target](
      scope: MarcelScope
  ): AccessRule[S, Any, Target, User] =
    requireScopes(_.has(scope.permission))

  def requireAnyScope[S, Target](
      scopes: PermissionScope*
  ): AccessRule[S, Any, Target, User] =
    requireScopes(_.hasAny(scopes*))

  @scala.annotation.targetName("requireAnyMarcelScope")
  def requireAnyScope[S, Target](
      scopes: MarcelScope*
  ): AccessRule[S, Any, Target, User] =
    requireScopes(_.hasAny(scopes.map(_.permission)*))

  def requireAllScopes[S, Target](
      scopes: PermissionScope*
  ): AccessRule[S, Any, Target, User] =
    requireScopes(_.hasAll(scopes*))

  @scala.annotation.targetName("requireAllMarcelScopes")
  def requireAllScopes[S, Target](
      scopes: MarcelScope*
  ): AccessRule[S, Any, Target, User] =
    requireScopes(_.hasAll(scopes.map(_.permission)*))

  private def requireScopes[S, Target](
      held: PermissionScopes => Boolean
  ): AccessRule[S, Any, Target, User] =
    new AccessRule(
      { (_, ctx) =>
        ctx.actor match
          case None => Left(List(loginRequired))
          case Some(user) =>
            if held(user.scopes) then Right(user) else Left(List(permissionDenied))
      },
      anonReachable = false,
      authReachable = true
    )

  private val loginRequired: OperationError =
    OperationError.Permission(FrameworkErrors.RequiresLogin, Message(FrameworkCopy.requiresLogin))

  private val permissionDenied: OperationError =
    OperationError.Permission(FrameworkErrors.Forbidden, Message(FrameworkCopy.forbidden))
