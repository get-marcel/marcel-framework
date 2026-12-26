package app

import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*

// Every app entity needs an explicit read rule. Cross-row facts must use `viaRef` and viewer facts
// belong in AuthContext so the framework can derive websocket invalidation. An opaque lambda hides
// those dependencies and can leave stale rows; `unsafeOpaque` therefore requires an invalidation.
//
// AuthContext is reused for visibility and authorization; keep it cheap. UI visibility is not a
// security boundary: a public command can run with no actor.
//
object AppAccess:
  case class AuthContext(actor: Option[User]) derives MarcelCodec

  def buildAuthContext(actor: Option[User])(using
      @scala.annotation.unused db: Db
  ): AuthContext =
    AuthContext(actor)

  // `Any` lets this actor-only rule serve both read and command policies.
  def sameActor[T](userOf: T => RefTo[User]): AccessRule[Schema, Any, T, User] =
    AccessRule.sameUser[Schema, T](userOf)

  def ownerOfItem[T](itemOf: T => RefTo[ShoppingItem]): AccessRule[Schema, AuthContext, T, User] =
    AccessRule
      .authenticated[Schema, T]
      .and(
        AccessRule.when[Schema, AuthContext, T]((args, ctx) =>
          ctx.db.shoppingItems
            .find(itemOf(args))
            .exists(item => ctx.actor.exists(_.id == item.ownerId))
        )
      )

  // Scope changes require both a bounded `ScopeGrantingHandler` capability and a write-policy
  // grantor rule. Bootstrap the first privileged user through a migration.

object AppReadPolicy extends ReadPolicy[Schema]:
  type AuthContext = AppAccess.AuthContext

  def buildAuthContext(actor: Option[User])(using db: Db): AuthContext =
    AppAccess.buildAuthContext(actor)

  def rules: ReadRules[Schema, AuthContext] =
    ReadRules.exhaustive[Schema, AuthContext](
      ReadRuleEntry.of[Schema, AuthContext, ShoppingItem](
        ReadRule.sameUser[Schema, AuthContext, ShoppingItem](_.ownerId)
      )
    )

// One writer-enforced row rule per entity (permissions-read-policy skill).
val AppWritePolicy: WriteRules[Schema, AppAccess.AuthContext] =
  WriteRules.exhaustive[Schema, AppAccess.AuthContext](
    WriteRule.ownedBy[ShoppingItem]
  )
