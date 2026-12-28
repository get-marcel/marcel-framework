package marcel.auth

import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.read.*

import java.time.Instant

/** A linked external (social) identity — one upstream provider account, vouched for by the OAuth
  * broker.
  *
  * `provider` is the upstream IdP key (`"google"`, `"github"`). `subjectId` is that provider's
  * stable user id (`sub` for OIDC; the numeric account id for GitHub). The pair `(provider,
  * subjectId)` uniquely identifies an upstream account; a user may hold several (the same person
  * signing in with both Google and GitHub under one email). Linking happens in
  * `LinkOrCreateOAuthUserHandler` after the broker assertion is verified.
  */
case class ExternalIdentity(provider: String, subjectId: String) derives MarcelCodec

object ExternalIdentity:
  /** Finds the credentials that hold an identity. */
  private[marcel] val lookup: RowLookup[ExternalIdentity] =
    val credential = MarcelEntity.of[UserCredential]
    RowLookup(
      credential.name,
      row => decodeInstance(row)(using credential.decoder).toOption.map(_.externalIdentities.toSet)
    )(identity => List(identity.provider, identity.subjectId))

/** The server-only secrets behind one `User`, kept off the `User` row so nothing that serializes a
  * `User` (AuthContext, `/__marcel/auth/me`, query results, captured fields) can carry them to a
  * client. JVM-only and a system entity: only system handlers write it and its rows never reach a
  * client.
  *
  * `hashedPassword` is the BCrypt-hashed password (cost factor 12), or `None` for a user who only
  * ever signed in socially. Never store plaintext; hash before issuing
  * `RegisterUser`/`ChangePassword`. `externalIdentities` are the linked social accounts, empty for
  * a password-only user. A `User` with no credential row at all (a migration-seeded shell) reads as
  * password-less and identity-less through [[UserCredentials]].
  */
@systemEntity
@uniqueKeys("userId")
case class UserCredential(
    id: RefTo[UserCredential],
    createdAt: Instant,
    updatedAt: Instant,
    userId: RefTo[User],
    hashedPassword: Option[String],
    externalIdentities: List[ExternalIdentity]
) extends Entity[UserCredential] derives MarcelCodec, MarcelEntity:
  def user(using db: TypedDb[Any]): Option[User] = userId.resolve

object UserCredential extends MarcelEntityCompanion[UserCredential]

case class NewUserCredential(
    userId: RefTo[User],
    hashedPassword: Option[String],
    externalIdentities: List[ExternalIdentity] = Nil
) derives MarcelCodec

/** The part of a credential a caller may change: everything but the owner. */
case class CredentialSecrets(
    hashedPassword: Option[String],
    externalIdentities: List[ExternalIdentity]
)

/** Lookups over [[UserCredential]] for the framework's auth routes and system handlers. Read-only
  * except for [[UserCredentials.upsertDraft]], which only a system handler can persist.
  */
object UserCredentials:
  def find(userId: RefTo[User])(using db: TypedDb[?]): Option[UserCredential] =
    db.view[UserCredential].where(_.userId == userId).headOption

  def passwordHashOf(userId: RefTo[User])(using db: TypedDb[?]): Option[String] =
    find(userId).flatMap(_.hashedPassword)

  def externalIdentitiesOf(userId: RefTo[User])(using db: TypedDb[?]): List[ExternalIdentity] =
    find(userId).toList.flatMap(_.externalIdentities)

  /** Resolve a credential by a linked social identity. `(provider, subjectId)` is the STABLE
    * upstream key (an account keeps it even if its email changes), so OAuth login must resolve by
    * it first and only fall back to email for the initial link — otherwise a provider email change
    * would split one upstream account across two local users.
    */
  def findByExternalIdentity(provider: String, subjectId: String)(using
      db: TypedDb[?]
  ): Option[UserCredential] =
    db.view[UserCredential]
      .foundBy(ExternalIdentity.lookup, ExternalIdentity(provider, subjectId))
      .headOption

  def findUserByExternalIdentity(provider: String, subjectId: String)(using
      db: TypedDb[?]
  ): Option[User] =
    findByExternalIdentity(provider, subjectId).flatMap(credential => Users.find(credential.userId))

  /** One draft that applies `change` to the user's credential, creating the row when the user has
    * none yet (a migration-seeded shell being adopted or given a password).
    */
  def upsertDraft(userId: RefTo[User])(change: CredentialSecrets => CredentialSecrets)(using
      db: TypedDb[?]
  ): EventDraft =
    find(userId) match
      case Some(existing) =>
        val changed = change(
          CredentialSecrets(existing.hashedPassword, existing.externalIdentities)
        )
        existing
          .update(
            _.copy(
              hashedPassword = changed.hashedPassword,
              externalIdentities = changed.externalIdentities
            )
          )
          .draft
      case None =>
        val changed = change(CredentialSecrets(None, Nil))
        UserCredential
          .create(NewUserCredential(userId, changed.hashedPassword, changed.externalIdentities))
          .draft
