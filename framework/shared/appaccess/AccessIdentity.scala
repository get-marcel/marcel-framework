package marcel.appaccess

import marcel.core.RefTo
import marcel.entity.{MarcelEntity, User, Users}
import marcel.forms.{MarcelValidator, ValidationCode, ValidationError}
import marcel.policy.RowKey
import marcel.read.TypedDb
import marcel.i18n.{FrameworkCopy, Message}

private[marcel] object AccessIdentity:
  private val RowsPerPage = 500

  /** An error when a `changed` row leaves an email with both an account and a membership that is
    * not linked to it. The other rows of `db` must already be valid.
    */
  def registeredEmailErrors(db: TypedDb[Any], changed: List[RowKey]): List[ValidationError] =
    given TypedDb[Any] = db
    val isUserInvited = changedRefs[User](changed)
      .flatMap(Users.find(_))
      .exists(user => db.view[AppMembership].where(_.email.contains(user.email)).nonEmpty)
    val isInvitedRegistered = changedRefs[AppMembership](changed)
      .flatMap(db.view[AppMembership].find(_))
      .flatMap(_.email)
      .exists(Users.findByEmail(_).isDefined)
    Option
      .when(isUserInvited || isInvitedRegistered)(
        ValidationError
          .Form(ValidationCode.InvalidForm, Message(FrameworkCopy.membershipIdentityInvalid))
      )
      .toList

  private def changedRefs[A: MarcelEntity](changed: List[RowKey]): List[RefTo[A]] =
    val entity = MarcelEntity.of[A].name
    changed.collect { case RowKey(`entity`, ref) => RefTo[A](ref.value) }.distinct

  def reassignmentErrors(
      previous: Option[RefTo[User]],
      current: Option[RefTo[User]]
  ): List[ValidationError] =
    Option
      .when(previous.isDefined && previous != current)(
        ValidationError
          .Form(ValidationCode.InvalidForm, Message(FrameworkCopy.membershipIdentityImmutable))
      )
      .toList

  def batchReassignmentErrors(
      previous: TypedDb[Any],
      current: TypedDb[Any],
      changed: List[RowKey]
  ): List[ValidationError] =
    survivorErrors[AppMembership](previous, current, changed)(_.userId) ++
      survivorErrors[AccessApplication](previous, current, changed)(_.userId)

  private def survivorErrors[A: MarcelEntity](
      previous: TypedDb[Any],
      current: TypedDb[Any],
      changed: List[RowKey]
  )(userIdOf: A => Option[RefTo[User]]): List[ValidationError] =
    for
      ref <- changedRefs[A](changed)
      before <- previous.view[A].find(ref).toList
      after <- current.view[A].find(ref).toList
      error <- reassignmentErrors(userIdOf(before), userIdOf(after))
    yield error

  // In pages, so that boot never holds the ids of all users.
  private def invalidRows[A: {MarcelEntity, MarcelValidator}](
      userIdOf: A => Option[RefTo[User]]
  )(hasOtherError: A => Boolean)(using db: TypedDb[Any]): List[A] =
    db.view[A]
      .iterator
      .grouped(RowsPerPage)
      .flatMap { page =>
        val missingUsers = db.view[User].absent(page.flatMap(userIdOf).toSet)
        page.filter(row =>
          summon[MarcelValidator[A]].validate(row).nonEmpty ||
            userIdOf(row).exists(missingUsers) || hasOtherError(row)
        )
      }
      .toList

  def validateState(db: TypedDb[Any]): Either[String, Unit] =
    given TypedDb[Any] = db
    val memberships = invalidRows[AppMembership](_.userId)(
      _.email.exists(Users.findByEmail(_).isDefined)
    )
    val applications = invalidRows[AccessApplication](_.userId)(_ => false)
    val invalid =
      memberships.map(row => s"${MarcelEntity.of[AppMembership].name.value}/${row.id.value}") ++
        applications.map(row => s"${MarcelEntity.of[AccessApplication].name.value}/${row.id.value}")
    Either.cond(
      invalid.isEmpty,
      (),
      s"App access identity conversion required before upgrading this app: ${invalid.sorted.mkString(", ")}. Link existing records to their User IDs explicitly."
    )
