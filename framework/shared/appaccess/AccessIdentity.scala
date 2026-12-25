package marcel.appaccess

import marcel.core.RefTo
import marcel.entity.{MarcelEntity, User, Users}
import marcel.forms.{MarcelValidator, ValidationCode, ValidationError}
import marcel.read.TypedDb
import marcel.i18n.{FrameworkCopy, Message}

private[marcel] object AccessIdentity:
  def registeredEmailErrors(db: TypedDb[Any]): List[ValidationError] =
    val registeredEmails = db.view[User].all.map(_.email).toSet
    Option
      .when(db.view[AppMembership].all.exists(_.email.exists(registeredEmails.contains)))(
        ValidationError
          .Form(ValidationCode.InvalidForm, Message(FrameworkCopy.membershipIdentityInvalid))
      )
      .toList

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
      current: TypedDb[Any]
  ): List[ValidationError] =
    val membershipErrors = previous.view[AppMembership].all.flatMap { membership =>
      current.view[AppMembership].find(membership.id).toList.flatMap { surviving =>
        reassignmentErrors(membership.userId, surviving.userId)
      }
    }
    val applicationErrors = previous.view[AccessApplication].all.flatMap { application =>
      current.view[AccessApplication].find(application.id).toList.flatMap { surviving =>
        reassignmentErrors(application.userId, surviving.userId)
      }
    }
    membershipErrors ++ applicationErrors

  def validateState(db: TypedDb[Any]): Either[String, Unit] =
    given TypedDb[Any] = db
    val registeredEmails = db.view[User].all.map(_.email).toSet
    val memberships = db
      .view[AppMembership]
      .all
      .filter(row =>
        summon[MarcelValidator[AppMembership]].validate(row).nonEmpty ||
          row.userId.exists(Users.find(_).isEmpty) ||
          row.email.exists(registeredEmails.contains)
      )
    val applications = db
      .view[AccessApplication]
      .all
      .filter(row =>
        summon[MarcelValidator[AccessApplication]].validate(row).nonEmpty ||
          row.userId.exists(Users.find(_).isEmpty)
      )
    val invalid =
      memberships.map(row => s"${MarcelEntity.of[AppMembership].name.value}/${row.id.value}") ++
        applications.map(row => s"${MarcelEntity.of[AccessApplication].name.value}/${row.id.value}")
    Either.cond(
      invalid.isEmpty,
      (),
      s"App access identity conversion required before upgrading this app: ${invalid.sorted.mkString(", ")}. Link existing records to their User IDs explicitly."
    )
