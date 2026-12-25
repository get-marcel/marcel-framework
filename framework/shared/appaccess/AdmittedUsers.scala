package marcel.appaccess

import marcel.core.RefTo
import marcel.entity.{User, Users}
import marcel.read.TypedDb

/** Applies `AccessStanding.canAct`, the one rule for who may act, to a User. */
object AdmittedUsers:
  def isAdmitted(userId: RefTo[User])(using TypedDb[?]): Boolean =
    AppMembership.of(userId).exists(membership => AccessStanding.of(membership.status).canAct)

  /** `None` for a missing User and for any person who cannot act. */
  def find(ref: RefTo[User])(using TypedDb[?]): Option[User] =
    Users.find(ref).filter(user => isAdmitted(user.id))
