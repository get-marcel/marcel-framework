package marcel.appaccess

import marcel.core.RefTo
import marcel.entity.{MarcelEntity, User, Users}
import marcel.read.{EntityRows, TypedDb, rowsOf}

/** Applies `AccessStanding.canAct`, the one rule for who may act, to a User. */
object AdmittedUsers:
  private val memory = AdmittedUserMemory(maxUsers = 1_000)

  def isAdmitted(userId: RefTo[User])(using TypedDb[?]): Boolean =
    AppMembership.of(userId).exists(membership => AccessStanding.of(membership.status).canAct)

  /** `None` for a missing User and for any person who cannot act. */
  def find(ref: RefTo[User])(using db: TypedDb[?]): Option[User] =
    memory.getOrRead(
      ref,
      EntityRows.readingRowAt(db.rawDb.rowsOf(MarcelEntity.of[User]), ref.toRef),
      EntityRows.readingEveryRow(db.rawDb.rowsOf(MarcelEntity.of[AppMembership]))
    )(Users.find(ref).filter(user => isAdmitted(user.id)))
