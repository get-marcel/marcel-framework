package marcel.appaccess

import marcel.core.RefTo
import marcel.entity.{MarcelEntity, User, Users}
import marcel.read.TypedDb

/** Applies `AccessStanding.canAct`, the one rule for who may act, to a User. */
object AdmittedUsers:
  def isAdmitted(userId: RefTo[User])(using TypedDb[?]): Boolean =
    AppMembership.of(userId).exists(membership => AccessStanding.of(membership.status).canAct)

  /** `None` for a missing User and for any person who cannot act. */
  def find(ref: RefTo[User])(using db: TypedDb[?]): Option[User] =
    if !marcel.core.Exp.on(marcel.core.Exp.Session) then read(ref)
    else
      // The tables are immutable, so the same ones always give the same answer.
      val users = db.rawDb.getOrElse(userTable, null)
      val memberships = db.rawDb.getOrElse(membershipTable, null)
      val held = latest
      if (held.users eq users) && (held.memberships eq memberships) then
        held.found.get(ref) match
          case Some(answer) => answer
          case None =>
            val answer = read(ref)
            if held.found.size < 1000 then
              latest = Held(users, memberships, held.found.updated(ref, answer))
            answer
      else
        val answer = read(ref)
        latest = Held(users, memberships, Map(ref -> answer))
        answer

  private def read(ref: RefTo[User])(using TypedDb[?]): Option[User] =
    Users.find(ref).filter(user => isAdmitted(user.id))

  private final class Held(
      val users: AnyRef | Null,
      val memberships: AnyRef | Null,
      val found: Map[RefTo[User], Option[User]]
  )
  @volatile private var latest = Held(Nil, Nil, Map.empty)
  private lazy val userTable = MarcelEntity.of[User].name
  private lazy val membershipTable = MarcelEntity.of[AppMembership].name
