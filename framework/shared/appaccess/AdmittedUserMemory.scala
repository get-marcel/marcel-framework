package marcel.appaccess

import marcel.core.{EntityInstance, Ref, RefTo}
import marcel.entity.User

/** Remembers who may act in one version of the User and membership rows, for at most `maxUsers`
  * people. Every write makes a new version of the rows it changes, so the first question about
  * other rows forgets everyone.
  */
private[marcel] final class AdmittedUserMemory(maxUsers: Int):
  import AdmittedUserMemory.Remembered

  // Mutable to outlive a request. A race only loses an answer, then read again.
  @volatile private var remembered = Remembered(Map.empty, Map.empty, Map.empty)

  def getOrRead(
      userId: RefTo[User],
      users: Map[Ref, EntityInstance],
      memberships: Map[Ref, EntityInstance]
  )(read: => Option[User]): Option[User] =
    val current = remembered
    val answers =
      if (current.users eq users) && (current.memberships eq memberships) then current.answers
      else Map.empty
    answers.getOrElse(
      userId, {
        val answer = read
        if answers.sizeIs < maxUsers then
          remembered = Remembered(users, memberships, answers.updated(userId, answer))
        answer
      }
    )

private[marcel] object AdmittedUserMemory:
  private final class Remembered(
      val users: Map[Ref, EntityInstance],
      val memberships: Map[Ref, EntityInstance],
      val answers: Map[RefTo[User], Option[User]]
  )
