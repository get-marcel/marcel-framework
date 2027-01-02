package marcel.appaccess

import marcel.core.{EntityInstance, Ref, RefTo}
import marcel.entity.User

/** Remembers who may act in one version of the User and membership rows, for at most `maxUsers`
  * people. Every write makes a new version of the rows it changes, so the first question about
  * other rows forgets everyone.
  */
private[marcel] final class AdmittedUserMemory(maxUsers: Int):
  import AdmittedUserMemory.AnswersForVersion

  // Mutable to outlive a request. A race only loses an answer, then read again.
  @volatile private var latestAnswers = AnswersForVersion(Map.empty, Map.empty, Map.empty)

  /** The answer for `userId`, from `read` only when none is remembered. `read` must depend on
    * nothing but `users` and `memberships`: no clock and no other entity, since its answer stands
    * until one of the two changes.
    */
  def getOrRead(
      userId: RefTo[User],
      users: Map[Ref, EntityInstance],
      memberships: Map[Ref, EntityInstance]
  )(read: => Option[User]): Option[User] =
    val snapshot = latestAnswers
    val answers =
      if (snapshot.users eq users) && (snapshot.memberships eq memberships) then snapshot.answers
      else Map.empty
    answers.getOrElse(
      userId, {
        val answer = read
        if answers.sizeIs < maxUsers then
          latestAnswers = AnswersForVersion(users, memberships, answers.updated(userId, answer))
        answer
      }
    )

private[marcel] object AdmittedUserMemory:
  private final class AnswersForVersion(
      val users: Map[Ref, EntityInstance],
      val memberships: Map[Ref, EntityInstance],
      val answers: Map[RefTo[User], Option[User]]
  )
