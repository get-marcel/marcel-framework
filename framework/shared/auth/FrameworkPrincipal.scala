package marcel.auth

import marcel.core.*
import marcel.entity.*

/** Framework-owned audit principals that are authenticated without an app `User` row. */
private[marcel] object FrameworkPrincipal:
  // Event logs persist this value.
  val SupervisorAdmin: RefTo[User] = RefTo[User]("studio")
