package marcel.auth

import marcel.core.*
import marcel.entity.*

/** Framework-owned audit principals that are authenticated without an app `User` row. */
private[marcel] object FrameworkPrincipal:
  /** Stable principal for the supervisor's admin actions. The event log persists its value. */
  val SupervisorAdmin: RefTo[User] = RefTo[User]("studio")
