package marcel.auth

import marcel.core.*
import marcel.entity.*

/** Framework-owned audit principals that are authenticated without an app `User` row. */
private[marcel] object FrameworkPrincipal:
  /** Stable principal for supervisor-mediated Studio admin actions. */
  val StudioAdmin: RefTo[User] = RefTo[User]("studio")
