package marcel.entity

import marcel.policy.PermissionScope
import marcel.read.RowLookup

private[marcel] enum UserKey:
  case HoldingAnyScope
  case Holding(scope: PermissionScope)

private[marcel] object UserKey:
  val lookup: RowLookup[UserKey] =
    RowLookup[User, UserKey](keysOf) {
      case HoldingAnyScope => Nil
      case Holding(scope) => List(scope.value)
    }

  private def keysOf(user: User): Set[UserKey] =
    val held = user.scopes.values.map[UserKey](Holding(_))
    if held.isEmpty then held else held + HoldingAnyScope
