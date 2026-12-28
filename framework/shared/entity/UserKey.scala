package marcel.entity

import marcel.policy.PermissionScope
import marcel.read.{RowLookup, decodeInstance}

/** What the framework finds users by. */
private[marcel] enum UserKey:
  case HoldingAnyScope
  case Holding(scope: PermissionScope)

private[marcel] object UserKey:
  val lookup: RowLookup[UserKey] =
    val user = MarcelEntity.of[User]
    RowLookup(user.name, row => decodeInstance(row)(using user.decoder).toOption.map(keysOf)) {
      case HoldingAnyScope => Nil
      case Holding(scope) => List(scope.value)
    }

  private def keysOf(user: User): Set[UserKey] =
    val held = user.scopes.values.map[UserKey](Holding(_))
    if held.isEmpty then held else held + HoldingAnyScope
