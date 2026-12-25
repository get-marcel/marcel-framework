//> using target.platform jvm

package app

import marcel.effects.{Clock, FileStorage, SystemClock}

/** The full ports registry, including ports reserved for async handlers.
  *
  * Mirror every [[CommandPorts]] field here so async handlers retain the command-safe ports, then
  * add async-only ports. The framework does not verify that this registry is a superset; the
  * duplication is the compile-time boundary that keeps async-only ports out of commands.
  */
case class Ports(
    fileStorage: FileStorage = FileStorage.fromEnv(),
    clock: Clock = SystemClock
)
