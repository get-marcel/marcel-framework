//> using target.platform jvm

package app

import marcel.effects.{Clock, FileStorage, SystemClock}

/** The command-safe view of this app's ports registry.
  *
  * Keep async-only ports such as `EmailSender` in [[Ports]] so commands must emit a tracked effect
  * instead of performing decoupled work inline. Method capabilities remain a second gate: command
  * handlers hold only `ReadEffect`, even for ports registered here.
  *
  * Registry fields must be effect ports; configuration belongs in port constructors. `fileStorage`
  * only reads stored files and builds their URLs: a handler stores an app user's upload with
  * `StoredFileRef.upload`.
  */
case class CommandPorts(
    fileStorage: FileStorage = FileStorage.fromEnv(),
    clock: Clock = SystemClock
)
