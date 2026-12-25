package marcel.page

import marcel.i18n.{FrameworkCopy, Message}

private[marcel] enum CommandRecoveryPhase:
  case WaitingForConnection, Verifying, Retryable, Retrying

  def canRetry: Boolean = this == Retryable

  def message: Message = this match
    case WaitingForConnection => Message(FrameworkCopy.commandWaitingConnection)
    case Verifying => Message(FrameworkCopy.commandVerifying)
    case Retryable => Message(FrameworkCopy.commandRetryOriginal)
    case Retrying => Message(FrameworkCopy.commandRetrying)
