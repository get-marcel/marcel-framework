package marcel.effects

import marcel.codec.MarcelCodec

enum EmailError derives MarcelCodec:

  /** A setting failed a local check before any provider call: `setting` names the secret or
    * platform setting that is unset or unreadable, and `problem` says what is wrong with it.
    */
  case NotConfigured(setting: String, problem: String)

  case QuotaExceeded

  /** The provider refused the message; `code` is its error name and `message` its explanation. */
  case Other(code: String, message: String)

enum FrameworkEmailError derives MarcelCodec:

  /** The link the email carries expired before it could be sent. */
  case LinkExpired

  /** Password reset is off for this app, so its link cannot be built. */
  case PasswordResetUnavailable

  case Email(error: EmailError)
