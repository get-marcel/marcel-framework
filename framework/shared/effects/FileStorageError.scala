package marcel.effects

import marcel.codec.MarcelCodec

enum FileStorageError derives MarcelCodec:

  case NotFound

  /** The storage backend refused the call; `code` is its error code and `message` its explanation.
    */
  case Other(code: String, message: String)
