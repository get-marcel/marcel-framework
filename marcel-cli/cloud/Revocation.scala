package marcel.cli.cloud

/** What Marcel Cloud answered when asked to end a sign-in. */
enum Revocation:
  case Confirmed

  /** The sign-in may still work at `address`. */
  case Unconfirmed(address: CloudAddress)

object Revocation:
  private val FindAndRevoke =
    "find the older sign-in with marcel token list and run marcel token revoke ID."

  /** Advice for a person whose machine holds no sign-in to `address`, but left one valid there. */
  def byHand(address: CloudAddress): String =
    s"To end it, set MARCEL_CLOUD_URL to ${address.value}, run marcel login, $FindAndRevoke"

  /** Advice for a person whose machine holds a newer sign-in to the same address. */
  val byHandHere: String = s"To end it, $FindAndRevoke"
