package marcel.cli.cloud

import io.circe.Decoder

/** A bearer secret; it prints as itself only through `value`. */
final case class CloudToken private (value: String):
  override def toString: String = "CloudToken(hidden)"

object CloudToken:
  private val VisibleAscii = '!' to '~'

  /** Accepts only what an `Authorization` header can carry: visible ASCII, on one line. */
  def parse(text: String): Option[CloudToken] =
    Option.when(text.nonEmpty && text.forall(VisibleAscii.contains))(CloudToken(text))

  given Decoder[CloudToken] = Decoder[String].emap(parse(_).toRight("not a token"))

enum TokenSource:
  case Environment, SignIn

/** A token with its origin, which decides how a person replaces it. */
final case class BearerToken(token: CloudToken, source: TokenSource)
