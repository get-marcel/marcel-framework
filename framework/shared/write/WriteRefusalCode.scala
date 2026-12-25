package marcel.write

import io.circe.Codec
import io.circe.derivation.{Configuration, ConfiguredEnumCodec}

/** Why an app server answered a durable write with 503 before applying it. The write never reached
  * the log, so sending it again is safe. Its JSON form is the case name in screaming snake case,
  * such as `"AWAITING_PROMOTION"`.
  */
private[marcel] enum WriteRefusalCode:
  case Reloading, Stopping, AwaitingPromotion

private[marcel] object WriteRefusalCode:
  private given Configuration = Configuration.default.withScreamingSnakeCaseConstructorNames
  given Codec[WriteRefusalCode] = ConfiguredEnumCodec.derived
