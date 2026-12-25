package marcel.write

import io.circe.Codec
import io.circe.derivation.{Configuration, ConfiguredEnumCodec}

/** Wire code for an interactive write whose answer deadline expired. */
private[marcel] enum WriteOutcomeCode:
  case OutcomeUnknown

private[marcel] object WriteOutcomeCode:
  private given Configuration = Configuration.default.withScreamingSnakeCaseConstructorNames
  given Codec[WriteOutcomeCode] = ConfiguredEnumCodec.derived
