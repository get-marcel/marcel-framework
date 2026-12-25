package marcel.appaccess

import marcel.codec.MarcelCodec
import marcel.core.RefTo
import marcel.effects.{EffectDeliveryMode, EffectRequested, EffectRequestedMeta}
import marcel.values.Email
import marcel.effects.FrameworkEmailError

import java.time.Instant

/** Durable intent to email one invitation link; delivery derives its token. */
final case class MarcelInvitationEmailRequested(
    to: Email,
    membership: RefTo[AppMembership],
    linkCounter: LinkCounter,
    issuedAt: Instant
) extends EffectRequested[FrameworkEmailError] derives MarcelCodec

object MarcelInvitationEmailRequested:
  given EffectRequestedMeta[MarcelInvitationEmailRequested] =
    EffectRequested.captured[MarcelInvitationEmailRequested](EffectDeliveryMode.ProviderIdempotent)
