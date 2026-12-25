package marcel.appaccess

import marcel.codec.MarcelCodec

/** A signed-in person's own admission, for the waiting screen to poll. */
final case class MembershipStatusResponse(
    standing: AccessStanding,
    canRequestAccess: Boolean
) derives MarcelCodec
