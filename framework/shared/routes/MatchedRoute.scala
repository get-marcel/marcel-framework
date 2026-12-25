package marcel.routes

import marcel.core.RawDb

private[marcel] final case class MatchedRoute[+Page](
    requiresLogin: Boolean,
    resolve: RawDb => Either[String, Page]
)
