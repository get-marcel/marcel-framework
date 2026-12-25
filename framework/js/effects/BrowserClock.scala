package marcel.effects

import java.time.Instant
import scala.scalajs.js

object BrowserClock extends Clock:
  def now_!()(using ReadEffect): Instant = Instant.ofEpochMilli(js.Date.now().toLong)
