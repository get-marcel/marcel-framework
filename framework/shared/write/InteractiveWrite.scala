package marcel.write

import scala.concurrent.duration.*

/** How long a person waits for one write: the browser counts it from dispatch and the app server
  * from when its route starts handling the request.
  */
private[marcel] object InteractiveWrite:
  val Deadline: FiniteDuration = 30.seconds
