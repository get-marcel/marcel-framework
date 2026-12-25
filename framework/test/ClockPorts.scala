package marcel.test

import marcel.effects.{Clock, SystemClock}

final case class ClockPorts(clock: Clock = SystemClock)
