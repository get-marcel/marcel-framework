//> using target.platform jvm

package app

import marcel.effects.PortFakes

/** What stands in for this app's ports while a scenario runs — TEST scope, because a fake has no
  * business in the app's composition root.
  *
  * Add one `.withPort[MyPort](new FakeMyPort)` in the SAME edit that adds a port to `Ports` or
  * `CommandPorts`: a port with no fake refuses the run at boot rather than letting a real send go
  * out. The framework's own ports (`Clock`, `Random`, `EmailSender`, `FileStorage`) already have
  * shipped fakes, and `Clock` is the one port a test may not replace — the scenario drives time
  * through the very clock the app reads.
  *
  * NEVER annotate this value: the inferred type is what carries WHICH fake stands in for WHICH
  * port, and that is what makes `world.ports.emailSender.sent` typecheck inside an `.expect`.
  */
object AppPorts:

  val fakes = PortFakes.forApp(AppMain.ports)
