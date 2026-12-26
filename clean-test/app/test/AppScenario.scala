//> using target.platform jvm

package app

import marcel.simulator.Scenario

/** One type parameter instead of five, for every reusable scenario fragment and helper in this app.
  * `AppPorts.fakes.Fakes` names the `(port, fake)` record the fakes value declared — which is the
  * whole reason it is left unannotated over in `test/AppPorts.scala`.
  *
  * A scenario that replaced a fake with `.withPort[P](other)` is no longer an `AppScenario`: pipe
  * the alias-typed fragments first and override the port after.
  */
type AppScenario[Values] = Scenario[Schema, CommandPorts, Ports, AppPorts.fakes.Fakes, Values]
