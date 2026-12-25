package marcel.simulator

import scala.language.dynamics
import scala.quoted.*

final class PortsView[CommandPorts, Ports, FrameworkPorts, Fakes <: Tuple] private[simulator] (
    val portRegistries: ScenarioPortRegistries
) extends scala.Dynamic:

  transparent inline def selectDynamic(name: String): Any =
    ${ PortsViewMacro.selectImpl[CommandPorts, Ports, FrameworkPorts, Fakes]('this, 'name) }
