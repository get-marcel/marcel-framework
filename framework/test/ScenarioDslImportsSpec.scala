// Deliberately NOT `package marcel.simulator`: an app's own test lives in its own package and
// reaches both APIs through wildcard imports, which never shadow each other.
package marcel.apptests

import marcel.core.*
import marcel.rules.*
import marcel.simulator.*

import scala.concurrent.duration.DurationInt

class ScenarioDslImportsSpec extends munit.FunSuite:

  test("the framework's own names still resolve unqualified next to the simulator's"):
    assertEquals(EntityName("lead").value, "lead")
    assertEquals(CommandName("CreateLeadCommand").value, "CreateLeadCommand")
    assertEquals(Step.before(30.minutes)((_: Unit) => Nil).offsetMs, -1800000L)

  test("the simulator's own step type is reachable under its distinct name"):
    assertEquals(StepDescription.of(ScenarioStep.Advance(1.second)), ".advance(1 second)")
