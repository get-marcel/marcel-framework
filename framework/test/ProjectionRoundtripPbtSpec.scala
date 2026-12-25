package marcel.test

import io.circe.parser.decode
import io.circe.syntax.*
import marcel.core.*
import marcel.write.*
import marcel.codec.Codecs.given
import munit.ScalaCheckSuite
import org.scalacheck.Prop
import org.scalacheck.Prop.forAll

/** Phase 3 / replay determinism property: the projected state survives a wire round-trip.
  *
  * The interesting invariant is not `projectAll(E) == E.foldLeft(applyEvent)` — that's tautological
  * by definition of `projectAll`. The interesting one is:
  *
  * `projectAll(events) == projectAll(events.map(encode).map(decode))`
  *
  * If a codec drops a field or normalizes data inconsistently, the projected state diverges from
  * what the original emitter produced. This property catches that class of regression with the full
  * Event ADT under random inputs, complementing the byte-level guarantees in CodecsSpec.
  *
  * Bound: 100 successful tests on PR (default), bumpable for nightly via `minSuccessfulTests`.
  */
class ProjectionRoundtripPbtSpec extends ScalaCheckSuite:

  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(100)

  // No EntityDefs — migration chain doesn't fire, projection sees raw event versions. Adequate
  // for round-trip equality; migration-driven projection is its own property worth adding later.
  private val noDefs: Map[EntityName, EntityDef[?]] = Map.empty

  property("projectAll == projectAll(map encode . decode) — codec round-trip preserves state") {
    forAll(Generators.eventStreamGen) { events =>
      val direct = Projection.projectAll(events, noDefs)
      val rehydrated = events.map { ev =>
        decode[Event](ev.asJson.noSpaces) match
          case Right(round) => round
          case Left(err) =>
            throw new AssertionError(
              s"event failed to round-trip: $ev — error=${err.getMessage}"
            )
      }
      val viaWire = Projection.projectAll(rehydrated, noDefs)
      Prop(direct == viaWire) :|
        s"projection diverges after wire round-trip\n  direct=$direct\n  viaWire=$viaWire"
    }
  }

  property("projectAll is order-deterministic and pure — same events, same state, twice") {
    forAll(Generators.eventStreamGen) { events =>
      val first = Projection.projectAll(events, noDefs)
      val second = Projection.projectAll(events, noDefs)
      Prop(first == second) :|
        s"projection produced different result on second invocation:\n  first=$first\n  second=$second"
    }
  }
