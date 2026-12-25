package marcel.effects

import cats.data.NonEmptyList

import scala.reflect.ClassTag

/** One field of an app's ports registry that reaches a destination outside the event log.
  *
  * A **port** is what the `external-effect` skill already describes: a narrow trait per external
  * destination, a Live adapter behind it, and a fake that substitutes only the IO leaf. This type
  * is that concept made addressable at run time — `fieldIndex` locates the field inside the
  * registry case class, `portTypeName` is the JVM name of its DECLARED type (the trait), which is
  * the key a fake is installed under.
  */
final case class RegisteredPort(fieldName: String, portTypeName: String, fieldIndex: Int)

/** The fakes that stand in for an app's ports while a scenario runs, keyed by port type.
  *
  * `Fakes` is a type MEMBER so the record of what stands in for what survives inference without an
  * annotation, which is what types `world.ports.emailSender` as `FakeEmailSender`.
  *
  * Each fake is held as a thunk and rebuilt per execution, so `withPort[P](new FakeP)` is fresh per
  * run while a `val` or an `object` is the same instance in every run.
  */
sealed abstract class PortFakes[Live] private[effects] (
    private val fakeByPortType: Map[String, () => Any]
):

  type Fakes <: Tuple

  /** Binds `fake` to the port trait `P`. `P` is the field's DECLARED type — the trait, never the
    * Live class or the fake's own type; the fake's own type is inferred and recorded in [[Fakes]].
    *
    * Two steps (`withPort[P]` then the argument) because Scala has no partial type application and
    * the fake's precise type has to stay inferred.
    */
  def withPort[P](using portType: ClassTag[P]): PortFakes.Binder[Live, Fakes, P] =
    new PortFakes.Binder(fakeByPortType, portType)

  /** These fakes laid over `beneath`: an entry here wins, so a scenario can replace even a
    * framework-shipped fake — except `Clock`, which `MarcelSimulator` refuses to see bound at all
    * (the movable clock is the run's own instrument; time moves through `.advance`).
    */
  private[marcel] def over(beneath: PortFakes[?]): PortFakes.Aux[Live, Fakes] =
    PortFakes.built[Live, Fakes](beneath.fakeByPortType ++ fakeByPortType)

  /** The port-type keys bound so far — what `MarcelSimulator` inspects to refuse a user-supplied
    * `Clock`.
    */
  private[marcel] def boundPortTypeNames: Set[String] = fakeByPortType.keySet

  /** One instance per port for one execution. Both registries substitute from the same map, so a
    * port that appears in `CommandPorts` and in `Ports` is the same object in both.
    */
  private[marcel] def materialize: Map[String, Any] =
    fakeByPortType.view.mapValues(buildFake => buildFake()).toMap

object PortFakes:

  /** `PortFakes` with its record spelled out — what a signature writes when it has to name the
    * pairs, and what every builder below returns so the member stays precise through inference.
    */
  type Aux[Live, F <: Tuple] = PortFakes[Live] { type Fakes = F }

  /** What the framework ships a fake for, as types. The VALUES are materialized per run by
    * `MarcelSimulator` — `Clock` is the run's own `MovableClock` and `Random` is seeded from the
    * scenario's start instant, neither of which exists when an app declares its fakes.
    */
  type FrameworkFakes = (Clock, MovableClock) *: (Random, SeededRandom) *:
    (EmailSender, FakeEmailSender) *: (FileStorage, InMemoryFileStorage) *: EmptyTuple

  /** Test-scope fakes for the ports typed by `live`, which is never evaluated. */
  def forApp[Live](@annotation.unused live: => Live): Aux[Live, FrameworkFakes] =
    built[Live, FrameworkFakes](Map.empty)

  /** The framework-shipped set for an app that declares no fakes of its own. */
  private[marcel] def frameworkOnly[Live]: Aux[Live, FrameworkFakes] =
    built[Live, FrameworkFakes](Map.empty)

  private def built[Live, F <: Tuple](
      fakeByPortType: Map[String, () => Any]
  ): Aux[Live, F] =
    new PortFakes[Live](fakeByPortType):
      type Fakes = F

  /** Second half of `withPort[P](fake)`. `F <: P` is inferred from the argument, which is the whole
    * point: `F` is what the typed `world.ports` view reports for that field.
    */
  final class Binder[Live, Fakes <: Tuple, P] private[effects] (
      private val fakeByPortType: Map[String, () => Any],
      private val portType: ClassTag[P]
  ):
    def apply[F <: P](fake: => F): PortFakes.Aux[Live, (P, F) *: Fakes] =
      built[Live, (P, F) *: Fakes](
        fakeByPortType.updated(portType.runtimeClass.getName, () => fake)
      )

/** Rebuilds one ports registry with fakes in place of its ports.
  *
  * Derived per concrete registry type at `Scenario.of` — the DSL demands it as evidence there, so a
  * scenario cannot exist without it. The structural port test is the one [[EffectRewire]] and
  * [[EffectOperationGuard]] share: a port is a case field whose declared type is a concrete,
  * non-generic trait exposing public `_!` methods, so nothing new has to be declared for a port to
  * be recognized.
  */
trait PortSubstitution[Ports]:

  /** The registry's ports, in declaration order. */
  def ports: List[RegisteredPort]

  /** The registry with `fakeByFieldIndex` swapped in. Fields absent from the map keep their value.
    */
  def withFakes(ports: Ports, fakeByFieldIndex: Map[Int, Any]): Ports

  /** The port of `registry` declared as `P`, with its field index. */
  def portOf[P](registry: Ports)(using port: ClassTag[P]): Option[(Int, P)] =
    ports
      .find(_.portTypeName == port.runtimeClass.getName)
      .map(registered =>
        registered.fieldIndex -> registry
          .asInstanceOf[Product]
          .productElement(registered.fieldIndex)
          .asInstanceOf[P]
      )

object PortSubstitution:

  def noop[Ports]: PortSubstitution[Ports] = new PortSubstitution[Ports]:
    def ports: List[RegisteredPort] = Nil
    def withFakes(ports: Ports, fakeByFieldIndex: Map[Int, Any]): Ports = ports

  /** SAM-free adapter used by the derivation macro, for the same reason
    * [[EffectRewire.fromFunction]] exists: the generated wrapper stays at the macro's top splice
    * level.
    */
  def fromParts[Ports](
      registeredPorts: List[RegisteredPort],
      rebuild: (Ports, Map[Int, Any]) => Ports
  ): PortSubstitution[Ports] =
    new PortSubstitution[Ports]:
      def ports: List[RegisteredPort] = registeredPorts
      def withFakes(ports: Ports, fakeByFieldIndex: Map[Int, Any]): Ports =
        rebuild(ports, fakeByFieldIndex)

  /** The registry with every port replaced by its fake, or the ports that have none.
    *
    * A port with no fake is a refusal, never a pass-through: passing it through would hand the
    * scenario the Live adapter and let it charge, send, or crash on an unbound secret.
    */
  def substitute[Ports](
      substitution: PortSubstitution[Ports],
      registry: Ports,
      fakesByPortType: Map[String, Any]
  ): Either[NonEmptyList[RegisteredPort], Ports] =
    val (withoutFake, resolved) = substitution.ports.partitionMap(port =>
      fakesByPortType.get(port.portTypeName).map(port.fieldIndex -> _).toRight(port)
    )
    NonEmptyList.fromList(withoutFake) match
      case Some(missing) => Left(missing)
      case None => Right(substitution.withFakes(registry, resolved.toMap))

  inline given derived[Ports]: PortSubstitution[Ports] = ${ PortSubstitutionMacro.impl[Ports] }
