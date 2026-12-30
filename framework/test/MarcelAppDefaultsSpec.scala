package marcel.test

import io.circe.{Encoder, Json}
import marcel.boot.*
import marcel.core.AppCodeFailure
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.appaccess.{
  AccessPolicy,
  AdmissionRoles,
  ApprovalAuthority,
  DeclaredAccess,
  EntryPolicy
}
import marcel.effects.LocalFileStorage
import munit.FunSuite

import java.nio.file.{Path, Paths}
import scala.concurrent.duration.*

/** The three `MarcelApp` members every generated app INHERITS without writing a line:
  * `declaredSecrets`, `fileStorageRoot` and `presenceTimeout`.
  *
  * `opts` also derives registration and the first-admin claim from the app's declared access.
  *
  * They are one-liners, but they are the defaults of the app-facing trait: their values decide
  * whether a fresh app declares secrets it does not have, exposes a local file store it never asked
  * for, and how fast the framework reaps a silent WS client. Each is asserted twice — on the trait
  * member itself and on the `opts` the runtime actually consumes — because `opts` is where an
  * override can be dropped or a default silently rewritten (the presence timeout is clamped there).
  */
class MarcelAppDefaultsSpec extends FunSuite:

  test("declaredSecrets defaults to none and an override reaches the runtime options"):
    assertEquals(BaselineApp.declaredSecrets, Nil)
    assertEquals(BaselineApp.opts.declaredSecrets, Nil)
    assertEquals(CustomizedApp.declaredSecrets, List(MarcelAppDefaultsSpec.stripeSecret))
    assertEquals(CustomizedApp.opts.declaredSecrets, List(MarcelAppDefaultsSpec.stripeSecret))

  test("fileStorageRoot defaults to none, so a standalone app gets no file backend"):
    assertEquals(BaselineApp.fileStorageRoot, None)
    assertEquals(BaselineApp.opts.fileStorage, None)

  test("a declared fileStorageRoot becomes a local-disk backend in the runtime options"):
    assertEquals(CustomizedApp.fileStorageRoot, Some(MarcelAppDefaultsSpec.storageRoot))
    CustomizedApp.opts.fileStorage match
      case Some(_: LocalFileStorage) => ()
      case other => fail(s"expected a LocalFileStorage backend, got $other")

  test("presenceTimeout defaults to 30 seconds and passes through unclamped"):
    assertEquals(BaselineApp.presenceTimeout, 30.seconds)
    assertEquals(BaselineApp.opts.presenceTimeout, 30.seconds)

  test("an in-range presenceTimeout override wins over the default"):
    assertEquals(CustomizedApp.presenceTimeout, 2.minutes)
    assertEquals(CustomizedApp.opts.presenceTimeout, 2.minutes)

  test("opts clamps an out-of-range presenceTimeout to the documented [15s, 5min] bounds"):
    // The trait member keeps what the app wrote — the clamp lives in `opts`, so an app asking for
    // 5s does not get ordinary jitter reaped as an abrupt disconnect.
    assertEquals(ImpatientApp.presenceTimeout, 5.seconds)
    assertEquals(ImpatientApp.opts.presenceTimeout, 15.seconds)
    assertEquals(PatientApp.presenceTimeout, 10.minutes)
    assertEquals(PatientApp.opts.presenceTimeout, 5.minutes)

  test("only open sign-up opens registration, and the declared access reaches the runtime"):
    assertEquals(OpenSignUpApp.opts.access, MarcelAppDefaultsSpec.openSignUp)
    assertEquals(OpenSignUpApp.opts.authConfig.allowPublicRegistration, true)
    assertEquals(ApprovalApp.opts.authConfig.allowPublicRegistration, false)
    assertEquals(BaselineApp.opts.authConfig.allowPublicRegistration, false)

  test("the first-admin claim grants the builder roles plus marcel:admin"):
    val organizer = MarcelAppDefaultsSpec.DefaultsScope.Organizer.permission
    assertEquals(
      OpenSignUpApp.opts.firstAdminScopes,
      Some(PermissionScopes(Set(organizer, PermissionScope.MarcelAdmin)))
    )
    assertEquals(
      BaselineApp.opts.firstAdminScopes,
      Some(PermissionScopes(Set(PermissionScope.MarcelAdmin)))
    )

  test("endless recursion in an AuthContext encoder is an app code failure"):
    val _ = intercept[AppCodeFailure](RecursiveContextApp.opts.authContextEncoder(()))
    assertEquals(BaselineApp.opts.authContextEncoder(()), Json.obj())

object MarcelAppDefaultsSpec:
  val stripeSecret: Secret = Secret("STRIPE_API_KEY", "Stripe API key")
  val storageRoot: Path = Paths.get("target", "marcel-app-defaults", "files")

  enum DefaultsScope extends MarcelScope:
    case Organizer

  val openSignUp: DeclaredAccess = DeclaredAccess(
    AccessPolicy(EntryPolicy.OpenSignUp(AdmissionRoles.none), ApprovalAuthority.Undeclared, Nil),
    builderRoles = Set(DefaultsScope.Organizer.permission)
  )

  val approvalRequired: DeclaredAccess = DeclaredAccess.inviteOnly.copy(policy =
    DeclaredAccess.inviteOnly.policy.copy(entry = EntryPolicy.ApprovalRequired(AdmissionRoles.none))
  )

/** An empty app schema: the shape a freshly scaffolded app ships with. */
case class DefaultsSchema()

object DefaultsReadPolicy extends ReadPolicy[DefaultsSchema]:
  type AuthContext = Unit
  def buildAuthContext(@annotation.unused actor: Option[User])(using
      db: TypedDb[DefaultsSchema]
  ): Unit = ()
  def rules: ReadRules[DefaultsSchema, Unit] = ReadRules.exhaustive[DefaultsSchema, Unit]()

/** The smallest app a generated skeleton can be: everything below is REQUIRED by the trait, so
  * whatever the subclasses below do not override is exactly the framework's default surface.
  */
abstract class DefaultsApp(using DeclaredAccess)(using Encoder[Unit])
    extends MarcelApp[DefaultsSchema, Unit, Unit, Unit, EmptyTuple]:
  val name: String = "defaults"
  val dbPath: Path = Paths.get("target", "marcel-app-defaults", "app.db")
  val commandPorts: Unit = ()
  val ports: Unit = ()
  val handlers: EmptyTuple = EmptyTuple
  override val readPolicy: ReadPolicy.Aux[DefaultsSchema, Unit] = DefaultsReadPolicy
  override val writePolicy: WriteRules[DefaultsSchema, Unit] =
    WriteRules.exhaustive[DefaultsSchema, Unit]()
  override val invariants: InvariantSet = Invariants.exhaustive[DefaultsSchema]()

object BaselineApp extends DefaultsApp(using DeclaredAccess.inviteOnly)

object OpenSignUpApp extends DefaultsApp(using MarcelAppDefaultsSpec.openSignUp)

object ApprovalApp extends DefaultsApp(using MarcelAppDefaultsSpec.approvalRequired)

object CustomizedApp extends DefaultsApp(using DeclaredAccess.inviteOnly):
  override def declaredSecrets: List[Secret] = List(MarcelAppDefaultsSpec.stripeSecret)
  override def fileStorageRoot: Option[Path] = Some(MarcelAppDefaultsSpec.storageRoot)
  override def presenceTimeout: FiniteDuration = 2.minutes

object RecursiveContextApp
    extends DefaultsApp(using DeclaredAccess.inviteOnly)(using
      Encoder.instance(_ => Json.fromInt(EndlessRecursion.depth(0)))
    )

object ImpatientApp extends DefaultsApp(using DeclaredAccess.inviteOnly):
  override def presenceTimeout: FiniteDuration = 5.seconds

object PatientApp extends DefaultsApp(using DeclaredAccess.inviteOnly):
  override def presenceTimeout: FiniteDuration = 10.minutes
