package marcel.cli.scaffold

import io.circe.{Json, JsonObject}
import io.circe.parser.parse
import io.circe.syntax.*
import marcel.cli.commands.{AppScaffoldCommand, AppVerifyCommand}
import marcel.cli.compile.*
import marcel.cli.report.*
import marcel.cli.workspace.*
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardCopyOption}
import scala.concurrent.duration.*

/** An app built before the access policy: contract content, no policy, overridden AppMain. */
final class AppAccessUpgradeSpec extends FunSuite:
  override val munitTimeout: Duration = 10.minutes

  private val repository = Path.of(".").toAbsolutePath.normalize
  private val legacyOverride = "  override val allowPublicRegistration: Boolean = true\n"
  private val policy = Json.obj(
    "entry" -> Json.obj(
      "kind" -> "open-sign-up".asJson,
      "initialRoles" -> Json.arr()
    ),
    "authorities" -> Json.arr(),
    "builderRoles" -> Json.arr("admin".asJson)
  )

  private def legacyWorkspace(): WorkspaceLayout =
    val root = Files.createTempDirectory("marcel-access-upgrade")
    ScaffoldFixtures.copyTree(repository.resolve("framework/.skeleton"), root)
    FrameworkJars.renderDevProject(root)
    Files.delete(root.resolve("shared/ContractAccess.scala"))
    val appMain = root.resolve("jvm/AppMain.scala")
    val source = Files.readString(appMain, StandardCharsets.UTF_8)
    val anchor = "  val name: String = \"demo\"\n"
    assert(source.contains(anchor), source)
    Files.writeString(appMain, source.replace(anchor, anchor + legacyOverride)): Unit
    val workspace = WorkspaceLayout(root)
    Files.createDirectories(workspace.resolve(WorkspaceLayout.StudioDirectory))
    Files.copy(
      repository.resolve("framework/contract/app-contract.schema.json"),
      workspace.resolve(s"${WorkspaceLayout.StudioDirectory}/app-contract.schema.json"),
      StandardCopyOption.REPLACE_EXISTING
    )
    val scoped = Files.readString(
      repository.resolve("marcel-cli/test/fixtures/pending-scaffold/scoped.use-cases.json"),
      StandardCharsets.UTF_8
    )
    Files.writeString(workspace.appContract, scoped): Unit
    editContract(workspace)(_.remove("accessPolicy"))
    workspace

  private def editContract(workspace: WorkspaceLayout)(edit: JsonObject => JsonObject): Unit =
    val contract = parse(Files.readString(workspace.appContract, StandardCharsets.UTF_8))
      .flatMap(_.as[JsonObject])
      .fold(failure => fail(failure.toString), identity)
    Files.writeString(workspace.appContract, Json.fromJsonObject(edit(contract)).spaces2): Unit

  test("a pre-policy contract is upgraded by adding its policy, then scaffolding twice") {
    val workspace = legacyWorkspace()
    val appMain = workspace.resolve("jvm/AppMain.scala")

    val blocked = AppScaffoldCommand.run(workspace)
    assertEquals(blocked.status, ReportStatus.InvalidContract, blocked.issues.toString)
    assertEquals(
      blocked.issues.filter(_.severity == Severity.Error).map(_.code),
      List(ContractCode.AccessPolicyRequired)
    )
    assertEquals(blocked.changes, Nil)
    assert(!Files.exists(workspace.resolve("shared/ContractAccess.scala")))

    editContract(workspace)(_.add("accessPolicy", policy))
    val scaffolded = AppScaffoldCommand.run(workspace)
    assertEquals(scaffolded.status, ReportStatus.CompileError, scaffolded.asJson.spaces2)
    assert(scaffolded.asJson.noSpaces.contains("allowPublicRegistration overrides nothing"))
    val generated = Files.readString(workspace.resolve("shared/ContractAccess.scala"))
    assert(generated.contains("given DeclaredAccess = ContractAccess.declared"), generated)

    val source = Files.readString(appMain, StandardCharsets.UTF_8)
    Files.writeString(appMain, source.replace(legacyOverride, "")): Unit
    val rescaffolded = AppScaffoldCommand.run(workspace)
    assertEquals(rescaffolded.status, ReportStatus.Changed, rescaffolded.asJson.spaces2)
    ScalaCliCompiler.withCompiled(workspace, Platform.Jvm)(_ => ()) match
      case Left(failure) => fail(s"the upgraded app did not compile:\n$failure")
      case Right(()) => ()
    val verified = AppVerifyCommand.run(workspace)
    assertEquals(verified.status, ReportStatus.Conflict, verified.asJson.spaces2)
    assert(
      !verified.issues.exists(_.code == ContractCode.AccessPolicyRequired),
      verified.asJson.spaces2
    )
  }
