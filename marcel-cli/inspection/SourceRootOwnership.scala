package marcel.cli.inspection

import cats.data.NonEmptyList
import marcel.cli.compile.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import marcel.cli.workspace.*

/** Each fact comes from the one build that compiles its source root. */
object SourceRootOwnership:

  private enum ContractSurface(val noun: String):
    case Entity extends ContractSurface("entity")
    case Enumeration extends ContractSurface("enum")
    case Operation extends ContractSurface("operation")
    case Lifecycle extends ContractSurface("lifecycle")
    case TemporalRule extends ContractSurface("temporal rule")

  private final case class SurfaceDeclaration(
      surface: ContractSurface,
      ref: String,
      source: SourceLocation
  ):
    def identity: (ContractSurface, String) = surface -> ref

  private final case class PlatformOnlyName(
      platform: Platform,
      source: SourceLocation,
      name: String
  )

  private val sharedDirectory = SourceRoot.Shared.directory

  /** jvm reads `shared/` and `jvm/`; Scala.js reads `js/` and route facts. */
  def combine(jvm: AppContractSnapshot, scalaJs: AppContractSnapshot): AppContractSnapshot =
    val scalaJsOwned = scalaJs
      .declaredUnder(SourceRoot.Js)
      .copy(
        navigations = scalaJs.navigations,
        pageWirings = scalaJs.pageWirings,
        builtCommandHandleRefs = scalaJs.builtCommandHandleRefs,
        staticPageRoutes = scalaJs.staticPageRoutes
      )
    // Lookups by name keep the last entry, so shared and jvm/ facts win.
    scalaJsOwned ++ jvm

  /** Every contract surface must be declared once, under `shared/`. */
  def contractSurfacesOutsideShared(snapshot: AppContractSnapshot): List[Diagnostic] =
    surfaceDeclarations(snapshot)
      .filterNot(declaration => SourceRoot.Shared.contains(declaration.source))
      .map { declaration =>
        Diagnostic(
          InspectionCode.ContractSurfaceOutsideShared,
          declaration.source.file,
          s"${declaration.surface.noun} ${declaration.ref} is declared in " +
            s"${declaration.source.file}, outside $sharedDirectory/",
          hint = Some(
            s"Move it under $sharedDirectory/: the jvm and Scala.js builds must compile " +
              "one declaration."
          ),
          source = Some(declaration.source)
        )
      }

  /** A `shared/` file only one build compiled hides what it declares. */
  def sharedSourcesOnOnePlatform(
      jvm: AppContractSnapshot,
      scalaJs: AppContractSnapshot
  ): List[Diagnostic] =
    def surfacesUnderShared(snapshot: AppContractSnapshot): List[SurfaceDeclaration] =
      surfaceDeclarations(snapshot).filter(declaration =>
        SourceRoot.Shared.contains(declaration.source)
      )
    def surfacesOnlyIn(
        platform: Platform,
        surfaces: List[SurfaceDeclaration],
        otherPlatformSurfaces: List[SurfaceDeclaration]
    ): List[PlatformOnlyName] =
      val otherIdentities = otherPlatformSurfaces.map(_.identity).toSet
      surfaces
        .filterNot(surface => otherIdentities(surface.identity))
        .map(surface => PlatformOnlyName(platform, surface.source, surface.ref))
    val jvmSurfaces = surfacesUnderShared(jvm)
    val scalaJsSurfaces = surfacesUnderShared(scalaJs)
    val jvmSymbols = jvm.declarations.map(_.symbol).toSet
    // Only a Scala.js-only file loses facts: the jvm build owns `shared/`.
    val scalaJsOnlyDeclarations = scalaJs.declarations
      .filter(value => SourceRoot.Shared.contains(value.source) && !jvmSymbols(value.symbol))
      .flatMap(value =>
        declaredNames(value).map(PlatformOnlyName(Platform.ScalaJs, value.source, _))
      )
    val platformOnlyNames = surfacesOnlyIn(Platform.Jvm, jvmSurfaces, scalaJsSurfaces) ++
      surfacesOnlyIn(Platform.ScalaJs, scalaJsSurfaces, jvmSurfaces) ++ scalaJsOnlyDeclarations
    platformOnlyNames.map(name => (name.platform, name.source.file)).distinct.map {
      (platform, file) =>
        val inFile =
          platformOnlyNames.filter(name => name.platform == platform && name.source.file == file)
        Diagnostic(
          InspectionCode.SharedSourceOnOnePlatform,
          file,
          s"$file is compiled only by the ${platform.cliName} build " +
            s"(it declares ${inFile.map(_.name).distinct.mkString(", ")})",
          hint = Some(
            "Remove the file's `//> using target.platform` directive: every " +
              s"$sharedDirectory/ source must compile on both platforms."
          ),
          source = Some(inFile.map(_.source).minBy(_.line))
        )
    }

  def inspected(
      jvm: AppContractSnapshot,
      scalaJs: AppContractSnapshot
  ): Either[NonEmptyList[Diagnostic], AppContractSnapshot] =
    val snapshot = combine(jvm, scalaJs)
    NonEmptyList
      .fromList(
        contractSurfacesOutsideShared(snapshot) ++ sharedSourcesOnOnePlatform(jvm, scalaJs)
      )
      .toLeft(snapshot)

  /** Top-level definitions sit in a synthetic `<File>$package` object. */
  private def declaredNames(declaration: ActualDeclaration): List[String] =
    val members = declaration.values ++ declaration.methods
    if declaration.ref.endsWith("$package") && members.nonEmpty then members
    else List(declaration.ref)

  private def surfaceDeclarations(snapshot: AppContractSnapshot): List[SurfaceDeclaration] =
    snapshot.entities.map(value =>
      SurfaceDeclaration(ContractSurface.Entity, value.ref, value.source)
    ) ++
      snapshot.enums.map(value =>
        SurfaceDeclaration(ContractSurface.Enumeration, value.ref, value.source)
      ) ++
      snapshot.operations.map(value =>
        SurfaceDeclaration(ContractSurface.Operation, value.ref, value.specSource)
      ) ++
      snapshot.lifecycles.map(value =>
        SurfaceDeclaration(ContractSurface.Lifecycle, value.entityRef, value.source)
      ) ++
      snapshot.temporalRules.map(value =>
        SurfaceDeclaration(
          ContractSurface.TemporalRule,
          s"${value.entityRef}.${value.key}",
          value.source
        )
      )
