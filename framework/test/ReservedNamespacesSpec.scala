package marcel.test

import marcel.native.StoredFileRoute
import marcel.routes.{ReservedNamespace, Routes}
import marcel.runtime.publication.ShellAsset
import marcel.auth.{AuthPageAsset, PageTextContext}
import marcel.contracts.AppServedContract
import munit.FunSuite

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters.*
import scala.util.matching.Regex

class ReservedNamespacesSpec extends FunSuite:

  private val serverRoot: Path =
    val root = Paths.get("").toAbsolutePath.resolve("framework/jvm")
    if Files.isRegularFile(root.resolve("server/server.scala")) then root
    else fail(s"could not find framework/jvm from cwd=${Paths.get("").toAbsolutePath}")

  private val dslRoute = """(?:GET|POST|PUT|PATCH|DELETE) -> Root\s*/\s*"([^"]+)"""".r
  private val prefixRoute = """renderString\.startsWith\("/([^"/]+)/""".r

  private val extractorRoute =
    """(?:GET|POST|PUT|PATCH|DELETE) -> Root\s*/\s*([A-Z][\w.]*)\(""".r

  private val sampleSegments = Map("PublicSite.PartNumber" -> "sitemap-1.xml")

  // Crawlers look for these at the app's base, whatever the app routes.
  private val crawlerFiles = Set("robots.txt", "sitemap.xml", "sitemap-1.xml")

  private def firstSegment(path: String): String = Routes.splitPath(path).head

  private def sourceMatches(pattern: Regex): Set[String] =
    val walk = Files.walk(serverRoot)
    try
      walk.iterator.asScala
        .filter(path => Files.isRegularFile(path) && path.toString.endsWith(".scala"))
        .flatMap(path =>
          pattern.findAllMatchIn(Files.readString(path, StandardCharsets.UTF_8)).map(_.group(1))
        )
        .toSet
    finally walk.close()

  private def handlerNamespaces: Set[String] =
    sourceMatches(dslRoute) ++
      sourceMatches(extractorRoute).map(name =>
        sampleSegments.getOrElse(name, fail(s"add a segment that $name accepts to sampleSegments"))
      ) ++
      AppServedContract.documentedEndpoints.map(endpoint =>
        firstSegment(endpoint.showPathTemplate(showQueryParam = None))
      )

  test("the app server routes under exactly the reserved namespaces"):
    val served =
      handlerNamespaces ++ sourceMatches(prefixRoute) ++
        AuthPageAsset.values.map(asset => firstSegment(asset.requestPath)) +
        firstSegment(StoredFileRoute.Mount) + ShellAsset.Directory
    assertEquals(served, ReservedNamespace.values.map(_.segment).toSet ++ crawlerFiles)

  test("only auth pages, webhook handlers, app assets and crawler files live outside /__marcel"):
    assertEquals(handlerNamespaces, Set("__marcel", "webhooks") ++ crawlerFiles)
    assertEquals(sourceMatches(prefixRoute), Set("assets"))
    assertEquals(
      AuthPageAsset.values.toList.groupMapReduce(_.context)(asset =>
        Set(firstSegment(asset.requestPath))
      )(_ ++ _),
      Map(PageTextContext.Html -> Set("auth"), PageTextContext.JavaScript -> Set("__marcel"))
    )
