package marcel.test

import io.circe.Json
import io.circe.syntax.*
import marcel.server.FrameworkVersion
import marcel.server.FrameworkVersion.{Dev, Release, SourceHash}
import munit.FunSuite

import java.net.URLClassLoader
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.zip.{ZipEntry, ZipOutputStream}
import scala.util.Using

class FrameworkVersionSpec extends FunSuite:

  private val hash = "0123456789ab"

  private def sourceHash(rawHash: String): SourceHash =
    SourceHash.parse(rawHash).getOrElse(fail(s"not a source hash: $rawHash"))

  private def version(rawVersion: String): FrameworkVersion =
    FrameworkVersion.parse(rawVersion).getOrElse(fail(s"not a version: $rawVersion"))

  private def order(left: String, right: String): Int =
    Ordering[FrameworkVersion].compare(version(left), version(right)).sign

  test("parse reads a release"):
    assertEquals(FrameworkVersion.parse("44.1.0"), Some(Release(44, 1, 0)))
    assertEquals(FrameworkVersion.parse("0.0.0"), Some(Release(0, 0, 0)))

  test("parse reads a dev build of a release"):
    assertEquals(
      FrameworkVersion.parse(s"44.1.0+dev.$hash"),
      Some(Dev(Release(44, 1, 0), sourceHash(hash)))
    )

  test("text renders what parse reads"):
    List("1.10.3", s"1.10.3+dev.$hash").foreach(raw => assertEquals(version(raw).text, raw))

  test("parse rejects anything but a release or a dev build of one"):
    List(
      "",
      " 1.2.3",
      "1.2.3\n",
      "1.2",
      "1.2.3.4",
      "01.2.3",
      "1.x.3",
      "v1.2.3",
      "1.2.3-rc.1",
      "1.2.3+build5",
      "1.2.3+dev.",
      "1.2.3+dev",
      s"1.2.3+dev.$hash+dev.$hash",
      s"1.2.3-rc.1+dev.$hash"
    ).foreach(raw => assertEquals(FrameworkVersion.parse(raw), None, raw))

  test("parse rejects a dev hash that is not twelve lowercase hex digits"):
    List("0123456789a", "0123456789abc", "0123456789AB", "0123456789ag", "")
      .foreach(raw => assertEquals(FrameworkVersion.parse(s"1.2.3+dev.$raw"), None, raw))

  test("parse rejects a component that overflows an Int"):
    assertEquals(FrameworkVersion.parse("99999999999.0.0"), None)
    assertEquals(FrameworkVersion.parse(s"1.2147483648.0+dev.$hash"), None)

  test("parseRelease rejects a dev build"):
    assertEquals(FrameworkVersion.parseRelease("1.2.3"), Some(Release(1, 2, 3)))
    assertEquals(FrameworkVersion.parseRelease(s"1.2.3+dev.$hash"), None)

  test("SourceHash.parse accepts exactly twelve lowercase hex digits"):
    assertEquals(SourceHash.parse(hash).map(_.value), Some(hash))
    assertEquals(SourceHash.parse("0123456789A1"), None)

  test("release components order numerically, not lexicographically"):
    assertEquals(order("1.10.0", "1.9.9"), 1)
    assertEquals(order("1.9.9", "1.10.0"), -1)
    assertEquals(order("2.0.0", "1.99.99"), 1)
    assertEquals(order("1.2.4", "1.2.3"), 1)

  test("ordering ignores the dev part"):
    assertEquals(order("1.2.3", s"1.2.3+dev.$hash"), 0)
    assertEquals(order(s"1.2.3+dev.$hash", s"1.2.3+dev.ba9876543210"), 0)
    assertEquals(order(s"1.2.4+dev.$hash", "1.2.3"), 1)
    assertEquals(order("1.2.2", s"1.2.3+dev.$hash"), -1)

  test("a dev build answers the release it builds"):
    assertEquals(version(s"7.8.9+dev.$hash").release, Release(7, 8, 9))
    assertEquals(version("7.8.9").release, Release(7, 8, 9))

  test("json carries the text and rejects anything else"):
    assertEquals(version(s"42.0.0+dev.$hash").asJson, Json.fromString(s"42.0.0+dev.$hash"))
    assertEquals(Json.fromString("38.4.1").as[FrameworkVersion], Right(Release(38, 4, 1)))
    assert(Json.fromString("unknown").as[FrameworkVersion].isLeft)
    assert(Json.fromString("42.0.0-rc1").as[FrameworkVersion].isLeft)
    assert(Json.fromInt(42).as[FrameworkVersion].isLeft)

  private def loaderWith(resourceText: Option[String]): (URLClassLoader, Path) =
    val root = Files.createTempDirectory("framework-version-spec-")
    resourceText.foreach { text =>
      val file = root.resolve(FrameworkVersion.ResourcePath)
      val _ = Files.createDirectories(file.getParent)
      val _ = Files.writeString(file, text)
    }
    (URLClassLoader(Array(root.toUri.toURL), null), root)

  test("readEmbedded finds the resource a framework jar carries"):
    val (loader, _) = loaderWith(Some(s"44.1.0+dev.$hash\n"))
    assertEquals(FrameworkVersion.readEmbedded(loader).map(_.text), Some(s"44.1.0+dev.$hash"))

  test("readEmbedded answers None where no framework jar is loaded"):
    val (loader, _) = loaderWith(None)
    assertEquals(FrameworkVersion.readEmbedded(loader), None)

  test("readEmbedded refuses a resource that is not a version"):
    val (loader, _) = loaderWith(Some("not-a-version"))
    intercept[IllegalStateException](FrameworkVersion.readEmbedded(loader))

  private def jarWith(entries: Map[String, String]): Path =
    val jar = Files.createTempFile("framework-version-spec-", ".jar")
    Using.resource(ZipOutputStream(Files.newOutputStream(jar))) { zip =>
      entries.foreach { (name, content) =>
        zip.putNextEntry(ZipEntry(name))
        zip.write(content.getBytes(StandardCharsets.UTF_8))
        zip.closeEntry()
      }
    }
    jar

  test("readFromJar finds the version a jar carries"):
    val jar = jarWith(Map(FrameworkVersion.ResourcePath -> s"44.1.0+dev.$hash"))
    assertEquals(FrameworkVersion.readFromJar(jar).map(_.text), Some(s"44.1.0+dev.$hash"))

  test("readFromJar answers None for a jar without the resource"):
    assertEquals(FrameworkVersion.readFromJar(jarWith(Map("marcel/Other.class" -> ""))), None)

  test("readFromJar refuses a resource that is not a version"):
    val jar = jarWith(Map(FrameworkVersion.ResourcePath -> "44.1"))
    intercept[IllegalStateException](FrameworkVersion.readFromJar(jar))
