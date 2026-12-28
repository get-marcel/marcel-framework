package marcel.test

import marcel.runtime.db.BuildFingerprint

import munit.FunSuite

import java.nio.file.{Files, Path}
import java.util.jar.{Attributes, JarOutputStream, Manifest}
import scala.util.Using

class BuildFingerprintSpec extends FunSuite:
  private def directory(files: (String, String)*): Path =
    val root = Files.createTempDirectory("build-fingerprint-")
    files.foreach { (name, content) =>
      val file = root.resolve(name)
      Files.createDirectories(file.getParent)
      Files.writeString(file, content)
    }
    root

  private def jarNaming(folder: Path, classPath: String): Path =
    val manifest = Manifest()
    manifest.getMainAttributes.put(Attributes.Name.MANIFEST_VERSION, "1.0")
    manifest.getMainAttributes.put(Attributes.Name.CLASS_PATH, classPath)
    val jar = folder.resolve("app.jar")
    Using.resource(JarOutputStream(Files.newOutputStream(jar), manifest))(_.finish())
    jar

  test("equal files give one fingerprint wherever they are, and any change another"):
    val original = BuildFingerprint.of(List(directory("a/A.class" -> "1", "B.class" -> "2")))
    val moved = BuildFingerprint.of(List(directory("a/A.class" -> "1", "B.class" -> "2")))
    val others = List(
      List(directory("a/A.class" -> "1", "B.class" -> "3")),
      List(directory("a/A.class" -> "1", "C.class" -> "2")),
      List(directory("a/A.class" -> "12", "B.class" -> "")),
      List(directory("a/A.class" -> "1"), directory("B.class" -> "2")),
      Nil
    ).map(BuildFingerprint.of)
    assertEquals(moved, original)
    assertEquals((original :: others).distinct.size, 6)

  test("a jar brings the entries its manifest names"):
    val folder = directory("lib/one.txt" -> "1")
    val jar = jarNaming(folder, "lib/one.txt lib/missing.jar")
    assertEquals(
      BuildFingerprint.withManifestEntries(List(jar)).map(folder.relativize(_).toString),
      List("app.jar", "lib/one.txt", "lib/missing.jar")
    )
