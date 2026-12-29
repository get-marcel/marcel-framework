package marcel.test

import marcel.runtime.db.BuildFingerprint
import marcel.runtime.db.BuildFingerprint.Unavailable

import munit.FunSuite

import java.net.{URI, URL}
import java.nio.file.attribute.FileTime
import java.nio.file.{Files, Path, StandardCopyOption}
import java.time.Instant
import java.util.jar.{Attributes, JarEntry, JarOutputStream, Manifest}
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

  test("a jar counts with its files, not with the time they were packed"):
    def jar(modifiedAt: Long, files: (String, String)*): Path =
      val file = directory().resolve("app.jar")
      Using.resource(JarOutputStream(Files.newOutputStream(file))) { out =>
        files.foreach { (name, content) =>
          val entry = JarEntry(name)
          entry.setTime(modifiedAt)
          out.putNextEntry(entry)
          out.write(content.getBytes("UTF-8"))
        }
      }
      file
    val day = 86_400_000L
    val builds = List(
      jar(day, "app/A.class" -> "1", "app/B.class" -> "1"),
      jar(9 * day, "app/B.class" -> "1", "app/A.class" -> "1"),
      jar(day, "app/A.class" -> "1", "app/B.class" -> "2"),
      jar(day, "app/A.class" -> "1", "app/C.class" -> "1")
    ).map(file => BuildFingerprint.of(List(file)).build)
    assertEquals(builds.head, builds(1))
    assertEquals(builds.distinct.size, 3)

  test("the libraries of two builds are equal until one of their files changes"):
    def jar(files: (String, String)*): Path =
      val file = directory().resolve("app.jar")
      Using.resource(JarOutputStream(Files.newOutputStream(file))) { out =>
        files.foreach { (name, content) =>
          out.putNextEntry(JarEntry(name))
          out.write(content.getBytes("UTF-8"))
        }
      }
      file
    List[Seq[(String, String)] => Path](directory(_*), jar(_*)).foreach { packed =>
      val builds = List(
        List("app/A.class" -> "1", "marcel/M.class" -> "1"),
        List("app/A.class" -> "2", "marcel/M.class" -> "1"),
        List("app/A.class" -> "1", "marcel/M.class" -> "2"),
        List("app/A.class" -> "1", "cats/M.class" -> "1")
      ).map(files => BuildFingerprint.of(List(packed(files))))
      assertEquals(builds.map(_.build).distinct.size, 4)
      assertEquals(builds(1).libraries, builds(0).libraries)
      assertEquals(builds.map(_.libraries).distinct.size, 3)
    }

  test("a jar brings the entries its manifest names"):
    val folder = directory("lib/one.txt" -> "1")
    val jar = jarNaming(folder, "lib/one.txt lib/missing.jar")
    assertEquals(
      BuildFingerprint.withManifestEntries(List(jar)).map(folder.relativize(_).toString),
      List("app.jar", "lib/one.txt", "lib/missing.jar")
    )

  test("a linked directory counts with the files behind the link"):
    val releases = List("1", "2").map(content => directory("classes/A.class" -> content))
    def linked(target: Path): List[BuildFingerprint] =
      val root = directory("B.class" -> "same")
      Files.createSymbolicLink(root.resolve("nested"), target)
      val link = Files.createSymbolicLink(directory().resolve("app"), target)
      List(BuildFingerprint.of(List(root)), BuildFingerprint.of(List(link)))
    val fingerprints = releases.map(linked)
    assertEquals(linked(releases.head), fingerprints.head)
    assertEquals(fingerprints.flatten.distinct.size, 4)

  private def urlOf(path: Path): Option[URL] = Some(path.toUri.toURL)

  private def ofProcess(
      entry: Path,
      source: Option[URL],
      startedAt: Instant = Instant.now.plusSeconds(60)
  ) = BuildFingerprint.ofClassPath(List(entry.toString), startedAt, source)

  test("a process has a fingerprint while its class path is what it started with"):
    val classes = directory("A.class" -> "1")
    val before = Instant.now.minusSeconds(60)
    assertEquals(
      ofProcess(classes, urlOf(classes)),
      Right(BuildFingerprint.of(List(classes)))
    )
    assertEquals(
      ofProcess(classes, urlOf(classes), startedAt = before),
      Left(Unavailable.ChangedSinceStart(classes))
    )
    assertEquals(
      List(None, urlOf(directory())).map(ofProcess(classes, _)),
      List.fill(2)(Left(Unavailable.ClassesNotOnClassPath))
    )

  test("a class counts with the code it reaches, or with the whole build when that is unknown"):
    val classes = directory("A.class" -> "1")
    val (told, untold) = (classOf[bakery.Schema.type], classOf[bakery.Loaf])
    val fingerprint = BuildFingerprint
      .ofClassPath(
        List(classes.toString),
        Instant.now.plusSeconds(60),
        urlOf(classes),
        Set(told, untold)
      )
      .fold(cause => fail(s"no fingerprint: $cause"), identity)
    assertEquals(fingerprint.code.keySet, Set[Class[?]](told))
    assertNotEquals(fingerprint.codeFrom(told), fingerprint.build)
    assertEquals(fingerprint.codeFrom(untold), fingerprint.build)

  test("an old file or link that arrives after the start is a change"):
    val old = FileTime.from(Instant.now.minusSeconds(600))
    val classes = directory("A.class" -> "1")
    val release = directory("A.class" -> "2")
    val replacement = release.resolve("A.class")
    List(replacement, release, classes).foreach(Files.setLastModifiedTime(_, old))
    val app = directory().resolve("app")
    Files.createSymbolicLink(app, classes)
    // The change time has the resolution of the kernel's clock.
    Thread.sleep(50)
    val startedAt = Instant.now
    Thread.sleep(50)
    assert(ofProcess(classes, urlOf(classes), startedAt).isRight)
    Files.delete(app)
    Files.createSymbolicLink(app, classes)
    assertEquals(
      List(app, app.resolve("A.class")).map(entry => ofProcess(entry, urlOf(entry), startedAt)),
      List.fill(2)(Left(Unavailable.ChangedSinceStart(app)))
    )
    Files.move(replacement, classes.resolve("A.class"), StandardCopyOption.REPLACE_EXISTING)
    Files.setLastModifiedTime(classes, old)
    assert(ofProcess(classes, urlOf(classes), startedAt).isLeft)

  test("a class path that is not all readable files gives no fingerprint"):
    val jar = jarNaming(directory(), "https://example.com/remote.jar")
    val nested = Some(URI(s"jar:${jar.toUri}!/nested.jar").toURL)
    val classes = directory("A.class" -> "1")
    List(ofProcess(jar, urlOf(jar)), ofProcess(classes, nested)).foreach {
      case Left(Unavailable.Unreadable(_)) => ()
      case other => fail(s"expected an unreadable class path, got $other")
    }
