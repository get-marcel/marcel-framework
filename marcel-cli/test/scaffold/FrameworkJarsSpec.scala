package marcel.cli.scaffold

import java.nio.file.Files
import munit.FunSuite

class FrameworkJarsSpec extends FunSuite:

  override val munitTimeout = scala.concurrent.duration.Duration(10, "min")

  test("jvmJar is an existing jar file and is memoized") {
    val jar = FrameworkJars.jvmJar
    assert(Files.isRegularFile(jar), jar.toString)
    assert(jar.getFileName.toString.endsWith(".jar"), jar.toString)
    assertEquals(FrameworkJars.jvmJar, jar)
  }
