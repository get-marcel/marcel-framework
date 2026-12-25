package skillblocks

import java.nio.file.Paths
import munit.FunSuite

class CommandSpec extends FunSuite:

  test("split takes a skills directory and an output directory") {
    assertEquals(
      Command.parse(List("split", "skills", "out")),
      Some(Command.Split(Paths.get("skills"), Paths.get("out")))
    )
  }

  test("print-baseline takes a skills directory") {
    assertEquals(
      Command.parse(List("print-baseline", "skills")),
      Some(Command.PrintBaseline(Paths.get("skills")))
    )
  }

  test("check without a base revision has no base location") {
    assertEquals(
      Command.parse(List("check", "skills", "baseline.txt")),
      Some(Command.Check(Paths.get("skills"), Paths.get("baseline.txt"), None))
    )
  }

  test("check with a base revision carries its label and skills") {
    assertEquals(
      Command.parse(List("check", "skills", "baseline.txt", "abc123", "base/skills")),
      Some(
        Command.Check(
          Paths.get("skills"),
          Paths.get("baseline.txt"),
          Some(BaseRevision("abc123", Paths.get("base/skills")))
        )
      )
    )
  }

  test("anything else is not a command") {
    List(
      Nil,
      List("split"),
      List("check", "skills"),
      List("check", "s", "b", "abc"),
      List("unknown", "a")
    ).foreach { arguments =>
      assertEquals(Command.parse(arguments), None, arguments.toString)
    }
  }
