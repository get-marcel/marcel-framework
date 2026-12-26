import java.io.File
import munit.FunSuite
import scoverage.domain.{ClassType, Location, MeasuredClass, Statement}

class SourceFileCoberturaXmlWriterSpec extends FunSuite:
  test("same-named anonymous classes retain each source file and its uncovered lines") {
    val root = new File(".").getCanonicalFile
    val writer = new SourceFileCoberturaXmlWriter(root, root)
    val measuredClass = MeasuredClass(
      "marcel.server.$anon",
      List(
        statement(1, "AppRunner.scala", 100, 1),
        statement(2, "AppRunner.scala", 101, 2),
        statement(3, "PublicRoutes.scala", 100, 0),
        statement(4, "PublicRoutes.scala", 25, 0)
      )
    )

    val report = writer.klass(measuredClass)
    val fileLines = (report \\ "class").map { measuredClassXml =>
      val lines = (measuredClassXml \ "lines" \ "line").map { line =>
        ((line \ "@number").text, (line \ "@hits").text)
      }.toMap
      ((measuredClassXml \ "@filename").text, lines)
    }.toMap

    assertEquals(
      fileLines,
      Map(
        "AppRunner.scala" -> Map("100" -> "1", "101" -> "2"),
        "PublicRoutes.scala" -> Map("100" -> "0", "25" -> "0")
      )
    )
  }

  private def statement(id: Int, file: String, line: Int, count: Int): Statement =
    Statement(
      Location(
        "marcel.server",
        "$anon",
        "marcel.server.$anon",
        ClassType.Class,
        "apply",
        new File(file).getCanonicalPath
      ),
      id,
      0,
      0,
      line,
      "",
      "",
      "",
      false,
      count
    )
