package skillblocks

import munit.FunSuite

class SkillBlocksSpec extends FunSuite:

  private val demoFile = SkillFile(SkillName("demo"), "SKILL.md")

  private def blocksOf(markdown: String): List[SkillBlock] =
    SkillBlocks.split(demoFile, markdown).fold(error => fail(error.toString), identity)

  private def kindsAndBodies(markdown: String): List[(String, String)] =
    blocksOf(markdown).map {
      case block: SkillBlock.Compiled => (block.platform.label, block.body)
      case block: SkillBlock.Unmarked => ("unmarked", block.body)
      case block: SkillBlock.Skipped => ("skipped", block.body)
      case block: SkillBlock.Other => ("other", block.body)
    }

  private def errorOf(markdown: String): SplitError =
    SkillBlocks.split(demoFile, markdown).fold(identity, blocks => fail(s"split to $blocks"))

  test("an unmarked scala fence is an unmarked block with its body and line") {
    assertEquals(
      blocksOf("# demo\n\n```scala\nval x = 1\n```\n"),
      List(SkillBlock.Unmarked(demoFile, 3, "val x = 1\n"))
    )
  }

  test("each marker arms the next scala fence with its own kind") {
    val markdown =
      """<!-- compile-check -->
        |```scala
        |val a = 1
        |```
        |
        |<!-- compile-check-js -->
        |
        |```scala
        |val b = 2
        |```
        |<!-- compile-check: free text after the colon -->
        |```scala
        |val c = 3
        |```
        |<!-- compile-check-skip: wrong on purpose -->
        |```scala
        |val d = 4
        |```
        |""".stripMargin
    assertEquals(
      blocksOf(markdown),
      List(
        SkillBlock.Compiled(demoFile, 2, CompilePlatform.Jvm, "val a = 1\n"),
        SkillBlock.Compiled(demoFile, 8, CompilePlatform.Js, "val b = 2\n"),
        SkillBlock.Compiled(demoFile, 12, CompilePlatform.Jvm, "val c = 3\n"),
        SkillBlock.Skipped(
          demoFile,
          16,
          SkipReason.parse("wrong on purpose").get,
          "val d = 4\n"
        )
      )
    )
  }

  test("a marker is consumed by its fence and does not arm the next one") {
    val markdown = "<!-- compile-check -->\n```scala\nval a = 1\n```\n```scala\nval b = 2\n```\n"
    assertEquals(kindsAndBodies(markdown).map(_._1), List("jvm", "unmarked"))
  }

  test("non-scala fences are recorded as other blocks") {
    assertEquals(
      kindsAndBodies("```text\nplain\n```\n```\nbare\n```\n"),
      List(("other", "plain\n"), ("other", "bare\n"))
    )
  }

  test("tilde, longer and space-separated scala fences are still scala blocks") {
    val markdown =
      "~~~scala\nval a = 1\n~~~\n````scala\nval b = 2\n````\n``` Scala\nval c = 3\n```\n"
    assertEquals(
      kindsAndBodies(markdown),
      List(("unmarked", "val a = 1\n"), ("unmarked", "val b = 2\n"), ("unmarked", "val c = 3\n"))
    )
  }

  test("a shorter fence inside a longer one is body text, not a block") {
    val markdown = "````markdown\n<!-- compile-check -->\n```scala\nval a = 1\n```\n````\n"
    assertEquals(
      kindsAndBodies(markdown),
      List(("other", "<!-- compile-check -->\n```scala\nval a = 1\n```\n"))
    )
  }

  test("a fence inside a list item is dedented by its indentation") {
    val markdown = "1. step\n\n   ```scala\n   val a = 1\n     val b = 2\n   ```\n"
    assertEquals(kindsAndBodies(markdown), List(("unmarked", "val a = 1\n  val b = 2\n")))
  }

  test("a fence inside a nested list item is found") {
    val markdown = "- outer\n  - inner\n\n    ```scala\n    val a = 1\n    ```\n"
    assertEquals(kindsAndBodies(markdown), List(("unmarked", "val a = 1\n")))
  }

  test("a fence on the first line of a list item is a block and does not swallow the next one") {
    List("- " -> 2, "* " -> 2, "+ " -> 2, "1. " -> 3, "12) " -> 4).foreach { (marker, width) =>
      val inner = " " * width
      val markdown =
        s"${marker}```scala\n${inner}val a = 1\n${inner}```\n\n<!-- compile-check -->\n```scala\nval b = 2\n```\n"
      assertEquals(
        kindsAndBodies(markdown),
        List(("unmarked", "val a = 1\n"), ("jvm", "val b = 2\n")),
        marker
      )
    }
  }

  test("a marker on a list item arms the fence inside the same item") {
    val markdown = "- <!-- compile-check -->\n  ```scala\n  val a = 1\n  ```\n"
    assertEquals(kindsAndBodies(markdown), List(("jvm", "val a = 1\n")))
  }

  test("a fence inside a blockquote is a block and its body loses the quote marker") {
    val markdown = "> note\n>\n> ```scala\n> val a = 1\n> ```\n"
    assertEquals(kindsAndBodies(markdown), List(("unmarked", "val a = 1\n")))
  }

  test("a fence after a tab following the quote marker is a block") {
    assertEquals(
      kindsAndBodies(">\t```scala\n>\tval a = 1\n>\t```\n").map(_._1),
      List("unmarked")
    )
  }

  test("a blockquote inside a nested list item holds a fence") {
    val markdown = "- outer\n  - inner\n    > ```scala\n    > val a = 1\n    > ```\n"
    assertEquals(kindsAndBodies(markdown), List(("unmarked", "val a = 1\n")))
  }

  test("a list item inside a blockquote holds a fence") {
    val markdown = "> - ```scala\n>   val a = 1\n>   ```\n"
    assertEquals(kindsAndBodies(markdown), List(("unmarked", "val a = 1\n")))
  }

  test("a marker inside a blockquote arms the quoted fence") {
    val markdown = "> <!-- compile-check -->\n> ```scala\n> val a = 1\n> ```\n"
    assertEquals(kindsAndBodies(markdown), List(("jvm", "val a = 1\n")))
  }

  test("a quote marker inside an unquoted fence is body text") {
    val markdown = "```scala\nval a = 1\n> val b = 2\n```\n"
    assertEquals(kindsAndBodies(markdown), List(("unmarked", "val a = 1\n> val b = 2\n")))
  }

  test("a quoted fence cut short by a line outside the quote is unclosed") {
    assertEquals(
      errorOf("> ```scala\n> val a = 1\nnot quoted\n"),
      SplitError(1, SplitProblem.UnclosedFence)
    )
  }

  test("a list item fence cut short by a line indented below the item is unclosed") {
    List("- ```scala", "1. ```scala", "- item\n  ```scala").foreach { opening =>
      val markdown = s"$opening\n  val a = 1\n- next item\n\n```scala\nval b = 2\n```\n"
      val openedAt = opening.linesIterator.size
      assertEquals(errorOf(markdown), SplitError(openedAt, SplitProblem.UnclosedFence), opening)
    }
  }

  test("a tab-indented fence inside a list item is a block") {
    val markdown = "- item\n\n\t```scala\n\tval a = 1\n\t```\n"
    assertEquals(kindsAndBodies(markdown).map(_._1), List("unmarked"))
  }

  test("a scala fence indented four columns past its container is refused") {
    List("text\n\n    ```scala\n    val a = 1\n    ```\n", "text\n\n\t```scala\nval a = 1\n```\n")
      .foreach { markdown =>
        assertEquals(errorOf(markdown), SplitError(3, SplitProblem.IndentedScalaFence))
      }
  }

  test("an indented fence of another language is an indented code block") {
    val markdown = "text\n\n    ```text\n    literal\n    ```\n\n```scala\nval real = 2\n```\n"
    assertEquals(
      kindsAndBodies(markdown),
      List(("other", "```text\nliteral\n```\n"), ("unmarked", "val real = 2\n"))
    )
  }

  test("indented code keeps its inner blank lines and drops trailing ones") {
    val markdown = "text\n\n    val a = 1\n\n      val b = 2\n\nafter\n"
    assertEquals(
      blocksOf(markdown),
      List(SkillBlock.Other(demoFile, 3, "val a = 1\n\n  val b = 2\n"))
    )
  }

  test("indented text continuing a paragraph is not a code block") {
    assertEquals(blocksOf("- item\n      continued\n\nparagraph\n    still paragraph\n"), Nil)
  }

  test("indented code at the end of the file is still a block") {
    assertEquals(
      blocksOf("text\n\n    val a = 1"),
      List(SkillBlock.Other(demoFile, 3, "val a = 1\n"))
    )
  }

  test("an indented code block inside a list item is recorded") {
    assertEquals(
      blocksOf("- item\n\n      val a = 1\n"),
      List(SkillBlock.Other(demoFile, 3, "val a = 1\n"))
    )
  }

  test("indented code after a thematic break or a setext underline is a block") {
    List("text\n---\n    val a = 1\n", "***\n    val a = 1\n").foreach { markdown =>
      assertEquals(blocksOf(markdown).map(_.lineNumber), List(markdown.linesIterator.size))
      assertEquals(kindsAndBodies(markdown), List(("other", "val a = 1\n")), markdown)
    }
  }

  test("an ordered item numbered past 1 cannot interrupt a paragraph and is refused") {
    val markdown =
      "para\n2. ```scala\n   val a = 1\n   ```\n\n<!-- compile-check -->\n```scala\nval b = 2\n```\n"
    assertEquals(errorOf(markdown), SplitError(2, SplitProblem.UnrecognizedScalaFence))
  }

  test("a fence line inside an html block does not open a block that swallows the next one") {
    val markdown = "<div>\n```text\n\n<!-- compile-check -->\n```scala\nval b = 2\n```\n"
    assertEquals(kindsAndBodies(markdown), List(("jvm", "val b = 2\n")))
  }

  test("a scala fence inside an html comment is refused rather than skipped") {
    assertEquals(
      errorOf("<!--\n```scala\nval a = 1\n```\n-->\n"),
      SplitError(2, SplitProblem.UnrecognizedScalaFence)
    )
  }

  test("a list item inside an indented blockquote keeps its fence aligned") {
    val markdown = "  > - ```scala\n>   val x = 1\n>   ```\n"
    assertEquals(kindsAndBodies(markdown), List(("unmarked", "val x = 1\n")))
  }

  test("a block's line is the line of its opening fence inside containers") {
    assertEquals(
      blocksOf("- item\n\n  ```scala\n  val a = 1\n  ```\n").map(_.lineNumber),
      List(3)
    )
  }

  test("a scala fence line the parser did not read as a fence is refused") {
    List("```scala`x`", "1234567890. ```scala").foreach { line =>
      assertEquals(
        errorOf(s"text\n\n$line\n"),
        SplitError(3, SplitProblem.UnrecognizedScalaFence),
        line
      )
    }
  }

  test("ordinary prose that mentions scala is not refused") {
    assertEquals(blocksOf("Write `scala` blocks.\n\n- the ```scala fence needs a marker\n"), Nil)
  }

  test("a fence whose info string starts with scala but is not scala is refused") {
    List("scala3", "scala{2}", "scala-cli", "scala,ignore", "sc", "dotty").foreach { language =>
      assertEquals(
        errorOf(s"```$language\nval a = 1\n```\n"),
        SplitError(1, SplitProblem.UnsupportedScalaFence(language.toLowerCase)),
        language
      )
    }
  }

  test("a marker followed by a non-scala fence or by text is refused") {
    assertEquals(
      errorOf("<!-- compile-check -->\n```text\nx\n```\n").problem,
      SplitProblem.MarkerWithoutScalaFence
    )
    assertEquals(
      errorOf("<!-- compile-check -->\n\nno fence\n").problem,
      SplitProblem.MarkerWithoutScalaFence
    )
  }

  test("a marker followed by indented code is refused") {
    assertEquals(
      errorOf("<!-- compile-check -->\n\n    val a = 1\n"),
      SplitError(3, SplitProblem.MarkerWithoutScalaFence)
    )
  }

  test("a marker at the end of the file is refused at the marker's line") {
    assertEquals(
      errorOf("text\n<!-- compile-check -->\n"),
      SplitError(2, SplitProblem.MarkerWithoutScalaFence)
    )
  }

  test("two markers without a fence between are refused") {
    assertEquals(
      errorOf("<!-- compile-check -->\n<!-- compile-check-js -->\n```scala\nx\n```\n"),
      SplitError(2, SplitProblem.TwoMarkersInARow)
    )
  }

  test("a skip marker without a reason is refused") {
    List(
      "<!-- compile-check-skip -->",
      "<!-- compile-check-skip: -->",
      "<!-- compile-check-skip:    -->",
      "<!-- compile-check-skip"
    ).foreach { marker =>
      assertEquals(
        errorOf(s"$marker\n```scala\nx\n```\n").problem,
        SplitProblem.SkipWithoutReason,
        marker
      )
    }
  }

  test("a comment that starts with compile-check but is no known marker is refused") {
    List(
      "<!-- compile-check-jvm -->",
      "<!--compile-check-->",
      "<!-- compile-checked -->",
      "<!-- compile-check : note -->",
      "<!-- compile-check",
      "<!--   compile-check-js"
    ).foreach { marker =>
      assertEquals(
        errorOf(s"$marker\n```scala\nx\n```\n"),
        SplitError(1, SplitProblem.UnknownMarker),
        marker
      )
    }
  }

  test("a multi-line compile-check comment is refused at its first line") {
    assertEquals(
      errorOf("text\n\n<!-- compile-check\n-->\n```scala\nx\n```\n"),
      SplitError(3, SplitProblem.UnknownMarker)
    )
  }

  test("a comment that only mentions compile-check later is ordinary prose") {
    assertEquals(
      kindsAndBodies("<!-- see compile-check -->\n\n```scala\nx\n```\n"),
      List(("unmarked", "x\n"))
    )
  }

  test("a scala fence quoted or listed inside indented code is refused") {
    List("> ```scala", "- ```scala", "1. ~~~scala").foreach { fenceLine =>
      assertEquals(
        errorOf(s"text\n\n    $fenceLine\n    val x = 1\n    ${fenceLine.takeRight(3)}\n"),
        SplitError(3, SplitProblem.IndentedScalaFence),
        fenceLine
      )
    }
  }

  test("an html block holding a pre or code tag is an other block") {
    List(
      "<pre>\nval a = 1\n</pre>\n",
      "<pre><code>val a = 1</code></pre>\n",
      "<code>\nval a = 1\n</code>\n"
    )
      .foreach { markdown =>
        assertEquals(
          blocksOf(s"text\n\n$markdown"),
          List(SkillBlock.Other(demoFile, 3, markdown.stripSuffix("\n"))),
          markdown
        )
      }
  }

  test("an html block without a code tag is not a block") {
    assertEquals(blocksOf("text\n\n<details>\n<summary>more</summary>\n</details>\n"), Nil)
  }

  test("a marker followed by a code-bearing html block is refused") {
    assertEquals(
      errorOf("<!-- compile-check -->\n\n<pre>\nval a = 1\n</pre>\n"),
      SplitError(3, SplitProblem.MarkerWithoutScalaFence)
    )
  }

  test("a skip marker keeps its trimmed reason") {
    assertEquals(
      blocksOf("<!-- compile-check-skip:  not valid Scala on purpose  -->\n```scala\nx\n```\n"),
      List(
        SkillBlock.Skipped(demoFile, 2, SkipReason.parse("not valid Scala on purpose").get, "x\n")
      )
    )
  }

  test("an unclosed fence is refused at the line that opened it") {
    assertEquals(errorOf("text\n```scala\nval a = 1\n"), SplitError(2, SplitProblem.UnclosedFence))
  }

  test("an empty fence is a block with an empty body") {
    assertEquals(kindsAndBodies("```scala\n```\n"), List(("unmarked", "")))
  }

  test("every problem is described for the skill author") {
    val described = List(
      SplitProblem.UnsupportedScalaFence("scala3") ->
        "unsupported Scala fence language 'scala3'; write scala",
      SplitProblem.MarkerWithoutScalaFence ->
        "compile-check marker is not followed by a scala fence",
      SplitProblem.TwoMarkersInARow -> "two compile-check markers without a scala fence between",
      SplitProblem.SkipWithoutReason ->
        "compile-check-skip needs a reason: <!-- compile-check-skip: why -->",
      SplitProblem.UnknownMarker ->
        ("unknown compile-check marker; use <!-- compile-check -->, <!-- compile-check-js --> " +
          "or <!-- compile-check-skip: why -->"),
      SplitProblem.UnclosedFence -> "unclosed code fence",
      SplitProblem.IndentedScalaFence ->
        "a scala fence indented 4+ columns past its container is code, not a fence; unindent it",
      SplitProblem.UnrecognizedScalaFence ->
        "a line that looks like a scala fence was not read as one; write it as a plain fence"
    )
    described.foreach((problem, message) =>
      assertEquals(SplitError(1, problem).describeForSkillAuthor, message)
    )
  }
