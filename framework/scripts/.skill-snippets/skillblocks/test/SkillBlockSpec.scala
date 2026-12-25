package skillblocks

import java.nio.file.Paths
import munit.FunSuite

class SkillBlockSpec extends FunSuite:

  private val demoFile = SkillFile(SkillName("demo"), "SKILL.md")

  test("the body hash is the SHA-256 of the body") {
    assertEquals(
      SkillBlock.Unmarked(demoFile, 1, "val x = 1\n").bodyHash.value,
      "889209a4b69f971c3037e304161f25a4467160d1d7a5652d39f0eab85efbffdc"
    )
  }

  test("a body hash parses only from 64 lowercase hex digits") {
    val hash = "889209a4b69f971c3037e304161f25a4467160d1d7a5652d39f0eab85efbffdc"
    assertEquals(BodyHash.parse(hash).map(_.value), Some(hash))
    List("", hash.drop(1), hash + "0", hash.toUpperCase, "g" + hash.drop(1)).foreach { text =>
      assertEquals(BodyHash.parse(text), None, text)
    }
  }

  test("a skill file displays as its skill and the path inside it") {
    assertEquals(
      SkillFile(SkillName("demo"), "references/more.md").display,
      "demo/references/more.md"
    )
  }

  test("a skill file parses from its display form and refuses a bare name") {
    assertEquals(
      SkillFile.parse("demo/references/more.md"),
      Some(SkillFile(SkillName("demo"), "references/more.md"))
    )
    List("demo", "demo/", "/SKILL.md", "").foreach { text =>
      assertEquals(SkillFile.parse(text), None, text)
    }
  }

  test("a compiled block with a package line is a whole file and otherwise a fragment") {
    val whole = SkillBlock.Compiled(demoFile, 1, CompilePlatform.Jvm, "package app\nval x = 1\n")
    val fragment = SkillBlock.Compiled(demoFile, 1, CompilePlatform.Jvm, "val x = 1\n")
    assertEquals(whole.shape, BlockShape.WholeFile)
    assertEquals(fragment.shape, BlockShape.Fragment)
  }

  test("an indented package word inside a fragment does not make it a whole file") {
    val block =
      SkillBlock.Compiled(demoFile, 1, CompilePlatform.Jvm, "  package app\n// package x\n")
    assertEquals(block.shape, BlockShape.Fragment)
  }

  test("a skip reason is trimmed and never empty") {
    assertEquals(SkipReason.parse("  why  ").map(_.text), Some("why"))
    assertEquals(SkipReason.parse("   "), None)
    assertEquals(SkipReason.parse(""), None)
  }

  test("block files are named by skill, position and platform") {
    val file = SkillFile(SkillName("external-effect"), "references/more.md")
    val block = SkillBlock.Compiled(file, 1, CompilePlatform.Js, "")
    assertEquals(BlockManifest.fileName(block, 3), "external-effect_3_js.scala")
  }

  test("a manifest row carries skill, platform, shape and the absolute file") {
    val block = SkillBlock.Compiled(demoFile, 1, CompilePlatform.Jvm, "package app\n")
    assertEquals(
      BlockManifest.row(block, Paths.get("/out/demo_1_jvm.scala")),
      "demo\tjvm\tfile\t/out/demo_1_jvm.scala"
    )
  }
