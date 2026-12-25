package skillblocks

import munit.FunSuite

class RatchetSpec extends FunSuite:

  private def fileOf(skill: String, pathInSkill: String = "SKILL.md") =
    SkillFile(SkillName(skill), pathInSkill)

  private def unmarked(skill: String, body: String, line: Int = 1) =
    SkillBlock.Unmarked(fileOf(skill), line, body)

  private def skipped(skill: String, body: String, line: Int = 1) =
    SkillBlock.Skipped(fileOf(skill), line, SkipReason.parse("on purpose").get, body)

  private def compiled(skill: String, body: String, line: Int = 1) =
    SkillBlock.Compiled(fileOf(skill), line, CompilePlatform.Jvm, body)

  private def other(skill: String, body: String, line: Int = 1) =
    SkillBlock.Other(fileOf(skill), line, body)

  private def entryOf(block: SkillBlock.Unmarked): BaselineEntry = BaselineEntry.of(block)

  private def nonEmpty[A](first: A, rest: A*): ::[A] = ::(first, rest.toList)

  private def revision(blocks: SkillBlock*) =
    RatchetRevision(blocks.toList, Ratchet.baselineOf(blocks.toList))

  private def revisionWith(baseline: List[BaselineEntry], blocks: SkillBlock*) =
    RatchetRevision(blocks.toList, baseline)

  private def evaluate(head: RatchetRevision, base: SkillBlock*) =
    Ratchet.evaluate(head, Some(base.toList))

  private val locations = SkillLocations(file => s"skills/${file.display}", "baseline.txt")

  test("a baseline entry renders as the skill file path and the hash") {
    val block = unmarked("demo", "val x = 1\n")
    assertEquals(entryOf(block).render, s"demo/SKILL.md ${block.bodyHash.value}")
    val nested = SkillBlock.Unmarked(fileOf("demo", "references/more.md"), 1, "val x = 1\n")
    assertEquals(entryOf(nested).render, s"demo/references/more.md ${nested.bodyHash.value}")
  }

  test("baseline lines parse back to the entries that rendered them") {
    List(unmarked("demo", "a\n"), SkillBlock.Unmarked(fileOf("demo", "docs/b.md"), 1, "b\n"))
      .foreach { block =>
        val entry = entryOf(block)
        assertEquals(BaselineEntry.parse(entry.render), Right(entry))
      }
  }

  test("a malformed baseline line is refused with the line") {
    val hash = "a" * 64
    List("demo", "demo nothash", s"demo $hash", s"demo/SKILL.md $hash skipped", s"d/S $hash ", "")
      .foreach { line =>
        assertEquals(BaselineEntry.parse(line), Left(BaselineParseError(line)), line)
      }
  }

  test("parsing a whole baseline skips blank lines and names the first bad line") {
    val entry = entryOf(unmarked("demo", "a\n"))
    assertEquals(BaselineEntry.parseAll(List(entry.render, "")), Right(List(entry)))
    assertEquals(
      BaselineEntry.parseAll(List(entry.render, "junk", "worse")),
      Left(BaselineParseError("junk"))
    )
  }

  test("the baseline of blocks lists only unmarked blocks in sorted order") {
    val blocks = List(
      unmarked("zeta", "z\n"),
      compiled("alpha", "c\n"),
      skipped("alpha", "s\n"),
      other("alpha", "o\n"),
      unmarked("beta", "b\n")
    )
    assertEquals(
      Ratchet.baselineOf(blocks).map(_.file.skill.value),
      List("beta", "zeta")
    )
  }

  test("a baseline that matches the blocks passes") {
    val head = revision(unmarked("demo", "a\n"), skipped("demo", "b\n"), compiled("demo", "c\n"))
    assertEquals(Ratchet.evaluate(head, None), RatchetReport(Nil, Nil))
  }

  test("a new or edited unmarked block is reported with its line") {
    val grandfathered = unmarked("demo", "a\n")
    val edited = unmarked("demo", "a2\n", line = 9)
    val head = revisionWith(List(entryOf(grandfathered)), edited)
    assertEquals(
      Ratchet.evaluate(head, None).violations,
      List(RatchetViolation.UncompiledBlock(edited))
    )
  }

  test("a second identical unmarked block is new because the baseline counts duplicates") {
    val block = unmarked("demo", "a\n")
    val duplicate = unmarked("demo", "a\n", line = 7)
    val head = revisionWith(List(entryOf(block)), block, duplicate)
    assertEquals(
      Ratchet.evaluate(head, None).violations,
      List(RatchetViolation.UncompiledBlock(duplicate))
    )
  }

  test("a baseline entry whose block is gone is stale") {
    val gone = entryOf(unmarked("demo", "gone\n"))
    val head = revisionWith(List(gone))
    assertEquals(
      Ratchet.evaluate(head, None).violations,
      List(RatchetViolation.BaselineOutOfDate(nonEmpty(gone)))
    )
  }

  test("a skipped block needs no baseline entry") {
    val head = revisionWith(Nil, skipped("demo", "wrong\n"))
    assertEquals(Ratchet.evaluate(head, None), RatchetReport(Nil, Nil))
  }

  test("an unmarked violation hides baseline staleness until it is fixed") {
    val stale = entryOf(unmarked("demo", "gone\n"))
    val fresh = unmarked("demo", "fresh\n")
    assertEquals(
      Ratchet.evaluate(revisionWith(List(stale), fresh), None).violations,
      List(RatchetViolation.UncompiledBlock(fresh))
    )
  }

  test("an unmarked block added since the base is refused with its location") {
    val block = unmarked("demo", "a\n", line = 12)
    assertEquals(
      evaluate(revision(block)).violations,
      List(RatchetViolation.BaselineGrew(nonEmpty(block)))
    )
  }

  test("a skipped block added since the base passes with a warning for the reviewer") {
    val block = skipped("demo", "wrong\n", line = 4)
    assertEquals(
      evaluate(revision(block)),
      RatchetReport(Nil, List(ReviewWarning.SkippedBlock(block)))
    )
  }

  test("a skipped block already in the base raises no warning") {
    val block = skipped("demo", "wrong\n")
    assertEquals(evaluate(revision(block), block), RatchetReport(Nil, Nil))
  }

  test("editing a skipped block warns again and needs no baseline change") {
    val edited = skipped("demo", "wrong v2\n")
    assertEquals(
      evaluate(revision(edited), skipped("demo", "wrong\n")),
      RatchetReport(Nil, List(ReviewWarning.SkippedBlock(edited)))
    )
  }

  test("converting a grandfathered block to a skipped one warns and is not growth") {
    val base = unmarked("demo", "a\n")
    val skippedBlock = skipped("demo", "a\n", line = 3)
    assertEquals(
      evaluate(revision(skippedBlock), base),
      RatchetReport(Nil, List(ReviewWarning.SkippedBlock(skippedBlock)))
    )
  }

  test("editing a grandfathered block into a skipped one warns about both blocks") {
    val skippedBlock = skipped("demo", "a edited\n")
    val replaced = unmarked("demo", "a\n")
    assertEquals(
      evaluate(revision(skippedBlock), replaced),
      RatchetReport(
        Nil,
        List(
          ReviewWarning.SkippedBlock(skippedBlock),
          ReviewWarning.VanishedGrandfathered(replaced)
        )
      )
    )
  }

  test("marking an unedited grandfathered block removes it from the baseline silently") {
    val head = revision(compiled("demo", "a\n"))
    assertEquals(evaluate(head, unmarked("demo", "a\n")), RatchetReport(Nil, Nil))
  }

  test("a new non-scala code block warns and an unchanged one does not") {
    val existing = other("demo", "text\n")
    val added = other("demo", "added\n", line = 9)
    assertEquals(
      evaluate(revision(existing, added), existing),
      RatchetReport(Nil, List(ReviewWarning.NonScalaCode(added)))
    )
  }

  test("an edited non-scala code block warns") {
    val edited = other("demo", "text edited\n", line = 4)
    assertEquals(
      evaluate(revision(edited), other("demo", "text\n")),
      RatchetReport(Nil, List(ReviewWarning.NonScalaCode(edited)))
    )
  }

  test("re-fencing a grandfathered block as non-scala code warns about both blocks") {
    val removed = unmarked("demo", "a\n", line = 5)
    val refenced = other("demo", "a\n", line = 5)
    assertEquals(
      evaluate(revision(refenced), removed),
      RatchetReport(
        Nil,
        List(ReviewWarning.NonScalaCode(refenced), ReviewWarning.VanishedGrandfathered(removed))
      )
    )
  }

  test("deleting a grandfathered block passes with a warning and leaves the baseline") {
    val removed = unmarked("demo", "a\n", line = 5)
    val text = other("demo", "text\n")
    assertEquals(
      evaluate(revision(text), removed, text),
      RatchetReport(Nil, List(ReviewWarning.VanishedGrandfathered(removed)))
    )
  }

  test("deleting or editing a compiled block warns") {
    val removed = compiled("demo", "a\n", line = 6)
    assertEquals(
      evaluate(revision(), removed),
      RatchetReport(Nil, List(ReviewWarning.VanishedCompiled(removed)))
    )
    assertEquals(
      evaluate(revision(compiled("demo", "a edited\n")), removed),
      RatchetReport(Nil, List(ReviewWarning.VanishedCompiled(removed)))
    )
  }

  test("a compiled block kept as it was raises no warning") {
    val block = compiled("demo", "a\n")
    assertEquals(evaluate(revision(block), block), RatchetReport(Nil, Nil))
  }

  test("moving a grandfathered block to another skill as non-scala code warns about both") {
    val removed = unmarked("one", "a\n")
    val moved = other("two", "a\n")
    assertEquals(
      evaluate(revision(moved), removed),
      RatchetReport(
        Nil,
        List(ReviewWarning.NonScalaCode(moved), ReviewWarning.VanishedGrandfathered(removed))
      )
    )
  }

  test("moving an unchanged grandfathered block to another skill or file is not growth") {
    val movedSkill = revision(unmarked("renamed", "a\n"))
    assertEquals(evaluate(movedSkill, unmarked("demo", "a\n")), RatchetReport(Nil, Nil))
    val movedFile = revision(SkillBlock.Unmarked(fileOf("demo", "references/a.md"), 1, "a\n"))
    assertEquals(evaluate(movedFile, unmarked("demo", "a\n")), RatchetReport(Nil, Nil))
  }

  test("a revision compared with its own blocks has no violation or warning") {
    val blocks = List(
      unmarked("demo", "a\n"),
      skipped("demo", "b\n"),
      compiled("demo", "c\n"),
      other("demo", "d\n"),
      unmarked("demo", "a\n", line = 8)
    )
    assertEquals(
      Ratchet.evaluate(revision(blocks*), Some(blocks)),
      RatchetReport(Nil, Nil)
    )
  }

  test("every violation names its skill file and what to do") {
    val entry = entryOf(unmarked("demo", "a\n"))
    val block = unmarked("demo", "a\n", line = 12)
    val rendered = List(
      RatchetViolation.UncompiledBlock(
        block
      ) -> "skills/demo/SKILL.md:12: a new or edited scala block is not compile-checked",
      RatchetViolation.BaselineOutOfDate(nonEmpty(entry)) ->
        s"demo/SKILL.md ${entry.bodyHash.value}",
      RatchetViolation.BaselineOutOfDate(nonEmpty(entry)) ->
        "check-unmarked-skill-blocks.sh --print > baseline.txt",
      RatchetViolation.BaselineGrew(nonEmpty(block)) -> "  skills/demo/SKILL.md:12"
    )
    rendered.foreach((violation, fragment) =>
      assert(violation.describeForSkillAuthor(locations).contains(fragment), fragment)
    )
  }

  test("every review warning is a GitHub annotation on the block's file and line") {
    val described = List(
      ReviewWarning.SkippedBlock(skipped("demo", "b\n", line = 30)) ->
        ("::warning file=skills/demo/SKILL.md,line=30::demo: compile-check-skip is not compiled " +
          "(on purpose); confirm it is wrong on purpose"),
      ReviewWarning.NonScalaCode(other("demo", "b\n", line = 31)) ->
        ("::warning file=skills/demo/SKILL.md,line=31::demo: a new or changed non-scala code " +
          "block is not compiled; confirm it holds no Scala example"),
      ReviewWarning.VanishedCompiled(compiled("demo", "b\n", line = 32)) ->
        ("::warning file=skills/demo/SKILL.md,line=32::demo: the compile-checked block at line 32 " +
          "of the base revision is gone or changed; confirm it is still compile-checked or was " +
          "deleted on purpose"),
      ReviewWarning.VanishedGrandfathered(unmarked("demo", "b\n", line = 33)) ->
        ("::warning file=skills/demo/SKILL.md,line=33::demo: the uncompiled scala block at line " +
          "33 of the base revision is gone or changed; confirm it was compiled or deleted on purpose")
    )
    described.foreach((warning, annotation) =>
      assertEquals(warning.describeForReviewer(locations), annotation)
    )
  }
