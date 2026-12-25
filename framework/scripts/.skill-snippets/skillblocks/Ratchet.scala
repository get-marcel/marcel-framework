package skillblocks

import scala.reflect.ClassTag

final case class BaselineParseError(line: String)

final case class BaselineEntry(file: SkillFile, bodyHash: BodyHash):
  def render: String = s"${file.display} ${bodyHash.value}"

object BaselineEntry:
  def of(block: SkillBlock.Unmarked): BaselineEntry = BaselineEntry(block.file, block.bodyHash)

  def parse(line: String): Either[BaselineParseError, BaselineEntry] =
    line.split(" ", -1).toList match
      case List(path, hash) =>
        (SkillFile.parse(path), BodyHash.parse(hash)) match
          case (Some(file), Some(bodyHash)) => Right(BaselineEntry(file, bodyHash))
          case _ => Left(BaselineParseError(line))
      case _ => Left(BaselineParseError(line))

  def parseAll(lines: List[String]): Either[BaselineParseError, List[BaselineEntry]] =
    lines
      .filter(_.nonEmpty)
      .foldLeft(Right(Nil): Either[BaselineParseError, List[BaselineEntry]]) { (parsed, line) =>
        parsed.flatMap(entries => parse(line).map(_ :: entries))
      }
      .map(_.reverse)

final case class SkillLocations(skillFile: SkillFile => String, baselineFile: String)

enum RatchetViolation:
  case UncompiledBlock(block: SkillBlock.Unmarked)
  case BaselineOutOfDate(staleEntries: ::[BaselineEntry])
  case BaselineGrew(gainedBlocks: ::[SkillBlock.Unmarked])

  def describeForSkillAuthor(locations: SkillLocations): String = this match
    case UncompiledBlock(block) =>
      s"""${locations.skillFile(
          block.file
        )}:${block.lineNumber}: a new or edited scala block is not compile-checked
         |       Put '<!-- compile-check -->' (or '<!-- compile-check-js -->') on the line
         |       before the fence and extend framework/scripts/.skill-snippets/preamble.scala
         |       with what it needs. A block that is wrong on purpose takes
         |       '<!-- compile-check-skip: reason -->' instead.""".stripMargin
    case BaselineOutOfDate(staleEntries) =>
      s"""${locations.baselineFile} is out of date; these entries have no matching block:
         |${staleEntries.map(entry => s"  ${entry.render}").mkString("\n")}
         |       Regenerate it with:
         |       framework/scripts/check-unmarked-skill-blocks.sh --print > ${locations.baselineFile}""".stripMargin
    case BaselineGrew(gainedBlocks) =>
      s"""${locations.baselineFile} gained entries relative to the base revision:
         |${gainedBlocks
          .map(block => s"  ${locations.skillFile(block.file)}:${block.lineNumber}")
          .mkString("\n")}
         |       The baseline only shrinks. Mark the block '<!-- compile-check -->' and
         |       compile it instead of grandfathering it.""".stripMargin

enum ReviewWarning:
  case SkippedBlock(block: SkillBlock.Skipped)
  case NonScalaCode(block: SkillBlock.Other)
  case VanishedCompiled(block: SkillBlock.Compiled)
  case VanishedGrandfathered(block: SkillBlock.Unmarked)

  def describeForReviewer(locations: SkillLocations): String = this match
    case SkippedBlock(block) =>
      annotation(
        locations,
        block,
        s"compile-check-skip is not compiled (${block.reason.text}); confirm it is wrong on purpose"
      )
    case NonScalaCode(block) =>
      annotation(
        locations,
        block,
        "a new or changed non-scala code block is not compiled; confirm it holds no Scala example"
      )
    case VanishedCompiled(block) =>
      annotation(
        locations,
        block,
        s"the compile-checked block at line ${block.lineNumber} of the base revision is gone " +
          "or changed; confirm it is still compile-checked or was deleted on purpose"
      )
    case VanishedGrandfathered(block) =>
      annotation(
        locations,
        block,
        s"the uncompiled scala block at line ${block.lineNumber} of the base revision is gone " +
          "or changed; confirm it was compiled or deleted on purpose"
      )

  private def annotation(locations: SkillLocations, block: SkillBlock, message: String): String =
    s"::warning file=${locations.skillFile(block.file)},line=${block.lineNumber}::" +
      s"${block.skill.value}: $message"

final case class RatchetRevision(blocks: List[SkillBlock], baseline: List[BaselineEntry])

final case class RatchetReport(violations: List[RatchetViolation], warnings: List[ReviewWarning])

object Ratchet:

  def baselineOf(blocks: List[SkillBlock]): List[BaselineEntry] =
    blocks.collect { case block: SkillBlock.Unmarked => BaselineEntry.of(block) }.sortBy(_.render)

  def evaluate(head: RatchetRevision, baseBlocks: Option[List[SkillBlock]]): RatchetReport =
    val headViolations = headViolationsOf(head)
    if headViolations.nonEmpty then RatchetReport(headViolations, Nil)
    else
      baseBlocks.fold(RatchetReport(Nil, Nil))(base =>
        RatchetReport(growthAgainst(head.blocks, base).toList, warningsAgainst(head.blocks, base))
      )

  private def nonEmptyOrNone[A](items: List[A]): Option[::[A]] = items match
    case first :: rest => Some(::(first, rest))
    case Nil => None

  private def blocksOfKind[B <: SkillBlock: ClassTag](blocks: List[SkillBlock]): List[B] =
    blocks.collect { case block: B => block }

  private def remainder[A, B, K](minuend: List[A], subtrahend: List[B])(
      minuendKey: A => K,
      subtrahendKey: B => K
  ): List[A] =
    val initialCounts = subtrahend.groupMapReduce(subtrahendKey)(_ => 1)(_ + _)
    minuend
      .foldLeft((initialCounts, List.empty[A])) { case ((counts, kept), item) =>
        val key = minuendKey(item)
        if counts.getOrElse(key, 0) > 0 then (counts.updated(key, counts(key) - 1), kept)
        else (counts, item :: kept)
      }
      ._2
      .reverse

  private def remainderByHash[A <: SkillBlock](
      minuend: List[A],
      subtrahend: List[SkillBlock]
  ): List[A] = remainder(minuend, subtrahend)(_.bodyHash, _.bodyHash)

  private def headViolationsOf(head: RatchetRevision): List[RatchetViolation] =
    val headUnmarked = blocksOfKind[SkillBlock.Unmarked](head.blocks)
    val unrecordedBlocks = remainder(headUnmarked, head.baseline)(BaselineEntry.of, identity)
    val staleEntries = remainder(head.baseline, headUnmarked)(identity, BaselineEntry.of)
    if unrecordedBlocks.nonEmpty then unrecordedBlocks.map(RatchetViolation.UncompiledBlock(_))
    else
      nonEmptyOrNone(staleEntries.sortBy(_.render))
        .map(RatchetViolation.BaselineOutOfDate(_))
        .toList

  private def growthAgainst(
      headBlocks: List[SkillBlock],
      baseBlocks: List[SkillBlock]
  ): Option[RatchetViolation] =
    val gainedBlocks = remainderByHash(
      blocksOfKind[SkillBlock.Unmarked](headBlocks),
      blocksOfKind[SkillBlock.Unmarked](baseBlocks)
    )
    nonEmptyOrNone(gainedBlocks).map(RatchetViolation.BaselineGrew(_))

  private def warningsAgainst(
      headBlocks: List[SkillBlock],
      baseBlocks: List[SkillBlock]
  ): List[ReviewWarning] =
    val newSkipped = remainderByHash(
      blocksOfKind[SkillBlock.Skipped](headBlocks),
      blocksOfKind[SkillBlock.Skipped](baseBlocks)
    )
    val newNonScala = remainderByHash(
      blocksOfKind[SkillBlock.Other](headBlocks),
      blocksOfKind[SkillBlock.Other](baseBlocks)
    )
    val stillCheckedOrSkipped: List[SkillBlock] =
      blocksOfKind[SkillBlock.Compiled](headBlocks) ++
        blocksOfKind[SkillBlock.Unmarked](headBlocks) ++
        blocksOfKind[SkillBlock.Skipped](headBlocks)
    val vanished = remainderByHash(
      blocksOfKind[SkillBlock.Compiled](baseBlocks) ++ blocksOfKind[SkillBlock.Unmarked](
        baseBlocks
      ),
      stillCheckedOrSkipped
    )
    newSkipped.map(ReviewWarning.SkippedBlock(_)) ++
      newNonScala.map(ReviewWarning.NonScalaCode(_)) ++
      vanished.collect {
        case block: SkillBlock.Compiled => ReviewWarning.VanishedCompiled(block)
        case block: SkillBlock.Unmarked => ReviewWarning.VanishedGrandfathered(block)
      }
