package skillblocks

import java.nio.charset.StandardCharsets
import java.nio.file.Path
import java.security.MessageDigest

enum CompilePlatform(val label: String):
  case Jvm extends CompilePlatform("jvm")
  case Js extends CompilePlatform("js")

enum BlockShape(val label: String):
  case WholeFile extends BlockShape("file")
  case Fragment extends BlockShape("fragment")

final case class SkipReason private (text: String)

object SkipReason:
  def parse(raw: String): Option[SkipReason] =
    Option(raw.trim).filter(_.nonEmpty).map(SkipReason(_))

final case class SkillName(value: String)

final case class BodyHash private (value: String)

object BodyHash:
  private val hexDigitCount = 64

  def of(body: String): BodyHash =
    BodyHash(
      MessageDigest
        .getInstance("SHA-256")
        .digest(body.getBytes(StandardCharsets.UTF_8))
        .map(byte => "%02x".format(byte))
        .mkString
    )

  def parse(text: String): Option[BodyHash] =
    Option.when(
      text.length == hexDigitCount && text.forall(character =>
        character.isDigit || ('a' to 'f').contains(character)
      )
    )(BodyHash(text))

final case class SkillFile(skill: SkillName, pathInSkill: String):
  def display: String = s"${skill.value}/$pathInSkill"

object SkillFile:
  def parse(text: String): Option[SkillFile] =
    text.split("/", 2) match
      case Array(skill, pathInSkill) if skill.nonEmpty && pathInSkill.nonEmpty =>
        Some(SkillFile(SkillName(skill), pathInSkill))
      case _ => None

sealed trait SkillBlock:
  def file: SkillFile
  def lineNumber: Int
  def body: String

  final def skill: SkillName = file.skill
  final def bodyHash: BodyHash = BodyHash.of(body)

object SkillBlock:
  final case class Compiled(
      file: SkillFile,
      lineNumber: Int,
      platform: CompilePlatform,
      body: String
  ) extends SkillBlock:
    def shape: BlockShape =
      if body.linesIterator.exists(_.startsWith("package ")) then BlockShape.WholeFile
      else BlockShape.Fragment

  final case class Unmarked(file: SkillFile, lineNumber: Int, body: String) extends SkillBlock

  final case class Skipped(file: SkillFile, lineNumber: Int, reason: SkipReason, body: String)
      extends SkillBlock

  final case class Other(file: SkillFile, lineNumber: Int, body: String) extends SkillBlock

object BlockManifest:
  def fileName(block: SkillBlock.Compiled, position: Int): String =
    s"${block.skill.value}_${position}_${block.platform.label}.scala"

  def row(block: SkillBlock.Compiled, blockFile: Path): String =
    List(
      block.skill.value,
      block.platform.label,
      block.shape.label,
      blockFile.toAbsolutePath.toString
    ).mkString("\t")
