package skillblocks

import java.nio.file.{Path, Paths}

enum Command:
  case Split(skillsDirectory: Path, outputDirectory: Path)
  case PrintBaseline(skillsDirectory: Path)
  case Check(skillsDirectory: Path, baselineFile: Path, base: Option[BaseRevision])

final case class BaseRevision(label: String, skillsDirectory: Path)

object Command:
  val usage: String =
    """usage: skillblocks split <skills-dir> <output-dir>
      |       skillblocks print-baseline <skills-dir>
      |       skillblocks check <skills-dir> <baseline-file> [<base-label> <base-skills-dir>]""".stripMargin

  def parse(arguments: List[String]): Option[Command] = arguments match
    case List("split", skillsDirectory, outputDirectory) =>
      Some(Split(Paths.get(skillsDirectory), Paths.get(outputDirectory)))
    case List("print-baseline", skillsDirectory) =>
      Some(PrintBaseline(Paths.get(skillsDirectory)))
    case List("check", skillsDirectory, baselineFile) =>
      Some(Check(Paths.get(skillsDirectory), Paths.get(baselineFile), None))
    case List("check", skillsDirectory, baselineFile, baseLabel, baseSkills) =>
      val base = BaseRevision(baseLabel, Paths.get(baseSkills))
      Some(Check(Paths.get(skillsDirectory), Paths.get(baselineFile), Some(base)))
    case _ => None
