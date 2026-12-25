package skillblocks

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

@main def runSkillBlocks(arguments: String*): Unit =
  Command.parse(arguments.toList) match
    case None =>
      System.err.println(Command.usage)
      sys.exit(2)
    case Some(command) =>
      run(command).left.foreach { message =>
        System.err.println(message)
        sys.exit(1)
      }

private val generatedMarkdownDirectory = Paths.get("ui-kit", "references")

private val baseRemedy =
  "This splitter refuses the base revision. Land the skill fix in its own PR " +
    "before the splitter change that refuses it."

private def run(command: Command): Either[String, Unit] = command match
  case Command.Split(skillsDirectory, outputDirectory) =>
    loadBlocks(skillsDirectory, displayPathOf(skillsDirectory), None)
      .map(writeCompiledBlocks(_, outputDirectory))
  case Command.PrintBaseline(skillsDirectory) =>
    loadBlocks(skillsDirectory, displayPathOf(skillsDirectory), None).map(blocks =>
      Ratchet.baselineOf(blocks).foreach(entry => println(entry.render))
    )
  case Command.Check(skillsDirectory, baselineFile, base) =>
    for
      headBlocks <- loadBlocks(skillsDirectory, displayPathOf(skillsDirectory), None)
      baseline <- loadBaseline(baselineFile)
      baseBlocks <- base.fold(Right(None))(baseRevision =>
        loadBlocks(
          baseRevision.skillsDirectory,
          file => s"base revision ${baseRevision.label}: ${displayPathOf(skillsDirectory)(file)}",
          Some(baseRemedy)
        ).map(Some(_))
      )
      _ <- reportOf(
        Ratchet.evaluate(RatchetRevision(headBlocks, baseline), baseBlocks),
        skillsDirectory,
        baselineFile
      )
    yield println(s"unmarked skill blocks respect the baseline (${baseline.size} tracked)")

private def displayPathOf(skillsDirectory: Path)(file: SkillFile): String =
  skillsDirectory.resolve(file.display).toString

private def reportOf(
    report: RatchetReport,
    skillsDirectory: Path,
    baselineFile: Path
): Either[String, Unit] =
  val locations = SkillLocations(displayPathOf(skillsDirectory), baselineFile.toString)
  report.warnings.foreach(warning => println(warning.describeForReviewer(locations)))
  Either.cond(
    report.violations.isEmpty,
    (),
    report.violations
      .map(violation => "ERROR: " + violation.describeForSkillAuthor(locations))
      .mkString("\n")
  )

private def loadBaseline(baselineFile: Path): Either[String, List[BaselineEntry]] =
  readFile(baselineFile).flatMap(text =>
    BaselineEntry
      .parseAll(text.linesIterator.toList)
      .left
      .map(error => s"$baselineFile: not a baseline entry: '${error.line}'")
  )

private def readFile(file: Path): Either[String, String] =
  Try(Files.readString(file, StandardCharsets.UTF_8)).toEither.left.map(_ => s"cannot read $file")

private def skillFilesIn(skillsDirectory: Path): List[SkillFile] =
  Using
    .resource(Files.walk(skillsDirectory))(
      _.iterator.asScala
        .filter(Files.isRegularFile(_))
        .map(skillsDirectory.relativize)
        .filter(relative =>
          relative.getFileName.toString.endsWith(".md") && relative.getNameCount >= 2 &&
            !relative.startsWith(generatedMarkdownDirectory)
        )
        .map(relative =>
          SkillFile(
            SkillName(relative.getName(0).toString),
            relative.subpath(1, relative.getNameCount).iterator.asScala.mkString("/")
          )
        )
        .toList
    )
    .sortBy(_.display)

private def loadBlocks(
    skillsDirectory: Path,
    describeFile: SkillFile => String,
    splitFailureRemedy: Option[String]
): Either[String, List[SkillBlock]] =
  val skillFiles = skillFilesIn(skillsDirectory)
  if skillFiles.isEmpty then Left(s"no skill markdown files under $skillsDirectory")
  else
    firstFailureOrAll(skillFiles) { skillFile =>
      readFile(skillsDirectory.resolve(skillFile.display)).flatMap(markdown =>
        SkillBlocks
          .split(skillFile, markdown)
          .left
          .map(error =>
            s"${describeFile(skillFile)}:${error.lineNumber}: ${error.describeForSkillAuthor}" +
              splitFailureRemedy.fold("")("\n       " + _)
          )
      )
    }.map(_.flatten)

private def writeCompiledBlocks(blocks: List[SkillBlock], outputDirectory: Path): Unit =
  val output = Files.createDirectories(outputDirectory)
  val rows = blocks
    .collect { case block: SkillBlock.Compiled => block }
    .groupBy(_.skill)
    .toList
    .sortBy(_._1.value)
    .flatMap { (_, skillBlocks) =>
      skillBlocks.zipWithIndex.map { (block, position) =>
        val blockFile = output.resolve(BlockManifest.fileName(block, position + 1))
        Files.writeString(blockFile, block.body, StandardCharsets.UTF_8)
        BlockManifest.row(block, blockFile)
      }
    }
  Files.writeString(
    output.resolve("blocks.tsv"),
    rows.map(_ + "\n").mkString,
    StandardCharsets.UTF_8
  )

private def firstFailureOrAll[A, B](items: List[A])(
    step: A => Either[String, B]
): Either[String, List[B]] =
  items.foldRight(Right(Nil): Either[String, List[B]])((item, results) =>
    step(item).flatMap(result => results.map(result :: _))
  )
