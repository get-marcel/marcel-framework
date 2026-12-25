package marcel.cli.scaffold

import marcel.cli.inspection.inventory.*
import scala.annotation.tailrec

private[cli] object ScaffoldSourceEditor:
  def removeLine(source: String, declaration: String): String =
    val lines = split(source)
    val index = lines.indexWhere(_.trim == declaration)
    if index < 0 then source else join(lines.patch(index, Nil, 1), source)

  def insertMember(
      source: String,
      declaration: ActualDeclaration,
      memberSource: String
  ): String =
    val lines = split(source)
    declarationBounds(lines, currentLine(source, declaration)) match
      case None => source
      case Some(bounds) =>
        val header = lines(bounds.headerEnd)
        val withColon =
          if header.trim.endsWith(":") then lines
          else lines.updated(bounds.headerEnd, header.stripTrailing + ":")
        val indent = " " * (bounds.indent + 2)
        val memberLines =
          memberSource.linesIterator
            .map(line => if line.isEmpty then line else indent + line)
            .toVector
        join(withColon.patch(bounds.bodyEnd, Vector("") ++ memberLines, 0), source)

  def insertEnumCases(
      source: String,
      declaration: ActualDeclaration,
      cases: List[String]
  ): String =
    val missing = cases.filterNot(declaration.enumCases.toSet)
    if missing.isEmpty then source
    else
      val lines = split(source)
      declarationBounds(lines, currentLine(source, declaration)) match
        case None => source
        case Some(bounds) =>
          val indent = " " * (bounds.indent + 2)
          join(
            lines.patch(bounds.bodyEnd, Vector(s"${indent}case ${missing.mkString(", ")}"), 0),
            source
          )

  def containsIdentifier(source: String, identifier: String): Boolean =
    Iterator
      .iterate(source.indexOf(identifier))(index =>
        if index < 0 then -1 else source.indexOf(identifier, index + identifier.length)
      )
      .takeWhile(_ >= 0)
      .exists { index =>
        val before = index == 0 || !isIdentifierPart(source(index - 1))
        val end = index + identifier.length
        val after = end == source.length || !isIdentifierPart(source(end))
        before && after
      }

  // Earlier edits in this run may have moved the declaration off its TASTy line.
  private def currentLine(source: String, declaration: ActualDeclaration): Int =
    SourceEdit.declarationLine(source, declaration).getOrElse(declaration.source.line)

  private final case class DeclarationBounds(
      headerEnd: Int,
      bodyEnd: Int,
      indent: Int
  )

  private def declarationBounds(
      lines: Vector[String],
      sourceLine: Int
  ): Option[DeclarationBounds] =
    val start = sourceLine - 1
    Option.when(start >= 0 && start < lines.length) {
      val baseIndent = indentation(lines(start))
      val headerEnd = findHeaderEnd(lines, start, baseIndent)
      val bodyEnd = (headerEnd + 1 until lines.length)
        .find(index => isOutsideDeclarationBody(lines(index), baseIndent))
        .getOrElse(lines.length)
      DeclarationBounds(headerEnd, bodyEnd, baseIndent)
    }

  /** Tracks bracket depth so multiline signatures are scanned as one header. */
  private final case class HeaderLine(index: Int, roundDepth: Int, squareDepth: Int):
    def isOutsideBrackets: Boolean = roundDepth == 0 && squareDepth == 0

    def extendedWith(nextIndex: Int, line: String): HeaderLine =
      HeaderLine(
        nextIndex,
        roundDepth + bracketDelta(line, '(', ')'),
        squareDepth + bracketDelta(line, '[', ']')
      )

  /** Find the complete multiline header before inserting a body colon. */
  private def findHeaderEnd(lines: Vector[String], start: Int, baseIndent: Int): Int =
    @tailrec
    def scan(header: HeaderLine): Int =
      val next = header.index + 1
      if header.isOutsideBrackets && isHeaderEnd(lines(header.index)) then header.index
      else if next >= lines.length || !continuesHeader(header, lines(next), baseIndent) then
        header.index
      else scan(header.extendedWith(next, lines(next)))

    scan(HeaderLine(start, 0, 0).extendedWith(start, lines(start)))

  /** Open brackets continue; otherwise require deeper indentation. */
  private def continuesHeader(header: HeaderLine, nextLine: String, baseIndent: Int): Boolean =
    !header.isOutsideBrackets || (nextLine.trim.nonEmpty && indentation(nextLine) > baseIndent)

  private def isHeaderEnd(line: String): Boolean =
    val trimmed = line.trim
    trimmed.endsWith(":") || trimmed.endsWith("{") || trimmed.contains(" derives ")

  /** Blank lines do not end a declaration body. */
  private def isOutsideDeclarationBody(line: String, baseIndent: Int): Boolean =
    line.trim.nonEmpty && indentation(line) <= baseIndent

  private def bracketDelta(line: String, open: Char, close: Char): Int =
    line.count(_ == open) - line.count(_ == close)

  private def indentation(line: String): Int = line.takeWhile(_ == ' ').length

  private def isIdentifierPart(character: Char): Boolean =
    character.isLetterOrDigit || character == '_'

  private def split(source: String): Vector[String] =
    source.stripSuffix("\n").split("\n", -1).toVector

  private def join(lines: Vector[String], original: String): String =
    lines.mkString("\n") + Option.when(original.endsWith("\n"))("\n").getOrElse("")
