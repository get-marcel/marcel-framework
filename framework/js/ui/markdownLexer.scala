package marcel.ui

import io.circe.parser.decode

import scala.annotation.tailrec
import scala.collection.mutable
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*
import scala.scalajs.js.annotation.JSGlobal

private[ui] enum MarkdownParse:
  case Parsed(blocks: List[MarkdownBlock])
  case LibraryMissing

private[ui] object MarkedLexer:
  private val MaximumCachedSources = 256

  // Mutable LRU: view re-runs on every Msg; re-lexing is the hot path.
  private val blocksBySource = mutable.LinkedHashMap.empty[String, List[MarkdownBlock]]

  def parse(source: String): MarkdownParse =
    if js.typeOf(js.Dynamic.global.marked) == "undefined" then MarkdownParse.LibraryMissing
    else
      val blocks = blocksBySource.remove(source).getOrElse(lex(source))
      blocksBySource.update(source, blocks)
      if blocksBySource.size > MaximumCachedSources then
        val _ = blocksBySource.remove(blocksBySource.head._1)
      MarkdownParse.Parsed(blocks)

  private def lex(source: String): List[MarkdownBlock] =
    decode[List[MarkdownBlock]](js.JSON.stringify(new Marked(mathExtension).lexer(source))) match
      case Right(blocks) => blocks
      case Left(failure) =>
        throw IllegalStateException(s"marked tokens do not decode: ${failure.getMessage}")

  @js.native
  @JSGlobal("marked.Marked")
  private class Marked(@scala.annotation.unused extension: js.Object) extends js.Object:
    def lexer(source: String): js.Array[js.Object] = js.native

  private val mathExtension: js.Object =
    js.Dynamic.literal(
      extensions = js.Array(
        mathTokenizer("mathblock", "block", MathDelimiters.blockStart, MathDelimiters.blockAt),
        mathTokenizer("mathspan", "inline", MathDelimiters.inlineStart, MathDelimiters.inlineAt)
      )
    )

  private def mathTokenizer(
      tokenType: String,
      level: String,
      startOf: String => Option[Int],
      matchAt: String => Option[MathMatch]
  ): js.Object =
    val start: js.Function1[String, js.UndefOr[Int]] = source => startOf(source).orUndefined
    val tokenizer: js.Function1[String, js.UndefOr[js.Object]] = source =>
      matchAt(source).map { found =>
        js.Dynamic.literal(
          `type` = tokenType,
          raw = found.raw,
          latex = found.latex,
          isDisplay = found.isDisplay
        ): js.Object
      }.orUndefined
    js.Dynamic.literal(name = tokenType, level = level, start = start, tokenizer = tokenizer)

private final case class MathMatch(raw: String, latex: String, isDisplay: Boolean)

private object MathDelimiters:
  private val BlockDelimiters = List("$$" -> "$$", "\\[" -> "\\]")
  private val EnclosedInline =
    List(("$$", "$$", true), ("\\(", "\\)", false), ("\\[", "\\]", true))
  private val MaximumLineIndent = 3

  def blockAt(source: String): Option[MathMatch] =
    val indent = source.takeWhile(_ == ' ').length
    Option
      .when(indent <= MaximumLineIndent)(source.drop(indent))
      .flatMap(line =>
        BlockDelimiters
          .collectFirst {
            case (opening, closing) if line.startsWith(opening) => (opening, closing)
          }
          .flatMap((opening, closing) => displayBlock(line, opening, closing))
      )
      .map(found => found.copy(raw = source.take(indent) + found.raw))

  // Line 0 is the paragraph marked is cutting, never a block start.
  def blockStart(source: String): Option[Int] =
    lineStarts(source).find(index => blockAt(source.substring(index)).isDefined)

  def inlineAt(source: String): Option[MathMatch] =
    EnclosedInline.find((opening, _, _) => source.startsWith(opening)) match
      case Some((opening, closing, isDisplay)) => enclosed(source, opening, closing, isDisplay)
      case None => Option.when(source.startsWith("$"))(source).flatMap(dollarSpan)

  def inlineStart(source: String): Option[Int] =
    ("$" :: EnclosedInline.map(_._1)).map(source.indexOf).filter(_ >= 0).minOption

  private def displayBlock(line: String, opening: String, closing: String): Option[MathMatch] =
    val closingIndex = line.indexOf(closing, opening.length)
    Option.when(closingIndex >= 0)(closingIndex).flatMap { closingIndex =>
      val latex = line.substring(opening.length, closingIndex).trim
      val end = closingIndex + closing.length
      val restOfLine = line.substring(end).takeWhile(_ != '\n')
      Option.when(
        latex.nonEmpty && restOfLine.isBlank && !latex.linesIterator.exists(_.isBlank)
      )(MathMatch(line.take(end + restOfLine.length + 1), latex, isDisplay = true))
    }

  private def enclosed(
      source: String,
      opening: String,
      closing: String,
      isDisplay: Boolean
  ): Option[MathMatch] =
    val closingIndex = source.indexOf(closing, opening.length)
    Option
      .when(closingIndex >= 0)(source.substring(opening.length, closingIndex).trim)
      .filter(_.nonEmpty)
      .map(latex => MathMatch(source.take(closingIndex + closing.length), latex, isDisplay))

  private def dollarSpan(source: String): Option[MathMatch] =
    val opensMath = source.lift(1).exists(next => !next.isWhitespace)
    nextUnescapedDollar(source, 1)
      .filter(closingIndex => opensMath && closesMath(source, closingIndex))
      .map(closingIndex =>
        MathMatch(
          source.take(closingIndex + 1),
          source.substring(1, closingIndex),
          isDisplay = false
        )
      )

  private def closesMath(source: String, dollarIndex: Int): Boolean =
    !source(dollarIndex - 1).isWhitespace && !source.lift(dollarIndex + 1).exists(_.isDigit)

  @tailrec
  private def nextUnescapedDollar(source: String, from: Int): Option[Int] =
    source.indexOf('$', from) match
      case -1 => None
      case index if source(index - 1) == '\\' => nextUnescapedDollar(source, index + 1)
      case index => Some(index)

  private def lineStarts(source: String): Iterator[Int] =
    Iterator
      .iterate(source.indexOf('\n'))(index => source.indexOf('\n', index + 1))
      .takeWhile(_ >= 0)
      .map(_ + 1)
      .filter(_ < source.length)
