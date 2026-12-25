package skillblocks

import org.commonmark.node.{
  Block,
  BlockQuote,
  Document,
  FencedCodeBlock,
  HtmlBlock,
  IndentedCodeBlock,
  ListBlock,
  ListItem,
  Node
}
import org.commonmark.parser.{IncludeSourceSpans, Parser}
import scala.jdk.CollectionConverters.*

enum SplitProblem:
  case UnsupportedScalaFence(language: String)
  case MarkerWithoutScalaFence
  case TwoMarkersInARow
  case SkipWithoutReason
  case UnknownMarker
  case UnclosedFence
  case IndentedScalaFence
  case UnrecognizedScalaFence

final case class SplitError(lineNumber: Int, problem: SplitProblem):
  def describeForSkillAuthor: String = problem match
    case SplitProblem.UnsupportedScalaFence(language) =>
      s"unsupported Scala fence language '$language'; write scala"
    case SplitProblem.MarkerWithoutScalaFence =>
      "compile-check marker is not followed by a scala fence"
    case SplitProblem.TwoMarkersInARow =>
      "two compile-check markers without a scala fence between"
    case SplitProblem.SkipWithoutReason =>
      "compile-check-skip needs a reason: <!-- compile-check-skip: why -->"
    case SplitProblem.UnknownMarker =>
      "unknown compile-check marker; use <!-- compile-check -->, " +
        "<!-- compile-check-js --> or <!-- compile-check-skip: why -->"
    case SplitProblem.UnclosedFence => "unclosed code fence"
    case SplitProblem.IndentedScalaFence =>
      "a scala fence indented 4+ columns past its container is code, not a fence; unindent it"
    case SplitProblem.UnrecognizedScalaFence =>
      "a line that looks like a scala fence was not read as one; write it as a plain fence"

object SkillBlocks:

  private val parser = Parser.builder().includeSourceSpans(IncludeSourceSpans.BLOCKS).build()

  def split(file: SkillFile, markdown: String): Either[SplitError, List[SkillBlock]] =
    val leafBlocks = leafBlocksOf(parser.parse(markdown))
    val unreadFence = unreadFenceLine(markdown, leafBlocks)
    blocksOf(file, leafBlocks) match
      case Left(error) => Left(unreadFence.filter(_.lineNumber < error.lineNumber).getOrElse(error))
      case Right(blocks) => unreadFence.toLeft(blocks)

  private enum Marker:
    case Compile(platform: CompilePlatform)
    case Skip(reason: SkipReason)

  private final case class ArmedMarker(marker: Marker, lineNumber: Int)

  private enum LeafOutcome:
    case Armed(marker: ArmedMarker)
    case Emitted(block: SkillBlock)
    case NoBlock

  private enum FenceLanguage:
    case Scala, Other

  private def leafBlocksOf(node: Node): List[Block] = node match
    case _: Document | _: BlockQuote | _: ListBlock | _: ListItem =>
      childrenOf(node).flatMap(leafBlocksOf)
    case block: Block => List(block)
    case _ => Nil

  private def childrenOf(node: Node): List[Node] =
    Iterator
      .iterate(Option(node.getFirstChild))(_.flatMap(child => Option(child.getNext)))
      .takeWhile(_.isDefined)
      .flatten
      .toList

  private def sourceLinesOf(block: Block): List[Int] =
    block.getSourceSpans.asScala.toList.map(_.getLineIndex + 1)

  private def lineNumberOf(block: Block): Int =
    sourceLinesOf(block).headOption.getOrElse(
      throw IllegalStateException("commonmark returned a block without a source span")
    )

  private def blocksOf(
      file: SkillFile,
      leafBlocks: List[Block]
  ): Either[SplitError, List[SkillBlock]] =
    val initial: Either[SplitError, (Option[ArmedMarker], List[SkillBlock])] = Right((None, Nil))
    leafBlocks
      .foldLeft(initial) { (state, leafBlock) =>
        state.flatMap { (armedMarker, reversedBlocks) =>
          readLeaf(file, leafBlock, armedMarker).map {
            case LeafOutcome.Armed(marker) => (Some(marker), reversedBlocks)
            case LeafOutcome.Emitted(block) => (None, block :: reversedBlocks)
            case LeafOutcome.NoBlock => (None, reversedBlocks)
          }
        }
      }
      .flatMap {
        case (Some(armedMarker), _) =>
          Left(SplitError(armedMarker.lineNumber, SplitProblem.MarkerWithoutScalaFence))
        case (None, reversedBlocks) => Right(reversedBlocks.reverse)
      }

  private def readLeaf(
      file: SkillFile,
      leafBlock: Block,
      armedMarker: Option[ArmedMarker]
  ): Either[SplitError, LeafOutcome] =
    val lineNumber = lineNumberOf(leafBlock)
    def problem(kind: SplitProblem) = Left(SplitError(lineNumber, kind))
    def emit(block: SkillBlock) = Right(LeafOutcome.Emitted(block))
    def emitOther(body: String) = emit(SkillBlock.Other(file, lineNumber, body))
    leafBlock match
      case html: HtmlBlock =>
        val literal = html.getLiteral
        readMarker(literal.linesIterator.nextOption().getOrElse("").trim) match
          case Some(Left(markerProblem)) => problem(markerProblem)
          case Some(Right(_)) if armedMarker.isDefined => problem(SplitProblem.TwoMarkersInARow)
          case Some(Right(marker)) => Right(LeafOutcome.Armed(ArmedMarker(marker, lineNumber)))
          case None if armedMarker.isDefined => problem(SplitProblem.MarkerWithoutScalaFence)
          case None if hasCodeTag(literal) => emitOther(literal)
          case None => Right(LeafOutcome.NoBlock)
      case fence: FencedCodeBlock =>
        languageOf(fence.getInfo) match
          case Left(fenceProblem) => problem(fenceProblem)
          case Right(FenceLanguage.Other) if armedMarker.isDefined =>
            problem(SplitProblem.MarkerWithoutScalaFence)
          case Right(_) if Option(fence.getClosingFenceLength).isEmpty =>
            problem(SplitProblem.UnclosedFence)
          case Right(FenceLanguage.Other) => emitOther(fence.getLiteral)
          case Right(FenceLanguage.Scala) =>
            emit(scalaBlockOf(file, armedMarker.map(_.marker), lineNumber, fence.getLiteral))
      case code: IndentedCodeBlock =>
        if code.getLiteral.linesIterator.exists(isScalaFenceLike) then
          problem(SplitProblem.IndentedScalaFence)
        else if armedMarker.isDefined then problem(SplitProblem.MarkerWithoutScalaFence)
        else emitOther(code.getLiteral)
      case _ if armedMarker.isDefined => problem(SplitProblem.MarkerWithoutScalaFence)
      case _ => Right(LeafOutcome.NoBlock)

  private def scalaBlockOf(
      file: SkillFile,
      marker: Option[Marker],
      lineNumber: Int,
      body: String
  ): SkillBlock = marker match
    case Some(Marker.Compile(platform)) => SkillBlock.Compiled(file, lineNumber, platform, body)
    case Some(Marker.Skip(reason)) => SkillBlock.Skipped(file, lineNumber, reason, body)
    case None => SkillBlock.Unmarked(file, lineNumber, body)

  private def hasCodeTag(htmlLiteral: String): Boolean =
    val lowercased = htmlLiteral.toLowerCase
    lowercased.contains("<pre") || lowercased.contains("<code")

  private val skipMarkerPrefix = "<!-- compile-check-skip: "
  private val markerSuffix = " -->"

  private def readMarker(content: String): Option[Either[SplitProblem, Marker]] =
    if content.startsWith("<!-- compile-check-skip") then Some(readSkipMarker(content))
    else if isCompileCheckComment(content) then Some(readCompileMarker(content))
    else None

  private def isCompileCheckComment(content: String): Boolean =
    content.startsWith("<!--") && content.stripPrefix("<!--").trim.startsWith("compile-check")

  private def readSkipMarker(content: String): Either[SplitProblem, Marker] =
    Option
      .when(
        content.startsWith(skipMarkerPrefix) && content.endsWith(markerSuffix) &&
          content.length >= skipMarkerPrefix.length + markerSuffix.length
      )(content.slice(skipMarkerPrefix.length, content.length - markerSuffix.length))
      .flatMap(SkipReason.parse)
      .map(Marker.Skip(_))
      .toRight(SplitProblem.SkipWithoutReason)

  private def readCompileMarker(content: String): Either[SplitProblem, Marker] =
    val markerName =
      Option.when(content.startsWith("<!-- compile-check") && content.endsWith(markerSuffix))(
        content.stripPrefix("<!-- ").stripSuffix(markerSuffix).takeWhile(_ != ':')
      )
    markerName match
      case Some("compile-check") => Right(Marker.Compile(CompilePlatform.Jvm))
      case Some("compile-check-js") => Right(Marker.Compile(CompilePlatform.Js))
      case _ => Left(SplitProblem.UnknownMarker)

  private def unreadFenceLine(markdown: String, leafBlocks: List[Block]): Option[SplitError] =
    val codeLines = leafBlocks.flatMap {
      case code @ (_: FencedCodeBlock | _: IndentedCodeBlock) => sourceLinesOf(code)
      case _ => Nil
    }.toSet
    markdown.linesIterator.zipWithIndex.collectFirst {
      case (line, index) if !codeLines.contains(index + 1) && isScalaFenceLike(line) =>
        SplitError(index + 1, SplitProblem.UnrecognizedScalaFence)
    }

  private def isScalaFenceLike(line: String): Boolean =
    val afterPrefix = line.dropWhile(character =>
      character.isWhitespace || ">-*+.)".contains(character) || character.isDigit
    )
    afterPrefix.headOption.filter(character => character == '`' || character == '~').exists {
      fenceCharacter =>
        afterPrefix.dropWhile(_ == fenceCharacter).trim.toLowerCase.startsWith("scala") &&
        afterPrefix.takeWhile(_ == fenceCharacter).length >= 3
    }

  private val unsupportedScalaAliases = Set("sc", "dotty")

  private def languageOf(info: String): Either[SplitProblem, FenceLanguage] =
    val language = info.split("\\s+").headOption.getOrElse("").toLowerCase
    if language == "scala" then Right(FenceLanguage.Scala)
    else if language.startsWith("scala") || unsupportedScalaAliases.contains(language) then
      Left(SplitProblem.UnsupportedScalaFence(language))
    else Right(FenceLanguage.Other)
