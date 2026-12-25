import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.security.MessageDigest
import scala.jdk.CollectionConverters.*
import scala.meta.*

object ScalaComplexity:
  private val MaximumCyclomaticComplexity = 10
  private val MaximumCognitiveComplexity = 15
  private val BaselinePath = Paths.get("scripts/scala-complexity-baseline.txt")
  private val ExcludedPathFragments =
    List("/test/", "/scripts/", "Macro.scala", "WorkflowMacros.scala", "UrlStringLiteral.scala")
  private val ComplexityAllowancePattern = ".*complexity-allow:\\s+\\S.*".r

  final case class Complexity(cyclomatic: Int, cognitive: Int)
  final case class MethodComplexity(
      path: String,
      name: String,
      bodyHash: String,
      complexity: Complexity,
      line: Int
  ):
    def baselineKey: String = s"$path:$name:$bodyHash"

  def measure(source: String): List[MethodComplexity] =
    val input = Input.VirtualFile("<input>", source)
    dialects
      .Scala3(input)
      .parse[Source]
      .fold(error => throw IllegalArgumentException(error.message), measureTree("<input>", _))

  private def measureTree(path: String, source: Source): List[MethodComplexity] =
    source.collect { case definition: Defn.Def =>
      // ScalaMeta cannot re-print Scala 3 modifiers; preserve source slices.
      val bodySyntax = definition.body.pos.text
      MethodComplexity(
        path = path,
        name = definition.name.value,
        bodyHash = sha256(bodySyntax),
        complexity = Complexity(cyclomatic(definition.body), cognitive(definition.body, 0)),
        line = definition.name.pos.startLine + 1
      )
    }

  private def cyclomatic(tree: Tree): Int =
    1 + decisionCount(tree)

  private def decisionCount(tree: Tree): Int =
    tree match
      case _: Defn.Def => 0
      case _: Term.If | _: Term.While | _: Term.Do | _: Term.For | _: Term.ForYield =>
        1 + tree.children.map(decisionCount).sum
      case Term.Try(_, catchCases, _) =>
        catchCases.size + tree.children.map(decisionCount).sum
      case Term.Match(_, cases) =>
        math.max(0, cases.size - 1) + tree.children.map(decisionCount).sum
      case Term.ApplyInfix(_, operation, _, _)
          if operation.value == "&&" || operation.value == "||" =>
        1 + tree.children.map(decisionCount).sum
      case _ => tree.children.map(decisionCount).sum

  private def cognitive(tree: Tree, nesting: Int): Int =
    tree match
      case _: Defn.Def => 0
      case condition: Term.If =>
        val elseNesting = condition.elsep match
          case _: Term.If => nesting
          case _ => nesting + 1
        1 + nesting + cognitive(condition.cond, nesting) + cognitive(
          condition.thenp,
          nesting + 1
        ) + cognitive(condition.elsep, elseNesting)
      case _: Term.While | _: Term.Do | _: Term.For | _: Term.ForYield =>
        1 + nesting + tree.children.map(cognitive(_, nesting + 1)).sum
      case Term.Try(expression, catchCases, finallyExpression) =>
        val catchCost = if catchCases.isEmpty then 0 else 1 + nesting
        catchCost + cognitive(expression, nesting) + catchCases
          .map(cognitive(_, nesting + 1))
          .sum + finallyExpression.map(cognitive(_, nesting)).getOrElse(0)
      case Term.Match(expression, cases) =>
        cognitive(expression, nesting) + cases.map(cognitive(_, nesting + 1)).sum
      case Term.ApplyInfix(_, operation, _, _)
          if operation.value == "&&" || operation.value == "||" =>
        1 + tree.children.map(cognitive(_, nesting)).sum
      case _ => tree.children.map(cognitive(_, nesting)).sum

  private def sha256(value: String): String =
    MessageDigest
      .getInstance("SHA-256")
      .digest(value.getBytes(StandardCharsets.UTF_8))
      .map("%02x".format(_))
      .mkString

  private def productionScalaFiles(sourceRoots: List[String]): List[Path] =
    sourceRoots.flatMap { sourceRoot =>
      Files
        .walk(Paths.get(sourceRoot))
        .iterator
        .asScala
        .filter(path => path.toString.endsWith(".scala"))
        .filterNot(path => ExcludedPathFragments.exists(path.toString.contains))
        .toList
    }

  private def methodsAboveThreshold(sourceRoots: List[String]): List[MethodComplexity] =
    productionScalaFiles(sourceRoots)
      .flatMap { path =>
        val source = Files.readString(path)
        val relativePath = path.toString
        val parsed = dialects.Scala3(Input.VirtualFile(relativePath, source)).parse[Source]
        parsed.fold(
          error => throw IllegalArgumentException(error.message),
          measureTree(relativePath, _)
        )
      }
      .filter { method =>
        method.complexity.cyclomatic > MaximumCyclomaticComplexity || method.complexity.cognitive > MaximumCognitiveComplexity
      }

  private def baselineEntries(): Set[String] =
    if !Files.exists(BaselinePath) then Set.empty
    else
      Files.readAllLines(BaselinePath).asScala.filterNot(_.startsWith("#")).filter(_.nonEmpty).toSet

  private def printBaseline(sourceRoots: List[String]): Unit =
    methodsAboveThreshold(sourceRoots)
      .sortBy(method => (method.path, method.line, method.name))
      .foreach(method => println(method.baselineKey))

  private def check(sourceRoots: List[String]): Unit =
    val baseline = baselineEntries()
    val highComplexityMethods = methodsAboveThreshold(sourceRoots)
    val explicitlyAllowed = highComplexityMethods.filter(hasComplexityAllowance)
    explicitlyAllowed.foreach { method =>
      Console.err.println(
        s"${method.path}:${method.line}: complexity-allow exception for ${method.name}"
      )
    }
    val violations = highComplexityMethods.filterNot(method =>
      baseline.contains(method.baselineKey) || hasComplexityAllowance(method)
    )
    if violations.nonEmpty then
      violations.foreach { method =>
        val metrics = method.complexity
        Console.err.println(
          s"${method.path}:${method.line}: ${method.name} has cyclomatic complexity ${metrics.cyclomatic} (max $MaximumCyclomaticComplexity) and cognitive complexity ${metrics.cognitive} (max $MaximumCognitiveComplexity). Refactor the decision model, or record a documented exception in the baseline."
        )
      }
      sys.exit(1)

  private def hasComplexityAllowance(method: MethodComplexity): Boolean =
    val sourceLines = Files.readAllLines(Paths.get(method.path)).asScala
    val definitionLineIndex = method.line - 1
    sourceLines
      .slice(math.max(0, definitionLineIndex - 2), definitionLineIndex + 1)
      .exists(line => ComplexityAllowancePattern.matches(line))

  private def selfTest(): Unit =
    val simple = measure(
      "def simple(value: Int): Int = if value > 0 then value else 0"
    ).head.complexity
    assertEquals(simple, Complexity(cyclomatic = 2, cognitive = 1))
    val nested = measure(
      "def nested(a: Boolean, b: Boolean): Int = if a then if b then 1 else 2 else 3"
    ).head.complexity
    assertEquals(nested, Complexity(cyclomatic = 3, cognitive = 3))
    val boolean = measure("def boolean(a: Boolean, b: Boolean): Boolean = a && b").head.complexity
    assertEquals(boolean, Complexity(cyclomatic = 2, cognitive = 1))

  private def assertEquals[A](actual: A, expected: A): Unit =
    if actual != expected then throw AssertionError(s"expected $expected, got $actual")

  @main def checkScalaComplexity(arguments: String*): Unit =
    arguments.toList match
      case List("--self-test") => selfTest()
      case "--print-baseline" :: sourceRoots if sourceRoots.nonEmpty => printBaseline(sourceRoots)
      case "--check" :: sourceRoots if sourceRoots.nonEmpty => check(sourceRoots)
      case _ =>
        Console.err.println(
          "Usage: ScalaComplexity.scala --self-test | (--print-baseline | --check) <source root>..."
        )
        sys.exit(2)
