package marcel.views

import io.circe.Decoder
import io.circe.parser.decode

import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.ConcurrentHashMap
import scala.annotation.tailrec
import scala.collection.immutable.ListMap
import scala.util.Using
import scala.util.matching.Regex

/** Keeps the last of the Tailwind classes that set the same thing, as `tailwind-merge` does in the
  * browser. Its class groups are the browser's own, which `framework/vendor/ui-runtime` writes.
  */
private[marcel] final class ClassMerge(groups: List[ClassMerge.Group]):
  import ClassMerge.*

  private val byId: Map[String, Group] = groups.map(group => group.id -> group).toMap

  private val root: Node = groups.foldLeft(Node.empty)((node, group) =>
    group.definitions.foldLeft(node)(_.withDefinition(_, group.id))
  )

  def apply(classes: String): String =
    val (kept, _) = classes.trim
      .split("\\s+")
      .foldRight((List.empty[String], Set.empty[Claim])) { case (name, (kept, claimed)) =>
        val parsed = ParsedClass.of(name)
        groupOf(parsed) match
          case None => (name :: kept, claimed)
          case Some((groupId, hasPostfix)) =>
            val claim = Claim(parsed.scope, groupId)
            if claimed(claim) then (kept, claimed)
            else (name :: kept, claimed + claim ++ conflicts(groupId, hasPostfix, parsed.scope))
      }
    kept.mkString(" ")

  private def conflicts(groupId: String, hasPostfix: Boolean, scope: String): List[Claim] =
    byId
      .get(groupId)
      .toList
      .flatMap(group => group.conflicts ++ (if hasPostfix then group.postfixConflicts else Nil))
      .map(Claim(scope, _))

  private def groupOf(parsed: ParsedClass): Option[(String, Boolean)] =
    val withoutPostfix = parsed.postfixAt.flatMap(at => groupOf(parsed.base.take(at)))
    withoutPostfix.map(_ -> true).orElse(groupOf(parsed.base).map(_ -> false))

  private def groupOf(name: String): Option[String] =
    // A negative value such as `-inset-1` starts with an empty part.
    val parts = name.split("-", -1).toList match
      case "" :: rest if rest.nonEmpty => rest
      case all => all
    root
      .groupOf(parts)
      .orElse(name match
        case ArbitraryProperty(property) => Some(s"arbitrary..$property")
        case _ => None)

private[marcel] object ClassMerge:
  /** Browsers and the server read the same groups, from the framework's Tailwind theme. */
  val framework: String => String =
    val merge = ClassMerge(frameworkGroups)
    // Component classes come from source, so few differ between renders.
    val merged = ConcurrentHashMap[String, String]()
    classes =>
      Option(merged.get(classes)).getOrElse {
        val result = merge(classes)
        if merged.size < MaxCached then
          val _ = merged.put(classes, result)
        result
      }

  private val MaxCached = 5000

  private[views] final case class Group(
      id: String,
      definitions: List[Definition],
      conflicts: List[String],
      postfixConflicts: List[String]
  ) derives Decoder

  private[views] enum Definition:
    case Part(part: String)
    case Matching(validator: Validator)
    case Under(prefix: String, definitions: List[Definition])

  private[views] object Definition:
    given Decoder[Definition] = Decoder.instance(cursor =>
      cursor
        .get[String]("part")
        .map(Part(_))
        .orElse(cursor.get[Validator]("validator").map(Matching(_)))
        .orElse(
          for
            prefix <- cursor.get[String]("prefix")
            definitions <- cursor.get[List[Definition]]("definitions")
          yield Under(prefix, definitions)
        )
    )

  private[views] def groupsFrom(json: String): List[Group] =
    decode[List[Group]](json).fold(
      failure => throw IllegalStateException(s"class groups do not decode: $failure"),
      identity
    )

  private def frameworkGroups: List[Group] =
    val resource = "/marcel-ui/class-groups.json"
    val stream = Option(getClass.getResourceAsStream(resource))
      .getOrElse(throw IllegalStateException(s"missing framework resource $resource"))
    groupsFrom(Using.resource(stream)(in => String(in.readAllBytes(), UTF_8)))

  /** A group already set for one combination of variants and importance. */
  private final case class Claim(scope: String, groupId: String)

  private final case class Node(
      next: ListMap[String, Node],
      validators: Vector[(Validator, String)],
      groupId: Option[String]
  ):
    def withDefinition(definition: Definition, group: String): Node = definition match
      case Definition.Part("") => copy(groupId = Some(group))
      case Definition.Part(part) => at(partsOf(part))(_.copy(groupId = Some(group)))
      case Definition.Matching(validator) => copy(validators = validators :+ (validator -> group))
      case Definition.Under(prefix, definitions) =>
        at(partsOf(prefix))(node => definitions.foldLeft(node)(_.withDefinition(_, group)))

    private def at(parts: List[String])(change: Node => Node): Node = parts match
      case Nil => change(this)
      case part :: rest =>
        copy(next = next.updated(part, next.getOrElse(part, Node.empty).at(rest)(change)))

    def groupOf(parts: List[String]): Option[String] = parts match
      case Nil => groupId
      case part :: rest =>
        next.get(part).flatMap(_.groupOf(rest)).orElse {
          val value = parts.mkString("-")
          validators.collectFirst { case (validator, group) if validator.accepts(value) => group }
        }

  private object Node:
    val empty: Node = Node(ListMap.empty, Vector.empty, None)

  private def partsOf(name: String): List[String] = name.split("-", -1).toList

  /** `hover:!p-2/3` is the base `p-2/3` in the scope `hover:!`. */
  private final case class ParsedClass(scope: String, base: String, postfixAt: Option[Int])

  private object ParsedClass:
    def of(name: String): ParsedClass =
      @tailrec
      def scan(
          index: Int,
          depth: Int,
          start: Int,
          variants: Vector[String],
          postfix: Option[Int]
      ): (Int, Vector[String], Option[Int]) =
        if index == name.length then (start, variants, postfix)
        else
          name(index) match
            case ':' if depth == 0 =>
              val variant = name.substring(start, index)
              scan(index + 1, depth, index + 1, variants :+ variant, postfix)
            case '/' if depth == 0 => scan(index + 1, depth, start, variants, Some(index))
            case '[' => scan(index + 1, depth + 1, start, variants, postfix)
            case ']' => scan(index + 1, depth - 1, start, variants, postfix)
            case _ => scan(index + 1, depth, start, variants, postfix)
      val (start, variants, postfix) = scan(0, 0, 0, Vector.empty, None)
      val rest = name.substring(start)
      val isImportant = rest.startsWith("!")
      ParsedClass(
        scope = sorted(variants).mkString(":") + (if isImportant then "!" else ""),
        base = if isImportant then rest.substring(1) else rest,
        postfixAt = postfix.filter(_ > start).map(_ - start)
      )

    // The order around an arbitrary variant changes what it selects.
    private def sorted(variants: Vector[String]): Vector[String] =
      val (done, open) = variants.foldLeft((Vector.empty[String], Vector.empty[String])) {
        case ((done, open), variant) =>
          if variant.startsWith("[") then ((done ++ open.sorted) :+ variant, Vector.empty)
          else (done, open :+ variant)
      }
      done ++ open.sorted

  private val ArbitraryProperty = """^\[([^:]+):.*\]$""".r

  /** The value tests that `tailwind-merge` names in its default configuration. */
  private[views] enum Validator(test: String => Boolean):
    def accepts(value: String): Boolean = test(value)

    case isAny extends Validator(_ => true)
    case isLength
        extends Validator(value =>
          isNumeric(value) || StringLengths(value) || Fraction.matches(value)
        )
    case isArbitraryLength extends Validator(isArbitrary(_, Set("length"), isLengthOnly))
    case isArbitraryNumber extends Validator(isArbitrary(_, Set("number"), isNumeric))
    case isArbitraryPosition extends Validator(isArbitrary(_, Set("position"), _ => false))
    case isArbitraryShadow extends Validator(isArbitrary(_, Set.empty, holds(Shadow, _)))
    case isArbitrarySize
        extends Validator(isArbitrary(_, Set("length", "size", "percentage"), _ => false))
    case isArbitraryImage extends Validator(isArbitrary(_, Set("image", "url"), holds(Image, _)))
    case isArbitraryValue extends Validator(isArbitrary(_, _ => true, _ => true))
    case isInteger extends Validator(value => numeric(value).exists(_.isWhole))
    case isNumber extends Validator(isNumeric)
    case isPercent extends Validator(value => value.endsWith("%") && isNumeric(value.dropRight(1)))
    case isTshirtSize extends Validator(TshirtSize.matches(_))

  private[views] object Validator:
    given Decoder[Validator] = Decoder.decodeString.emap(name =>
      Validator.values.find(_.toString == name).toRight(s"unknown validator $name")
    )

  private lazy val StringLengths = Set("px", "full", "screen")
  private lazy val Arbitrary = """(?i)^\[(?:([a-z-]+):)?(.+)\]$""".r
  private lazy val Fraction = """^\d+/\d+$""".r
  private lazy val TshirtSize = """^(\d+(\.\d+)?)?(xs|sm|md|lg|xl)$""".r
  private lazy val LengthUnit =
    ("""\d+(%|px|r?em|[sdl]?v([hwib]|min|max)|pt|pc|in|cm|mm|cap|ch|ex|r?lh|""" +
      """cq(w|h|i|b|min|max))|\b(calc|min|max|clamp)\(.+\)|^0$""").r
  private lazy val ColorFunction = """^(rgba?|hsla?|hwb|(ok)?(lab|lch))\(.+\)$""".r
  private lazy val Shadow =
    """^(inset_)?-?((\d+)?\.?(\d+)[a-z]+|0)_-?((\d+)?\.?(\d+)[a-z]+|0)""".r
  private lazy val Image =
    ("""^(url|image|image-set|cross-fade|element|""" +
      """(repeating-)?(linear|radial|conic)-gradient)\(.+\)$""").r

  private def holds(pattern: Regex, value: String): Boolean =
    pattern.findFirstIn(value).isDefined

  // Class names write plain decimals, so other JavaScript numerals do not matter.
  private def numeric(value: String): Option[BigDecimal] =
    Option.when(value.matches("""[+-]?(\d+\.?\d*|\.\d+)"""))(BigDecimal(value))

  private def isNumeric(value: String): Boolean = numeric(value).isDefined

  private def isLengthOnly(value: String): Boolean =
    holds(LengthUnit, value) && !ColorFunction.matches(value)

  private def isArbitrary(
      value: String,
      hasLabel: String => Boolean,
      isUnlabelled: String => Boolean
  ): Boolean = value match
    case Arbitrary(null, inner) => isUnlabelled(inner)
    case Arbitrary(label, _) => hasLabel(label)
    case _ => false
