package marcel.test

import munit.FunSuite
import org.htmlunit.cssparser.dom.CSSValueImpl.CSSValueType
import org.htmlunit.cssparser.dom.{CSSStyleRuleImpl, CSSValueImpl}
import org.htmlunit.cssparser.parser.LexicalUnit.LexicalUnitType
import org.htmlunit.cssparser.parser.condition.Condition.ConditionType
import org.htmlunit.cssparser.parser.selector.ElementSelector
import org.htmlunit.cssparser.parser.{CSSOMParser, InputSource, LexicalUnit}

import java.io.StringReader
import java.nio.file.{Files, Path, Paths}
import java.util.Locale
import scala.jdk.CollectionConverters.*

class ThemeContrastSpec extends FunSuite:

  private final case class Mode(theme: Option[String], isDark: Boolean):
    override def toString: String =
      s"${theme.getOrElse("default")} ${if isDark then "dark" else "light"}"

  private final case class Hsl(hue: Double, saturation: Double, lightness: Double)

  private final case class Rgb(red: Double, green: Double, blue: Double)

  private enum Surface:
    case Token(name: String)
    case Tint(name: String, over: String)

    override def toString: String = this match
      case Token(name) => name
      case Tint(name, over) => s"$name/10 over $over"

  private val tokenPairs: List[(String, String)] = List(
    "foreground" -> "background",
    "card-foreground" -> "card",
    "popover-foreground" -> "popover",
    "primary-foreground" -> "primary",
    "primary" -> "background",
    "primary" -> "card",
    "secondary-foreground" -> "secondary",
    "muted-foreground" -> "muted",
    "muted-foreground" -> "background",
    "muted-foreground" -> "card",
    "accent-foreground" -> "accent",
    "destructive-foreground" -> "destructive",
    "destructive" -> "background",
    "destructive" -> "card",
    "success-foreground" -> "success",
    "success" -> "background",
    "success" -> "card",
    "warning-foreground" -> "warning",
    "warning" -> "background",
    "warning" -> "card",
    "info-foreground" -> "info",
    "info" -> "background",
    "info" -> "card",
    "sidebar-foreground" -> "sidebar",
    "sidebar-primary-foreground" -> "sidebar-primary",
    "sidebar-accent-foreground" -> "sidebar-accent"
  )

  private val textPairs: List[(String, Surface)] =
    tokenPairs.map((text, surface) => text -> Surface.Token(surface)) ++
      (for
        status <- List("success", "warning", "info", "destructive")
        base <- List("background", "card")
      yield status -> Surface.Tint(status, base))

  private val skeleton: Path = Paths.get("framework/.skeleton").toAbsolutePath

  private def tokenBlocks(file: Path): List[(Mode, Map[String, CSSValueImpl])] =
    val sheet = CSSOMParser()
      .parseStyleSheet(InputSource(StringReader(Files.readString(file))), null)
    sheet.getCssRules.getRules.asScala.toList
      .collect:
        case rule: CSSStyleRuleImpl =>
          rule.getSelectors.asScala.toList.collect:
            case selector: ElementSelector =>
              val conditions = selector.getConditions.asScala.toList
              val mode = Mode(
                theme = conditions.collectFirst:
                  case condition
                      if condition.getConditionType == ConditionType.ATTRIBUTE_CONDITION &&
                        condition.getLocalName == "data-theme" =>
                    condition.getValue
                ,
                isDark = conditions.exists(condition =>
                  condition.getConditionType == ConditionType.CLASS_CONDITION &&
                    condition.getValue == "dark"
                )
              )
              val tokens = rule.getStyle.getProperties.asScala.toList
                .filter(_.getName.startsWith("--"))
                .map(property => property.getName.stripPrefix("--") -> property.getValue)
              mode -> tokens.toMap
      .flatten

  private val blocks =
    tokenBlocks(skeleton.resolve("app.css.src")) ++
      tokenBlocks(skeleton.resolve("web/theme-presets.css"))

  // `:root[data-theme]` outranks `.dark`, so a preset's light tokens win in dark.
  private def typeRoles(tokens: Map[String, CSSValueImpl]): Set[String] =
    tokens.keySet.collect:
      case s"text-$role" if !role.contains("--") => role

  private def tokens(mode: Mode): Map[String, CSSValueImpl] =
    val cascade = List(
      Mode(None, isDark = false),
      Mode(None, isDark = true),
      Mode(mode.theme, isDark = false),
      Mode(mode.theme, isDark = true)
    ).distinct.filter(scope => mode.isDark || !scope.isDark)
    cascade.flatMap(scope => blocks.filter(_._1 == scope).map(_._2)).foldLeft(Map.empty)(_ ++ _)

  private def hsl(value: CSSValueImpl, source: String): Hsl =
    val head = if value.getCssValueType == CSSValueType.CSS_VALUE_LIST then value.item(0) else value
    val units = head.getValue match
      case unit: LexicalUnit =>
        Iterator.iterate(unit)(_.getNextLexicalUnit).takeWhile(_ != null).toList
      case _ => Nil
    units.map(_.getLexicalUnitType) match
      case List(
            LexicalUnitType.REAL | LexicalUnitType.INTEGER,
            LexicalUnitType.PERCENTAGE,
            LexicalUnitType.PERCENTAGE
          ) =>
        val List(hue, saturation, lightness) = units.map(_.getDoubleValue): @unchecked
        Hsl(hue, saturation, lightness)
      case _ => fail(s"$source is not an HSL triple: ${value.getCssText}")

  private def rgb(color: Hsl): Rgb =
    val chroma = (1 - math.abs(2 * color.lightness / 100 - 1)) * color.saturation / 100
    def channel(offset: Double): Double =
      val k = (offset + color.hue / 30) % 12
      color.lightness / 100 - chroma / 2 * math.max(-1, math.min(math.min(k - 3, 9 - k), 1))
    Rgb(channel(0), channel(8), channel(4))

  // Browsers blend `bg-X/10` in gamma-encoded sRGB.
  private def composite(top: Rgb, alpha: Double, bottom: Rgb): Rgb =
    def mix(over: Double, under: Double) = alpha * over + (1 - alpha) * under
    Rgb(mix(top.red, bottom.red), mix(top.green, bottom.green), mix(top.blue, bottom.blue))

  private def relativeLuminance(color: Rgb): Double =
    def linear(value: Double): Double =
      if value <= 0.04045 then value / 12.92 else math.pow((value + 0.055) / 1.055, 2.4)
    0.2126 * linear(color.red) + 0.7152 * linear(color.green) + 0.0722 * linear(color.blue)

  private def contrast(foreground: Rgb, background: Rgb): Double =
    val luminances = List(relativeLuminance(foreground), relativeLuminance(background))
    (luminances.max + 0.05) / (luminances.min + 0.05)

  test("contrast follows WCAG 2.x relative luminance"):
    assertEqualsDouble(contrast(rgb(Hsl(0, 0, 0)), rgb(Hsl(0, 0, 100))), 21.0, 1e-9)
    assertEqualsDouble(contrast(rgb(Hsl(0, 0, 46.27)), rgb(Hsl(0, 0, 100))), 4.54, 0.01)
    assertEqualsDouble(contrast(rgb(Hsl(0, 100, 50)), rgb(Hsl(0, 0, 100))), 4.0, 0.01)
    val tint = composite(rgb(Hsl(0, 0, 0)), 0.1, rgb(Hsl(0, 0, 100)))
    assertEquals(tint, Rgb(0.9, 0.9, 0.9))

  test("every theme text pair reaches 4.5:1 in light and dark"):
    val themes = None :: blocks.flatMap(_._1.theme).distinct.map(Some(_))
    val failures =
      for
        theme <- themes
        isDark <- List(false, true)
        mode = Mode(theme, isDark)
        modeTokens = tokens(mode)
        (foreground, surface) <- textPairs
      yield
        def color(token: String): Option[Rgb] =
          modeTokens.get(token).map(value => rgb(hsl(value, s"$mode --$token")))
        val background = surface match
          case Surface.Token(name) => color(name)
          case Surface.Tint(name, over) =>
            color(name).zip(color(over)).map((tint, base) => composite(tint, 0.1, base))
        color(foreground).zip(background) match
          case Some((foregroundColor, backgroundColor)) =>
            val ratio = contrast(foregroundColor, backgroundColor)
            val shown = "%.2f:1".formatLocal(Locale.ROOT, ratio)
            Option.when(ratio < 4.5)(s"$mode: $foreground on $surface is $shown")
          case None => Some(s"$mode: $foreground on $surface has a missing token")
    assertEquals(failures.flatten.mkString("\n"), "")

  test("tailwind type roles equal the --text-<role> variables in :root"):
    val config = Files.readString(skeleton.resolve("tailwind.config.js"))
    val roles = """const typeRoles = \[([^\]]*)\]""".r
      .findFirstMatchIn(config)
      .map(found => """"([a-z]+)"""".r.findAllMatchIn(found.group(1)).map(_.group(1)).toSet)
      .getOrElse(fail("tailwind.config.js has no const typeRoles = [...]"))
    assertEquals(roles, typeRoles(tokens(Mode(None, isDark = false))))

  test("every type role is at least 12px and sets line height, weight and tracking"):
    val defaults = tokens(Mode(None, isDark = false))
    val roles = typeRoles(defaults)
    assert(roles.nonEmpty, "app.css.src defines no --text-<role> variable")
    val failures =
      for role <- roles.toList.sorted
      yield
        val missing = List("", "--line-height", "--font-weight", "--letter-spacing")
          .map(suffix => s"text-$role$suffix")
          .filterNot(defaults.contains)
        val pixels = defaults
          .get(s"text-$role")
          .map(_.getValue)
          .collect:
            case unit: LexicalUnit if unit.getLexicalUnitType == LexicalUnitType.REM =>
              unit.getDoubleValue * 16
            case unit: LexicalUnit if unit.getLexicalUnitType == LexicalUnitType.PIXEL =>
              unit.getDoubleValue
        Option
          .when(missing.nonEmpty)(s"$role is missing ${missing.mkString(", ")}")
          .orElse(Option.when(!pixels.exists(_ >= 12))(s"$role is not a size of at least 12px"))
    assertEquals(failures.flatten.mkString("\n"), "")

  // No JS parser on the test classpath, so a pattern locates the fallbacks.
  test("tailwind color fallbacks equal the default light theme"):
    val config = Files.readString(skeleton.resolve("tailwind.config.js"))
    val fallbacks = """hsl\(var\(--([a-z-]+), ([^)]+)\)""".r
      .findAllMatchIn(config)
      .map: found =>
        val source = s"tailwind fallback --${found.group(1)}"
        found.group(1) -> hsl(CSSOMParser().parsePropertyValue(found.group(2)), source)
      .toMap
    val defaults = tokens(Mode(None, isDark = false))
    assert(fallbacks.nonEmpty, "tailwind.config.js has no hsl(var(--token, fallback))")
    assertEquals(
      fallbacks,
      fallbacks.keys
        .map(token => token -> hsl(defaults(token), s"default light --$token"))
        .toMap
    )
