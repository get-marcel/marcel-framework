package marcel.cli.drift

import io.circe.{Encoder, Json}
import io.circe.syntax.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*

private[cli] final case class Divergence(expected: Json, actual: Json)

private[cli] object Divergence:
  def of[E: Encoder, A: Encoder](expected: E, actual: A): Divergence =
    Divergence(expected.asJson, actual.asJson)

/** Where compared access is declared, each with its code and remedy. */
private[cli] enum AccessSite(val code: DriftCode):
  case UseCase extends AccessSite(DriftCode.AccessMismatch)
  case UnownedTransition extends AccessSite(DriftCode.LifecycleAccessMismatch)

private[cli] object DriftDiagnostic:

  /** None on a match; hints how to reach the contract's access. */
  def accessMismatch(
      site: AccessSite,
      path: String,
      message: String,
      expected: ActualAccess,
      found: ActualAccess,
      source: SourceLocation
  ): Option[Diagnostic] =
    Option.when(found != expected)(
      mismatch(
        site.code,
        path,
        message,
        Divergence.of(expected = expected, actual = found),
        source,
        hint = accessMismatchHint(site, expected, found)
      )
    )

  private val exactlyReadAccess =
    "only public, authenticated, a scope builder, or an .or of requireScope/requireAnyScope " +
      "written directly as the access expression reads exactly; a named val, or a helper " +
      "that is not transparent inline, reads as custom. A statement other than an import " +
      "before the rule, or a return inside it, also reads as custom."

  private def customAccessHint(site: AccessSite): String = site match
    case AccessSite.UseCase =>
      s"The CLI reads this access rule as custom: $exactlyReadAccess If the rule is intended " +
        "as written, declare custom access in the contract with a rule describing who may " +
        "call it; otherwise write the builder the contract declares directly."
    case AccessSite.UnownedTransition =>
      s"The CLI reads this transition's access as custom: $exactlyReadAccess A transition no " +
        "use case drives may declare only the builder the contract declares, so write it " +
        "directly. If the rule is intended as written, declare a transition effect for this " +
        "edge on the use case that moves this state, give its command custom access, and drop " +
        "the access from the Scala transition."

  private def accessMismatchHint(
      site: AccessSite,
      expected: ActualAccess,
      found: ActualAccess
  ): Option[String] =
    (expected, found) match
      case (_: ActualAccess.Scoped, ActualAccess.UnreadableScope) =>
        Some(
          "The scope builder receives a computed scope the CLI cannot read; pass the AppScope " +
            "enum cases directly so the scopes can be compared."
        )
      case (
            ActualAccess.Public | ActualAccess.Authenticated | _: ActualAccess.Scoped,
            ActualAccess.Custom
          ) =>
        Some(customAccessHint(site))
      case _ => None

  def missing(code: DriftCode, path: String, ref: String): Diagnostic =
    Diagnostic(
      code,
      path,
      s"missing Scala declaration: $ref",
      hint = Some(
        "Run marcel app scaffold; exact entity/CRUD shapes are activated and other supported declarations remain pending."
      )
    )

  def mismatch(
      code: DriftCode,
      path: String,
      message: String,
      divergence: Divergence,
      source: SourceLocation,
      hint: Option[String] = None
  ): Diagnostic =
    Diagnostic(
      code,
      path,
      message,
      hint = hint,
      expected = Some(divergence.expected),
      actual = Some(divergence.actual),
      source = Some(source)
    )
