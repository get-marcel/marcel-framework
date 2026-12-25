package marcel.cli.drift

import cats.data.NonEmptySet
import io.circe.Json
import io.circe.syntax.*
import marcel.cli.contract.model.*
import marcel.cli.inspection.inventory.*
import marcel.cli.report.*
import munit.FunSuite

class DriftDiagnosticSpec extends FunSuite:
  private val source = SourceLocation("shared/Entities.scala", 7)

  test("missing names the declaration and points at scaffold") {
    val diagnostic = DriftDiagnostic.missing(DriftCode.MissingEntityDeclaration, "p.ref", "Task")
    assertEquals(
      (diagnostic.code, diagnostic.path, diagnostic.message, diagnostic.source),
      (DriftCode.MissingEntityDeclaration, "p.ref", "missing Scala declaration: Task", None)
    )
    assert(diagnostic.hint.exists(_.startsWith("Run marcel app scaffold")), diagnostic)
  }

  test("mismatch carries both sides of the divergence and the source") {
    val diagnostic = DriftDiagnostic.mismatch(
      DriftCode.ParameterTypeMismatch,
      "p",
      "differs",
      Divergence.of(expected = "Long", actual = List("Int")),
      source
    )
    assertEquals(
      diagnostic,
      Diagnostic(
        DriftCode.ParameterTypeMismatch,
        "p",
        "differs",
        expected = Some(Json.fromString("Long")),
        actual = Some(List("Int").asJson),
        source = Some(source)
      )
    )
  }

  private val adminScope: ActualAccess =
    ActualAccess.Scoped(NonEmptySet.of("admin-scope"), ScopeMode.All)

  private def accessMismatch(
      found: ActualAccess,
      expected: ActualAccess = adminScope,
      site: AccessSite = AccessSite.UseCase
  ): Option[Diagnostic] =
    DriftDiagnostic.accessMismatch(site, "p.access", "differs", expected, found, source)

  private def mismatchOf(
      found: ActualAccess,
      hint: Option[String],
      expected: ActualAccess = adminScope,
      code: DriftCode = DriftCode.AccessMismatch
  ): Option[Diagnostic] =
    Some(
      Diagnostic(
        code,
        "p.access",
        "differs",
        hint = hint,
        expected = Some(expected.asJson),
        actual = Some(found.asJson),
        source = Some(source)
      )
    )

  test("accessMismatch is none when the found access is the contract's") {
    assertEquals(accessMismatch(adminScope), None)
  }

  test("accessMismatch carries both sides, with a hint for an unreadable scope") {
    assertEquals(accessMismatch(ActualAccess.Public), mismatchOf(ActualAccess.Public, None))
    assertEquals(
      accessMismatch(ActualAccess.UnreadableScope),
      mismatchOf(
        ActualAccess.UnreadableScope,
        Some(
          "The scope builder receives a computed scope the CLI cannot read; pass the AppScope " +
            "enum cases directly so the scopes can be compared."
        )
      )
    )
  }

  test("a custom rule against literal access hints to declare custom access or use the builder") {
    val customHint =
      "The CLI reads this access rule as custom: only public, authenticated, a scope builder, " +
        "or an .or of requireScope/requireAnyScope written directly as the access expression " +
        "reads exactly; a named val, or a helper that is not transparent inline, reads as " +
        "custom. A statement other than an import before the rule, or a return inside it, " +
        "also reads as custom. If the rule is intended as written, declare custom access in " +
        "the contract with a rule describing who may call it; otherwise write the builder " +
        "the contract declares directly."
    List(ActualAccess.Public, ActualAccess.Authenticated, adminScope).foreach(expected =>
      assertEquals(
        accessMismatch(ActualAccess.Custom, expected),
        mismatchOf(ActualAccess.Custom, Some(customHint), expected)
      )
    )
    assertEquals(accessMismatch(ActualAccess.Custom, ActualAccess.Custom), None)
  }

  test("a custom transition rule hints to move the rule to a driving use case's command") {
    val transitionHint =
      "The CLI reads this transition's access as custom: only public, authenticated, a scope " +
        "builder, or an .or of requireScope/requireAnyScope written directly as the access " +
        "expression reads exactly; a named val, or a helper that is not transparent inline, " +
        "reads as custom. A statement other than an import before the rule, or a return " +
        "inside it, also reads as custom. A transition no use case drives may declare only " +
        "the builder the contract declares, so write it directly. If the rule is intended " +
        "as written, " +
        "declare a transition effect for this edge on the use case that moves this state, " +
        "give its command custom access, and drop the access from the Scala transition."
    assertEquals(
      accessMismatch(ActualAccess.Custom, site = AccessSite.UnownedTransition),
      mismatchOf(
        ActualAccess.Custom,
        Some(transitionHint),
        code = DriftCode.LifecycleAccessMismatch
      )
    )
  }

  test("an unreadable scope gets no hint when the contract expects no scopes") {
    List(
      ActualAccess.Public,
      ActualAccess.Authenticated,
      ActualAccess.Custom
    ).foreach(expected =>
      assertEquals(
        accessMismatch(ActualAccess.UnreadableScope, expected),
        mismatchOf(ActualAccess.UnreadableScope, None, expected)
      )
    )
  }
