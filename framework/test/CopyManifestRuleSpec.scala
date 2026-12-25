package marcel.test

import marcel.i18n.CopyMacro
import marcel.i18n.CopyMacro.{ListedReference, ManifestArguments, ManifestMember, ManifestProblem}
import munit.FunSuite

/** What makes an object a copy manifest, case by case.
  *
  * `CopyCatalog.complete[Schema](...)` may only be written in `app.Copy`, so its negative cases
  * cannot be `compileErrors` snippets — a snippet is never at that address. The decision is
  * therefore a pure function over (what the object declares, what the call lists), and this is that
  * function's spec: every rejection has a case here.
  */
class CopyManifestRuleSpec extends FunSuite:

  private def problems(
      members: List[ManifestMember],
      listed: String*
  ): List[ManifestProblem] =
    CopyMacro.manifestProblems(
      members,
      ManifestArguments.Written(listed.toList.map(ListedReference.Field(_)))
    )

  private val manifest = ManifestMember.Manifest("definitions")

  test("an empty manifest is a manifest — a brand-new app says nothing yet"):
    assertEquals(problems(List(manifest)), Nil)

  test("definitions declared, listed once each, manifest last: nothing to report"):
    assertEquals(
      problems(
        List(
          ManifestMember.Definition("signIn"),
          ManifestMember.Definition("greeting"),
          manifest
        ),
        "signIn",
        "greeting"
      ),
      Nil
    )

  test("a definition the call does not list is rejected, and the fix is named"):
    val found = problems(List(ManifestMember.Definition("greeting"), manifest))
    assertEquals(found, List(ManifestProblem.Unlisted("greeting")))
    assert(found.head.render("app.Copy").contains("app.Copy.greeting is not listed"))

  test("a definition listed twice is rejected"):
    assertEquals(
      problems(List(ManifestMember.Definition("signIn"), manifest), "signIn", "signIn"),
      List(ManifestProblem.ListedTwice("signIn", 2))
    )

  /** The `def hidden = copy("…")` case: a method is not a field, so it is invisible to anything
    * that enumerates fields — and it would carry English no manifest lists.
    */
  test("a def is not a definition, whatever it returns"):
    assertEquals(
      problems(List(ManifestMember.Foreign("hidden", "a def"), manifest)),
      List(ManifestProblem.NotADefinition("hidden", "a def"))
    )

  test("unrelated state is rejected — its initializer runs when the manifest is read"):
    assertEquals(
      problems(
        List(ManifestMember.Foreign("counter", "a val that is not a copy definition"), manifest)
      ),
      List(ManifestProblem.NotADefinition("counter", "a val that is not a copy definition"))
    )
    assertEquals(
      problems(List(ManifestMember.Foreign("Nested", "an object"), manifest)),
      List(ManifestProblem.NotADefinition("Nested", "an object"))
    )
    assertEquals(
      problems(List(ManifestMember.Foreign("Alias", "a type"), manifest)),
      List(ManifestProblem.NotADefinition("Alias", "a type"))
    )

  test("a lazy val and a var are rejected: a manifest does not depend on when it is read"):
    assertEquals(
      problems(List(ManifestMember.LazyDefinition("greeting"), manifest)),
      List(ManifestProblem.Lazy("greeting"))
    )
    assertEquals(
      problems(List(ManifestMember.MutableDefinition("greeting"), manifest)),
      List(ManifestProblem.Mutable("greeting"))
    )

  test("an anonymous given has no name to register, so it is rejected"):
    val found =
      problems(List(ManifestMember.AnonymousDefinition("given_EnumCopy_Currency"), manifest))
    assertEquals(found, List(ManifestProblem.Anonymous("given_EnumCopy_Currency")))
    assert(found.head.render("app.Copy").contains("anonymous"))

  test("the manifest field has one name, and it is the last member"):
    assertEquals(
      problems(List(ManifestMember.Manifest("catalog"))),
      List(ManifestProblem.MisnamedManifest("catalog"))
    )
    assertEquals(
      problems(List(manifest, ManifestMember.Definition("signIn")), "signIn"),
      List(ManifestProblem.ManifestNotLast("signIn"))
    )

  test("a definition declared in another object cannot be registered here"):
    assertEquals(
      CopyMacro.manifestProblems(
        List(manifest),
        ManifestArguments.Written(List(ListedReference.Foreign("signIn", "other.Copy")))
      ),
      List(ManifestProblem.ListedForeign("signIn", "other.Copy"))
    )

  test("a member that is not a field cannot be registered"):
    assertEquals(
      CopyMacro.manifestProblems(
        List(manifest),
        ManifestArguments.Written(List(ListedReference.NotAField("greeting")))
      ),
      List(ManifestProblem.ListedNotAField("greeting"))
    )

  test("an arbitrary expression has no field name, so it cannot be registered"):
    assertEquals(
      CopyMacro.manifestProblems(
        List(manifest),
        ManifestArguments.Written(List(ListedReference.Computed))
      ),
      List(ManifestProblem.ListedExpression)
    )

  test("a splatted sequence cannot be checked at all"):
    assertEquals(
      CopyMacro.manifestProblems(List(manifest), ManifestArguments.Splatted),
      List(ManifestProblem.SplattedArguments)
    )

  /** Order matters: what the object DECLARES is reported before what the call lists, because a
    * `def` beside the definitions explains a following "not listed" and not the other way round.
    */
  test("declaration problems are reported before registration ones"):
    assertEquals(
      problems(
        List(
          ManifestMember.Foreign("hidden", "a def"),
          ManifestMember.Definition("greeting"),
          manifest
        )
      ).map(_.render("app.Copy").take(20)),
      List(
        ManifestProblem.NotADefinition("hidden", "a def").render("app.Copy").take(20),
        ManifestProblem.Unlisted("greeting").render("app.Copy").take(20)
      )
    )

  /** The framework closes its own manifest with the same rule, so every diagnostic has to name the
    * object it is about rather than assume `app.Copy`.
    */
  test("every problem about a member names the object it belongs to"):
    val owner = "marcel.i18n.FrameworkCopy"
    val aboutAMember = List(
      ManifestProblem.NotADefinition("hidden", "a def"),
      ManifestProblem.Mutable("greeting"),
      ManifestProblem.Lazy("greeting"),
      ManifestProblem.Anonymous("given_EnumCopy_Currency"),
      ManifestProblem.ManifestNotLast("signIn"),
      ManifestProblem.Unlisted("greeting"),
      ManifestProblem.ListedTwice("greeting", 2),
      ManifestProblem.ListedNotAField("greeting"),
      ManifestProblem.ListedForeign("signIn", "other.Copy"),
      ManifestProblem.ListedExpression
    ).map(_.render(owner))
    assertEquals(aboutAMember.filterNot(_.contains(owner)), Nil)

  /** The two that are about the CALL rather than a member: naming the object would add nothing to
    * an error already reported at that object's own `CopyCatalog.complete(...)`.
    */
  test("the problems about the call itself still say what to do"):
    assert(
      ManifestProblem.MisnamedManifest("catalog").render("app.Copy").contains("`definitions`"),
      ManifestProblem.MisnamedManifest("catalog").render("app.Copy")
    )
    assert(
      ManifestProblem.SplattedArguments.render("app.Copy").contains("one per line"),
      ManifestProblem.SplattedArguments.render("app.Copy")
    )
