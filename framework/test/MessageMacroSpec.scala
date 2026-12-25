package marcel.test

import marcel.i18n.MessageMacro
import marcel.i18n.MessageMacro.SpliceOwner
import munit.FunSuite

/** The EAGER-FIELD rule: the one check that is about WHERE a call sits rather than what it says.
  *
  * Everything else the declaration and use macros refuse lives in `CopyMacroSpec`. This rule is
  * client-only — `I18n.current` is the English source until the Tyrian shell installs the fetched
  * catalog, so a field evaluated when its owner is CONSTRUCTED freezes that English forever — and
  * it is tested as the pure decision it is, over a described owner chain rather than through
  * `compileErrors`: on the Scala.js side a macro that reports an error inside `compileErrors` makes
  * Zinc fail to hash the enclosing suite, which fails the whole build.
  */
class MessageMacroSpec extends FunSuite:

  //
  // Client-only: `I18n.current` is the English source until the Tyrian shell installs the fetched
  // catalog, so a field evaluated when its owner is CONSTRUCTED freezes that English forever.
  //
  // Tested as the pure decision it is, over a described owner chain, rather than through
  // `compileErrors`: on the Scala.js side a macro that reports an error inside `compileErrors`
  // makes Zinc fail to hash the enclosing suite ("Failed to find name hashes for ..."), which
  // fails the whole build — so the client entry points cannot be exercised that way at all.

  test("a val of an object or class is what freezes, and the rule names it"):
    assertEquals(
      MessageMacro.eagerFieldOf(
        List(
          SpliceOwner.Synthesized,
          SpliceOwner.Field("title", isClassMember = true),
          SpliceOwner.Container
        )
      ),
      Some("title")
    )

  test("a def is fine — it runs when it is called"):
    assertEquals(
      MessageMacro.eagerFieldOf(
        List(SpliceOwner.Synthesized, SpliceOwner.Method, SpliceOwner.Container)
      ),
      None
    )

  test("a lambda inside a field is fine: the method it becomes stops the walk"):
    assertEquals(
      MessageMacro.eagerFieldOf(
        List(
          SpliceOwner.Synthesized,
          SpliceOwner.Method,
          SpliceOwner.Field("render", isClassMember = true),
          SpliceOwner.Container
        )
      ),
      None
    )

  test("a val inside a method is evaluated on every call, so it is fine"):
    assertEquals(
      MessageMacro.eagerFieldOf(
        List(
          SpliceOwner.Synthesized,
          SpliceOwner.Field("local", isClassMember = false),
          SpliceOwner.Method,
          SpliceOwner.Container
        )
      ),
      None
    )

  /** The `<local Foo>` dummy owns a class body's STATEMENTS, and a by-name argument is typed under
    * it — `test("…") { t("…") }`, a lazily-built UI node. Treating it as a field would flag every
    * one of those.
    */
  test("a synthesized owner is skipped rather than judged"):
    assertEquals(
      MessageMacro.eagerFieldOf(List(SpliceOwner.Synthesized, SpliceOwner.Container)),
      None
    )

  test("an empty chain decides nothing"):
    assertEquals(MessageMacro.eagerFieldOf(Nil), None)

  test("a write-constraint rejection reads as accept/reject"):
    val errors = compileErrors("""
      import marcel.rules.WriteConstraint
      import marcel.i18n.Message
      val taken = app.Copy.slotTaken
      val rejected: Option[Message] = WriteConstraint.reject(taken)
      val conditional: Option[Message] = WriteConstraint.rejectWhen(true)(Message(taken))
      val inverted: Option[Message] = WriteConstraint.rejectUnless(true)(Message(taken))
      val fine: Option[Message] = WriteConstraint.accept
    """)
    assertEquals(errors, "")
