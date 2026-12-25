// Keep this outside marcel to test app-facing visibility.
package apptest

import munit.FunSuite

import scala.compiletime.testing.typeCheckErrors

class MessageClosureSpec extends FunSuite:

  private val messageMismatch = "None of the overloaded alternatives"

  test("control: a message from a declared definition typechecks"):
    val errors = typeCheckErrors(
      """marcel.core.OperationError.Form("X", marcel.i18n.Message(app.Copy.slotTaken))"""
    )
    assertEquals(errors.map(_.message), Nil)

  test("no refusal constructor takes a free-form sentence"):
    assertRejected(
      typeCheckErrors("""marcel.core.OperationError.Form("X", "free sentence")"""),
      messageMismatch
    )
    assertRejected(
      typeCheckErrors("""marcel.core.OperationError.Field("f", "X", "free sentence")"""),
      messageMismatch
    )
    assertRejected(
      typeCheckErrors(
        """marcel.core.OperationError.Reference(marcel.core.EntityName("e"), marcel.core.Ref("r"), "X", "free")"""
      ),
      messageMismatch
    )
    assertRejected(
      typeCheckErrors("""marcel.core.OperationError.Permission("X", "free sentence")"""),
      messageMismatch
    )
    assertRejected(
      typeCheckErrors("""marcel.core.OperationError.Conflict(None, "X", "free sentence")"""),
      messageMismatch
    )
    assertRejected(
      typeCheckErrors(
        """marcel.forms.ValidationError.Form(marcel.forms.ValidationCode.InvalidForm, "free")"""
      ),
      messageMismatch
    )
    assertRejected(
      typeCheckErrors(
        """marcel.forms.ValidationError.Field("f", marcel.forms.ValidationCode.InvalidForm, "free")"""
      ),
      messageMismatch
    )

  test("a message cannot be built or copied from a source string"):
    assertRejected(
      typeCheckErrors("""marcel.i18n.Message.Text("free sentence")"""),
      "does not take parameters"
    )
    assertRejected(
      typeCheckErrors("""new marcel.i18n.Message.Text("free sentence")"""),
      "cannot be accessed"
    )
    assertRejected(
      typeCheckErrors("""marcel.i18n.Message.Plural(2L, "one", "{n} others")"""),
      "does not take parameters"
    )
    assertRejected(
      typeCheckErrors(
        """(marcel.i18n.Message(app.Copy.slotTaken): @unchecked) match { case text: marcel.i18n.Message.Text => text.copy(source = "free") }"""
      ),
      "cannot be accessed"
    )

  test("a copy definition cannot be built from a source string"):
    assertRejected(
      typeCheckErrors(
        """marcel.i18n.CopyText.of[EmptyTuple, String]("free sentence", None, Nil)"""
      ),
      "cannot be accessed"
    )

  test("the stored-message decoder is not reachable"):
    assertRejected(
      typeCheckErrors(
        """marcel.i18n.Message.decodeStoredField(io.circe.Json.fromString("free sentence").hcursor)"""
      ),
      "cannot be accessed"
    )

  test("a validation code needs declared copy"):
    assertRejected(
      typeCheckErrors("""marcel.forms.ValidationCode.fromServer("FREE_SENTENCE")"""),
      "cannot be accessed"
    )

  private def assertRejected(
      errors: List[scala.compiletime.testing.Error],
      expected: String
  ): Unit =
    assert(errors.exists(_.message.contains(expected)), errors.map(_.message).mkString("\n"))
