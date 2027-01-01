package marcel.test

import marcel.codec.*
import marcel.core.*
import marcel.effects.Clock
import marcel.forms.*
import marcel.i18n.TestMessages
import marcel.page.*
import marcel.policy.*
import marcel.read.*
import munit.FunSuite

class FieldRefusalsSpec extends FunSuite:

  final case class AddStop(city: String, days: Int) derives MarcelCodec

  object AddStopCommand extends CommandSpec[Any, Unit, AddStop, Unit]:
    def access: AccessRule[Any, Unit, AddStop, Unit] = AccessRule.public[Any, AddStop]
    def validate(args: AddStop, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: AddStop, db: TypedDb[Any]): List[EventDraft] = Nil

  private type Form = CommandFormHandle[Any, Unit, AddStop]

  private def unshown(form: Form, drawings: Int = 1)(draw: Form => Any): List[
    FieldRefusals.Unshown
  ] =
    var reported = List.empty[FieldRefusals.Unshown]
    val deliver: List[FieldRefusals.Unshown] => Unit = found => reported ++= found
    FieldRefusals.listen(deliver)
    try
      (1 to drawings).foreach(_ =>
        val _ = FieldRefusals.pass(form.fieldRefusal.toList)(draw(form))
      )
    finally FieldRefusals.unlisten(deliver)
    reported

  private def expected(fields: Set[String], isUnexplained: Boolean) =
    List(FieldRefusals.Unshown(AddStopCommand.name, fields, isUnexplained))

  private val empty: Form = AddStopCommand.form
  private def invalid: Form = empty.submit._1

  test("an invalid submit the page shows nothing of is unexplained, and told once"):
    assertEquals(
      unshown(invalid, drawings = 3)(_ => ()),
      expected(Set("city", "days"), isUnexplained = true)
    )

  test("a page that shows one of the errors explains the refusal, and the other is still told"):
    assertEquals(
      unshown(invalid)(_.errorsOf(_.city)),
      expected(Set("days"), isUnexplained = false)
    )

  test("a page that reads every error shows them all"):
    assertEquals(unshown(invalid)(_.errors), Nil)

  test("an error read outside a drawing is not shown"):
    val refused = invalid
    val _ = refused.errors
    assertEquals(unshown(refused)(_ => ()).map(_.fields), List(Set("city", "days")))

  test("a second invalid submit is told again"):
    val refused = invalid
    val again = refused.submit._1
    assertEquals(unshown(refused)(_ => ()).size, 1)
    assertEquals(unshown(again)(_ => ()).size, 1)

  test("a server refusal counts its field errors, and a form error needs none"):
    val filled: Form = empty.setDraft("city", "Rome").setDraft("days", "2")
    val (sent, _) = filled.submit
    val reqId = sent.lastReqId.get
    val message = TestMessages.text("No")
    val forField = sent.reject(reqId, List(OperationError.Field("guide", "NO_GUIDE", message)))
    val forForm = sent.reject(reqId, List(OperationError.Form("CLOSED", message)))
    assertEquals(unshown(forField)(_ => ()), expected(Set("guide"), isUnexplained = true))
    assertEquals(unshown(forForm)(_ => ()), Nil)

  test("a form nobody submitted has no refusal"):
    assertEquals(unshown(empty)(_ => ()), Nil)
