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

  private def unshown(form: Form, drawings: Int = 1)(
      draw: Form => Any
  ): List[(CommandName, Set[String], Boolean)] =
    unshownOf(form.fieldRefusal.toList, drawings)(draw(form))

  private def unshownOf(refusals: List[FieldRefusal], drawings: Int = 1)(
      draw: => Any
  ): List[(CommandName, Set[String], Boolean)] =
    var reported = List.empty[FieldRefusals.UnshownFields]
    val deliver: List[FieldRefusals.UnshownFields] => Unit = found => reported ++= found
    FieldRefusals.listen(deliver)
    try
      (1 to drawings).foreach(_ =>
        val _ = FieldRefusals.pass(refusals)(draw)
      )
    finally FieldRefusals.unlisten(deliver)
    reported.map(found => (found.refusal.command, found.fields, found.isNoneShown))

  private def expected(fields: Set[String], isNoneShown: Boolean) =
    List((AddStopCommand.name, fields, isNoneShown))

  private val empty: Form = AddStopCommand.form
  private def invalid: Form = empty.submit._1

  test("an invalid submit the page shows nothing of is unexplained, and told once"):
    assertEquals(
      unshown(invalid, drawings = 3)(_ => ()),
      expected(Set("city", "days"), isNoneShown = true)
    )

  test("a page that shows one of the errors explains the refusal, and the other is still told"):
    assertEquals(
      unshown(invalid)(_.errorsOf(_.city)),
      expected(Set("days"), isNoneShown = false)
    )

  test("a page that reads every error shows them all"):
    assertEquals(unshown(invalid)(_.errors), Nil)

  test("an error read outside a drawing is not shown"):
    val refused = invalid
    val _ = refused.errors
    assertEquals(unshown(refused)(_ => ()).map(_._2), List(Set("city", "days")))

  test("a later drawing that shows other fields is told apart from the first one"):
    val refused = invalid
    var found = List.empty[FieldRefusals.UnshownFields]
    val deliver: List[FieldRefusals.UnshownFields] => Unit = found ++= _
    FieldRefusals.listen(deliver)
    try
      List("city", "city", "days", "days").foreach(field =>
        FieldRefusals.pass(refused.fieldRefusal.toList)(refused.errorsOf(field))
      )
    finally FieldRefusals.unlisten(deliver)
    assertEquals(
      found.map(unshown => (unshown.fields, unshown.isFirstDrawing)),
      List((Set("days"), true), (Set("city"), false))
    )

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
    assertEquals(unshown(forField)(_ => ()), expected(Set("guide"), isNoneShown = true))
    assertEquals(unshown(forForm)(_ => ()), Nil)

  List[(String, Form => Form)](
    "reset" -> (_.reset),
    "cleared" -> (_.clearErrors),
    "given other errors" -> (_.withErrors(Nil))
  ).foreach { (change, changed) =>
    test(s"a refused form that is $change before it is drawn has no refusal"):
      assertEquals(unshown(changed(invalid))(_ => ()), Nil)
  }

  test("a form nobody submitted has no refusal"):
    assertEquals(unshown(empty)(_ => ()), Nil)

  object GuardedStopCommand extends CommandSpec[Any, Unit, AddStop, Unit]:
    def access: AccessRule[Any, Unit, AddStop, Unit] =
      AccessRule.proving((_, _) => Left(List(OperationError.Field("guide", "NO_GUIDE", noGuide))))
    def validate(args: AddStop, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: AddStop, db: TypedDb[Any]): List[EventDraft] = Nil

  private val noGuide = TestMessages.text("No guide")
  private val db = TypedDb.detached[Any](Map.empty)

  test("a form refused for a field by its access rule is told"):
    val form: Form = GuardedStopCommand.form.setDraft("city", "Rome").setDraft("days", "2")
    val (refused, effect) = form.submit(None, db, ())
    assertEquals(effect, PageEffect.None)
    assertEquals(
      unshown(refused)(_ => ()),
      List((GuardedStopCommand.name, Set("guide"), true))
    )
    assertEquals(unshown(form.submit(None, db, ())._1)(_.errorsOf("guide")), Nil)

  private type Action = ActionHandle[Any, Unit, AddStop]

  private def refusedAction(errors: OperationError*): Action =
    val action: Action = AddStopCommand.action
    val (running, _) = action.run(AddStop("Rome", 2), None, db, ())
    running.reject(running.lastReqId.get, errors.toList)

  test("an action refused for a field is told, unless the page draws its error"):
    def refused = refusedAction(OperationError.Field("days", "TOO_MANY", noGuide))
    assertEquals(
      unshownOf(refused.fieldRefusals)(()),
      expected(Set("days"), isNoneShown = true)
    )
    val shown = refused
    assertEquals(unshownOf(shown.fieldRefusals)(shown.lastError), Nil)

  test("an action refused for a field before it is sent is told"):
    val action: Action = GuardedStopCommand.action
    val (refused, effect) = action.run(AddStop("Rome", 2), None, db, ())
    assertEquals(effect, PageEffect.None)
    assertEquals(unshownOf(refused.fieldRefusals)(()).map(_._2), List(Set("guide")))

  test("an action that runs again or fails otherwise has no refusal for a field"):
    val refused = refusedAction(OperationError.Field("days", "TOO_MANY", noGuide))
    val (running, _) = refused.run(AddStop("Rome", 1), None, db, ())
    assertEquals(running.fieldRefusals, Nil)
    assertEquals(refused.clearError.fieldRefusals, Nil)
    assertEquals(refusedAction(OperationError.Form("CLOSED", noGuide)).fieldRefusals, Nil)

  test("an action matched for its other parts does not show its error"):
    val refused = refusedAction(OperationError.Field("days", "TOO_MANY", noGuide))
    val told = unshownOf(refused.fieldRefusals) {
      val ActionHandle(_, pending, _, error, _) = refused
      assertEquals((pending, error), (false, Some("No guide")))
    }
    assertEquals(told, expected(Set("days"), isNoneShown = true))

  test("a refusal of an earlier run is told beside the error of the last one"):
    val action: Action = AddStopCommand.action
    val (first, _) = action.run(AddStop("Rome", 2), None, db, ())
    val firstId = first.lastReqId.get
    val (second, _) = first
      .recovering(firstId, CommandRecoveryPhase.Retryable)
      .run(AddStop("Rome", 1), None, db, ())
    val refused = second
      .reject(
        second.lastReqId.get,
        List(OperationError.Form("CLOSED", TestMessages.text("Closed")))
      )
      .reject(firstId, List(OperationError.Field("days", "TOO_MANY", noGuide)))
    assertEquals(refused.lastError, Some("Closed"))
    assertEquals(
      unshownOf(refused.fieldRefusals)(refused.lastError),
      expected(Set("days"), isNoneShown = true)
    )
