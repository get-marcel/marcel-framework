package marcel.test

import marcel.codec.*
import marcel.core.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.*
import marcel.values.*
import marcel.page.*
import marcel.effects.Clock
import marcel.i18n.{Catalog, I18n, Locale, Messages}
import marcel.ui.{FormUi, Input}
import munit.FunSuite
import scala.scalajs.js
import tyrian.{Event as HtmlEvent, *}

class DurationFormUiSpec extends FunSuite:
  final case class Plan(length: PositiveDuration, pause: Option[NonNegativeDuration])
      derives MarcelCodec
  object SavePlan extends CommandSpec[Any, Unit, Plan, Unit]:
    def access: AccessRule[Any, Unit, Plan, Unit] = AccessRule.public[Any, Plan]
    def validate(args: Plan, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Plan, db: TypedDb[Any]): List[EventDraft] = Nil

  private type PlanForm = CommandFormHandle[Any, Unit, Plan]
  private def blankForm: PlanForm = SavePlan.form
  private val lengthPath: FormPath[Plan, PositiveDuration] = FormPath("length")
  private val pausePath: FormPath[Plan, Option[NonNegativeDuration]] = FormPath("pause")

  private def inPortuguese[A](run: => A): A =
    val installed = I18n.current
    try
      I18n.install(Messages.of(Locale.PtBr, Catalog.empty(Locale.PtBr)))
      run
    finally I18n.install(installed)

  private def control(
      form: PlanForm,
      field: FormPath[Plan, FormUi.DurationValue],
      unit: DurationUnit
  ): Html[Input.Observation] =
    FormUi.durationPath(form, field, unit, onInput = identity[Input.Observation])

  // The event is a browser boundary; supply the target shape Tyrian reads.
  private def observe[M](html: Html[M], raw: String): M =
    def find(element: Elem[M]): Option[HtmlEvent[Tyrian.Event, M]] = element match
      case tag: Tag[M] =>
        tag.attributes
          .collectFirst {
            case handler: HtmlEvent[Tyrian.Event, M] @unchecked if handler.name == "input" =>
              handler
          }
          .orElse(tag.children.iterator.flatMap(find).nextOption())
      case _ => None
    val event =
      js.Dynamic.literal(target = js.Dynamic.literal(value = raw)).asInstanceOf[Tyrian.Event]
    find(html).getOrElse(fail("duration control must bind the input event")).msg(event)

  private def typeInto(
      form: PlanForm,
      field: FormPath[Plan, FormUi.DurationValue],
      unit: DurationUnit,
      raw: String
  ): PlanForm = form.setDurationInput(field, observe(control(form, field, unit), raw))

  private def submitted(form: PlanForm): Plan =
    form.submit._2 match
      case command: PageEffect.Command[?, ?, ?] => command.args.asInstanceOf[Plan]
      case other => fail(s"expected a command, got $other")

  test("an amount typed in the page's unit submits as whole milliseconds"):
    inPortuguese {
      val typed = typeInto(
        typeInto(blankForm, lengthPath, DurationUnit.Hours, "1,5"),
        pausePath,
        DurationUnit.Minutes,
        "0"
      )
      assertEquals(typed.valueOf(lengthPath.name), "1,5 hours")
      val plan = submitted(typed)
      assertEquals(plan.length.millis, 5_400_000L)
      assertEquals(plan.pause.map(_.millis), Some(0L))
      assert(control(typed, lengthPath, DurationUnit.Hours).render.contains("value=\"1,5\""))
    }

  test("a typed value shows converted into the unit each page picks"):
    inPortuguese {
      val ninety = PositiveDuration.ofMinutes(90).fold(error => fail(error.code), identity)
      val form = blankForm.setValue(lengthPath, ninety)
      assert(control(form, lengthPath, DurationUnit.Hours).render.contains("value=\"1,5\""))
      assert(control(form, lengthPath, DurationUnit.Minutes).render.contains("value=\"90\""))
      assertEquals(submitted(form).length, ninety)
    }

  test("malformed and zero amounts block submit with their field errors"):
    inPortuguese {
      val malformed = typeInto(blankForm, lengthPath, DurationUnit.Days, "1.5")
      val (rejected, effect) = malformed.submit
      assertEquals(effect, PageEffect.None)
      assertEquals(rejected.errorsOf(lengthPath.name).map(_.code.value), List("INVALID_DURATION"))
      assert(control(rejected, lengthPath, DurationUnit.Days).render.contains("value=\"1.5\""))
      val zero = typeInto(blankForm, lengthPath, DurationUnit.Minutes, "0").submit._1
      assertEquals(zero.errorsOf(lengthPath.name).map(_.code.value), List("MUST_BE_POSITIVE"))
    }

  test("clearing the input leaves an empty draft that a required field reports"):
    inPortuguese {
      val cleared = typeInto(
        typeInto(blankForm, lengthPath, DurationUnit.Hours, "2"),
        lengthPath,
        DurationUnit.Hours,
        ""
      )
      assertEquals(cleared.valueOf(lengthPath.name), "")
      assertEquals(
        cleared.submit._1.errorsOf(lengthPath.name).map(_.code.value),
        List("REQUIRED_FIELD_MISSING")
      )
    }

  test("the shown amount follows the form's locale, not the page's"):
    val ninety = PositiveDuration.ofMinutes(90).fold(error => fail(error.code), identity)
    val englishForm = blankForm.setValue(lengthPath, ninety)
    inPortuguese {
      assert(control(englishForm, lengthPath, DurationUnit.Hours).render.contains("value=\"1.5\""))
      val typed = typeInto(englishForm, lengthPath, DurationUnit.Hours, "2.5")
      assertEquals(submitted(typed).length.millis, 9_000_000L)
    }

  test("a duration field binds only its own input"):
    val errors = compileErrors(
      """
      val form: PlanForm = blankForm
      FormUi.input(form, _.length, onInput = identity[Input.Observation])
      FormUi.number(form, _.pause, onInput = identity[marcel.ui.NumberInput.Event])
      form.setInput(_.length, (??? : Input.Observation))
      form.setDraft(_.pause, "90")
      """
    )
    assertEquals(
      errors.linesIterator.count(_.contains("binds only its own input")),
      4,
      errors
    )
