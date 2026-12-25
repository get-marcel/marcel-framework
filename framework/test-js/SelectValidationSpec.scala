package marcel.ui

import cats.data.NonEmptyList
import io.circe.Decoder
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.forms.*
import marcel.policy.*
import marcel.read.*
import marcel.schema.*
import marcel.page.*
import marcel.effects.Clock
import marcel.i18n.{Catalog, CatalogEntry, I18n, Locale, Messages}
import munit.FunSuite
import scala.scalajs.js
import tyrian.{Event as HtmlEvent, *}

class SelectValidationSpec extends FunSuite:
  enum Choice derives EnumCodec:
    case BRL, USD
  given SelectCoder[Choice] = SelectCoder(_.toString)

  final case class Args(
      requiredChoice: Choice,
      optionalChoice: Option[Choice],
      textChoice: Option[String]
  ) derives MarcelCodec

  object Save extends CommandSpec[Any, Unit, Args, Unit]:
    def access: AccessRule[Any, Unit, Args, Unit] = AccessRule.public[Any, Args]
    def validate(args: Args, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Args, db: TypedDb[Any]): List[EventDraft] = Nil

  final case class DefaultArgs(status: Choice, quantity: Double) derives MarcelCodec
  object DefaultArgs:
    given FormSchema[DefaultArgs] =
      val derived = FormSchema.fromProduct[DefaultArgs]
      new FormSchema.Impl[DefaultArgs](
        SchemaForm(
          derived.form.entity.copy(fields =
            derived.form.entity.fields
              .updated(
                "status",
                FieldDef.Enum(true, EnumName("Choice"), List("BRL", "USD"), Some("USD"))
              )
              .updated(
                "quantity",
                FieldDef.Num(required = true, kind = NumberKind.Decimal, default = Some(2.0))
              )
          )
        ),
        summon[Decoder[DefaultArgs]],
        MarcelValidator.none[DefaultArgs]
      )

  final case class Assign(assigneeId: RefTo[User]) derives MarcelCodec

  object SaveAssign extends CommandSpec[Any, Unit, Assign, Unit]:
    def access: AccessRule[Any, Unit, Assign, Unit] = AccessRule.public[Any, Assign]
    def validate(args: Assign, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: Assign, db: TypedDb[Any]): List[EventDraft] = Nil

  object SaveDefault extends CommandSpec[Any, Unit, DefaultArgs, Unit]:
    def access: AccessRule[Any, Unit, DefaultArgs, Unit] = AccessRule.public[Any, DefaultArgs]
    def validate(args: DefaultArgs, db: TypedDb[Any], clock: Clock): List[OperationError] = Nil
    def optimisticHint(args: DefaultArgs, db: TypedDb[Any]): List[EventDraft] = Nil

  private val optionalPath = FormPath[Args, Option[Choice]]("optionalChoice")
  private val textPath = FormPath[Args, Option[String]]("textChoice")
  private val statusPath = FormPath[DefaultArgs, Choice]("status")
  private val quantityPath = FormPath[DefaultArgs, Double]("quantity")
  private val choices = List(SelectOption(Choice.BRL, "Real"), SelectOption(Choice.USD, "Dollar"))
  private val typedChoices =
    NonEmptyList.of(SelectOption(Choice.BRL, "Real"), SelectOption(Choice.USD, "Dollar"))
  private val assigneePath = FormPath[Assign, RefTo[User]]("assigneeId")
  private val ana = RefTo[User]("user-ana")
  private val bia = RefTo[User]("user-bia")

  override def beforeEach(context: BeforeEach): Unit = I18n.install(Messages.source)
  override def afterEach(context: AfterEach): Unit = I18n.install(Messages.source)

  test("standalone rejected state shows a linked translated error and no prior choice"):
    I18n.install(
      Messages.of(
        Locale.PtBr,
        Catalog(
          Locale.PtBr,
          Map(
            "Choose one of the available options" -> CatalogEntry.Text(
              "Escolha uma das opções disponíveis"
            )
          ),
          Map.empty
        )
      )
    )
    val out =
      render(Select[Unit, Choice](choices, Left(SelectError.InvalidSelection), "currency", _ => ()))
    assert(out.contains("aria-invalid=\"true\""), out)
    assert(out.contains("aria-describedby=\"currency-error\""), out)
    assert(out.contains("id=\"currency-error\""), out)
    assert(out.contains("role=\"alert\""), out)
    assert(out.contains("Escolha uma das opções disponíveis"), out)
    assert(out.contains("value=\"\" selected=\"\" disabled=\"\""), out)
    assert(!out.contains("value=\"BRL\" selected=\"\""), out)

  test("unavailable and disabled current values keep their semantic wire and label"):
    val missing = render(
      Select[Unit, Choice](
        List(SelectOption(Choice.USD, "Dollar")),
        Right(Some(Choice.BRL)),
        "currency",
        _ => (),
        name = "currency",
        unavailableLabel = Some("Real")
      )
    )
    assert(missing.contains("value=\"BRL\" selected=\"\" hidden=\"\""), missing)
    assert(missing.contains(">Real</option>"), missing)
    val disabledCurrent = render(
      Select[Unit, Choice](
        List(SelectOption(Choice.BRL, "Real", disabled = true), SelectOption(Choice.USD, "Dollar")),
        Right(Some(Choice.BRL)),
        "currency",
        _ => ()
      )
    )
    assert(disabledCurrent.contains("value=\"BRL\" selected=\"\" hidden=\"\""), disabledCurrent)
    assert(disabledCurrent.contains(">Real</option>"), disabledCurrent)

  test("a draft value missing from the choices renders a rejected blank, not the value"):
    val prefilled = SaveAssign.form.setValue(assigneePath, ana)
    val out = render(assigneeSelect(prefilled, NonEmptyList.one(SelectOption(bia, "Bia"))))
    assert(
      out.contains(
        "value=\"\" selected=\"\" disabled=\"\" hidden=\"\">Choose a member</option>" +
          "<option value=\"\" disabled=\"\">Choose a member</option>"
      ),
      out
    )
    assert(!out.contains("user-ana"), out)

  test("a value missing from the choices gets one error code, required or optional"):
    val prefilled = SaveAssign.form.setValue(assigneePath, ana)
    val biaOnly = NonEmptyList.one(SelectOption(bia, "Bia"))
    val browserRejected =
      prefilled.setSelectInput(assigneePath, missing(assigneeSelect(prefilled, biaOnly)))
    assertEquals(
      browserRejected.errorsOf(assigneePath).map(_.code.value),
      List("INVALID_SELECT_VALUE")
    )
    val stale = Save.form.setDraft("requiredChoice", "BRL").setDraft("optionalChoice", "BRL")
    val usdOnly = NonEmptyList.one(SelectOption(Choice.USD, "Dollar"))
    val (refused, _) = stale.submit(_.optionalChoice, usdOnly)
    assertEquals(refused.errorsOf(optionalPath).map(_.code.value), List("INVALID_SELECT_VALUE"))
    val blank = SaveAssign.form
    assertEquals(
      blank
        .setSelectInput(assigneePath, missing(assigneeSelect(blank, biaOnly)))
        .errorsOf(assigneePath)
        .map(_.code.value),
      List("REQUIRED_FIELD_MISSING")
    )

  test("an optional select holding a value missing from its choices accepts the blank"):
    val stale = Save.form.setDraft("requiredChoice", "BRL").setDraft("optionalChoice", "BRL")
    val usdOnly = NonEmptyList.one(SelectOption(Choice.USD, "Dollar"))
    val html = optionalSelect(stale, usdOnly)
    val out = render(html)
    assert(out.contains("value=\"\" selected=\"\" disabled=\"\" hidden=\"\""), out)
    assert(out.contains("<option value=\"\">Select...</option>"), out)
    val (blankChosen, _) = change(html, 1, "")
    assertEquals(blankChosen.intent, Select.Observation.Intent.Choice(Right(None)))
    val accepted = stale.setSelectInput(optionalPath, blankChosen)
    assertEquals(
      commandArgs(accepted.submit(_.optionalChoice, usdOnly)._2),
      Args(Choice.BRL, None, None)
    )

  test("a value missing from the choices submits once they offer it again"):
    val prefilled = SaveAssign.form.setValue(assigneePath, ana)
    val biaOnly = NonEmptyList.one(SelectOption(bia, "Bia"))
    val withAna = NonEmptyList.of(SelectOption(bia, "Bia"), SelectOption(ana, "Ana"))
    assert(render(assigneeSelect(prefilled, withAna)).contains("value=\"user-ana\" selected"))
    assertEquals(commandArgs(prefilled.submit(_.assigneeId, withAna)._2), Assign(ana))
    val (refused, _) = prefilled.submit(_.assigneeId, biaOnly)
    val stillRejected = assigneeSelect(refused, withAna)
    assert(render(stillRejected).contains("hidden=\"\">Choose a member</option>"))
    assertEquals(refused.submit(_.assigneeId, withAna)._2, PageEffect.None)
    val anaChosen = refused.setSelectInput(assigneePath, change(stillRejected, 3, "user-ana")._1)
    assertEquals(commandArgs(anaChosen.submit(_.assigneeId, withAna)._2), Assign(ana))

  test("submit with choices refuses a draft value missing from them and emits no command"):
    val prefilled = SaveAssign.form.setValue(assigneePath, ana)
    val choices = NonEmptyList.one(SelectOption(bia, "Bia"))
    val (refused, effect) = prefilled.submit(_.assigneeId, choices)
    assertEquals(effect, PageEffect.None)
    assertEquals(refused.errorsOf(assigneePath).map(_.code.value), List("INVALID_SELECT_VALUE"))
    assertEquals(refused.submitting, false)
    val (authorized, authorizedEffect) =
      prefilled.submit(_.assigneeId, choices, None, TypedDb.detached[Nothing](Map.empty), ())
    assertEquals(authorizedEffect, PageEffect.None)
    assertEquals(authorized.errorsOf(assigneePath).map(_.code.value), List("INVALID_SELECT_VALUE"))
    val chosen =
      refused.setSelectInput(
        assigneePath,
        change(assigneeSelect(refused, choices), 2, "user-bia")._1
      )
    assertEquals(chosen.errorsOf(assigneePath), Nil)
    assertEquals(commandArgs(chosen.submit(_.assigneeId, choices)._2), Assign(bia))
    assertEquals(
      commandArgs(
        chosen.submit(_.assigneeId, choices, None, TypedDb.detached[Nothing](Map.empty), ())._2
      ),
      Assign(bia)
    )

  test("an optional select submits blank as None and refuses a value missing from its choices"):
    val form = Save.form.setDraft("requiredChoice", "BRL")
    val usdOnly = NonEmptyList.one(SelectOption(Choice.USD, "Dollar"))
    assertEquals(
      commandArgs(form.submit(_.optionalChoice, usdOnly)._2),
      Args(Choice.BRL, None, None)
    )
    val stale = form.setDraft("optionalChoice", "BRL")
    val (refused, effect) = stale.submit(_.optionalChoice, usdOnly)
    assertEquals(effect, PageEffect.None)
    assertEquals(refused.errorsOf(optionalPath).map(_.code.value), List("INVALID_SELECT_VALUE"))

  test("submit with choices validates every select of the form"):
    val form = Save.form.setDraft("requiredChoice", "USD").setDraft("optionalChoice", "USD")
    val brlOnly = NonEmptyList.one(SelectOption(Choice.BRL, "Real"))
    def submitBoth(current: CommandFormHandle[Nothing, Unit, Args]) =
      current.submit(
        NonEmptyList.of(
          current.choicesFor(_.requiredChoice, brlOnly),
          current.choicesFor(_.optionalChoice, brlOnly)
        )
      )
    val (refused, effect) = submitBoth(form)
    assertEquals(effect, PageEffect.None)
    assertEquals(
      refused.errorsOf(_.requiredChoice).map(_.code.value),
      List("INVALID_SELECT_VALUE")
    )
    assertEquals(refused.errorsOf(optionalPath).map(_.code.value), List("INVALID_SELECT_VALUE"))
    val requiredHtml = FormUi.select(
      refused,
      _.requiredChoice,
      brlOnly,
      onInput = identity[Select.Observation[String]]
    )
    val oneFixed = refused.setSelectInput(_.requiredChoice, change(requiredHtml, 1, "BRL")._1)
    val (stillRefused, stillNone) = submitBoth(oneFixed)
    assertEquals(stillNone, PageEffect.None)
    assertEquals(stillRefused.errorsOf(_.requiredChoice), Nil)
    assertEquals(
      stillRefused.errorsOf(optionalPath).map(_.code.value),
      List("INVALID_SELECT_VALUE")
    )
    val bothFixed =
      oneFixed.setSelectInput(optionalPath, change(optionalSelect(oneFixed, brlOnly), 1, "")._1)
    assertEquals(commandArgs(submitBoth(bothFixed)._2), Args(Choice.BRL, None, None))

  test("a current value the app includes among the choices renders and submits"):
    val prefilled = SaveAssign.form.setValue(assigneePath, ana)
    val choices = NonEmptyList.of(SelectOption(bia, "Bia"), SelectOption(ana, "Ana (archived)"))
    val out = render(
      FormUi.selectPath[Unit, Assign, RefTo[User], RefTo[User]](
        prefilled,
        assigneePath,
        choices,
        onInput = _ => ()
      )
    )
    assert(out.contains("value=\"user-ana\" selected=\"\">Ana (archived)</option>"), out)
    assertEquals(commandArgs(prefilled.submit(_.assigneeId, choices)._2), Assign(ana))

  test("a disabled choice renders but is not a value the field holds"):
    val prefilled = SaveAssign.form.setValue(assigneePath, ana)
    val choices =
      NonEmptyList.of(SelectOption(ana, "Ana", disabled = true), SelectOption(bia, "Bia"))
    val out = render(
      FormUi.selectPath[Unit, Assign, RefTo[User], RefTo[User]](
        prefilled,
        assigneePath,
        choices,
        onInput = _ => ()
      )
    )
    assert(out.contains("<option value=\"user-ana\" disabled=\"\">Ana</option>"), out)
    assert(out.contains("value=\"\" selected=\"\" disabled=\"\" hidden=\"\""), out)
    assertEquals(prefilled.submit(_.assigneeId, choices)._2, PageEffect.None)

  test("an offered draft value renders selected"):
    val out = render(
      FormUi.selectPath[Unit, Assign, RefTo[User], RefTo[User]](
        SaveAssign.form.setValue(assigneePath, bia),
        assigneePath,
        NonEmptyList.of(SelectOption(ana, "Ana"), SelectOption(bia, "Bia")),
        onInput = _ => ()
      )
    )
    assert(out.contains("value=\"user-bia\" selected=\"\">Bia</option>"), out)

  test("Form selection rejection blocks submit until the current handle receives a valid choice"):
    val initial = Save.form.setDraft("requiredChoice", "BRL").setDraft("optionalChoice", "USD")
    val rejected =
      initial.setSelectInput(optionalPath, Select.Observation(Left(SelectError.InvalidSelection)))
    val (blocked, effect) = rejected.submit
    assertEquals(effect, PageEffect.None)
    assertEquals(blocked.errorsOf(optionalPath).map(_.code.value), List("INVALID_SELECT_VALUE"))
    val corrected = blocked.setSelectInput(optionalPath, Select.Observation(Right(Some("BRL"))))
    corrected.submit._2 match
      case PageEffect.Command(_, args: Args, _) =>
        assertEquals(args, Args(Choice.BRL, Some(Choice.BRL), None))
      case other => fail(s"expected exact corrected command, got $other")

  test("Form rejects unknown string Select wire that its schema would accept"):
    val initial = Save.form
      .setDraft("requiredChoice", "BRL")
      .setDraft("textChoice", "unlisted")
    assertEquals(initial.parse, Right(Args(Choice.BRL, None, Some("unlisted"))))
    val rejected =
      initial.setSelectInput(textPath, Select.Observation(Left(SelectError.InvalidSelection)))
    assertEquals(rejected.submit._2, PageEffect.None)
    assertEquals(rejected.errorsOf(textPath).map(_.code.value), List("INVALID_SELECT_VALUE"))
    assertEquals(
      rejected.setSelectInput(textPath, Select.Observation(Right(None))).parse,
      Right(Args(Choice.BRL, None, None))
    )

  test("FormUi shows schema enum default but distinguishes an explicit clear"):
    val initial = SaveDefault.form
    val renderedDefault = render(
      FormUi.selectPath[Unit, DefaultArgs, Choice, Choice](
        initial,
        statusPath,
        typedChoices,
        onInput = _ => ()
      )
    )
    assert(renderedDefault.contains("value=\"USD\" selected=\"\""), renderedDefault)
    assertEquals(initial.parse, Right(DefaultArgs(Choice.USD, 2.0)))
    val cleared = initial.setSelectInput(statusPath, Select.Observation(Right(None)))
    val renderedClear = render(
      FormUi.selectPath[Unit, DefaultArgs, Choice, Choice](
        cleared,
        statusPath,
        typedChoices,
        onInput = _ => ()
      )
    )
    assert(renderedClear.contains("value=\"\" selected=\"\" disabled=\"\""), renderedClear)
    assertEquals(
      cleared.parse.left.toOption.toList.flatten.map(_.code.value),
      List("REQUIRED_FIELD_MISSING")
    )

  test("submit with choices checks the schema default the select shows"):
    val initial = SaveDefault.form
    val realOnly = NonEmptyList.one(SelectOption(Choice.BRL, "Real"))
    val rendered = render(
      FormUi.selectPath[Unit, DefaultArgs, Choice, Choice](
        initial,
        statusPath,
        realOnly,
        onInput = _ => ()
      )
    )
    assert(rendered.contains("value=\"\" selected=\"\" disabled=\"\""), rendered)
    val (excluded, excludedEffect) = initial.submit(_.status, realOnly)
    assertEquals(excludedEffect, PageEffect.None)
    assertEquals(excluded.errorsOf(statusPath).map(_.code.value), List("INVALID_SELECT_VALUE"))
    assertEquals(
      commandArgs(initial.submit(_.status, typedChoices)._2),
      DefaultArgs(Choice.USD, 2.0)
    )
    val disabledDefault = NonEmptyList.of(
      SelectOption(Choice.BRL, "Real"),
      SelectOption(Choice.USD, "Dollar", disabled = true)
    )
    val (disabled, disabledEffect) = initial.submit(_.status, disabledDefault)
    assertEquals(disabledEffect, PageEffect.None)
    assertEquals(disabled.errorsOf(statusPath).map(_.code.value), List("INVALID_SELECT_VALUE"))
    val cleared = initial.setSelectInput(statusPath, Select.Observation(Right(None)))
    val (blank, blankEffect) = cleared.submit(_.status, realOnly)
    assertEquals(blankEffect, PageEffect.None)
    assertEquals(blank.errorsOf(statusPath).map(_.code.value), List("REQUIRED_FIELD_MISSING"))

  test("FormUi displays a numeric schema default using its editing wire"):
    val initial = SaveDefault.form
    val out = render(
      FormUi.selectPath[Unit, DefaultArgs, Double, Double](
        initial,
        quantityPath,
        NonEmptyList.of(SelectOption(1.0, "One"), SelectOption(2.0, "Two")),
        onInput = _ => ()
      )
    )
    assert(out.contains("value=\"2\" selected=\"\""), out)
    assertEquals(initial.parse, Right(DefaultArgs(Choice.USD, 2.0)))
    initial.submit._2 match
      case PageEffect.Command(_, args: DefaultArgs, _) =>
        assertEquals(args, DefaultArgs(Choice.USD, 2.0))
      case other => fail(s"expected numeric default command, got $other")

  test("pending restoration retains a rejected Select until the current owner corrects it"):
    val initial = Save.form
      .setDraft("requiredChoice", "BRL")
      .setDraft("optionalChoice", "USD")
      .copy(resetOnConfirm = true)
    val (submitting, effect) = initial.submit
    val reqId = effect match
      case PageEffect.Command(_, _: Args, Some(id)) => id
      case other => fail(s"expected command request, got $other")
    val rejected =
      submitting.setSelectInput(
        optionalPath,
        Select.Observation(Left(SelectError.InvalidSelection))
      )
    val restored = rejected.reject(reqId, Nil)
    assertEquals(restored.errorsOf(optionalPath).map(_.code.value), List("INVALID_SELECT_VALUE"))
    assertEquals(restored.submit._2, PageEffect.None)
    val corrected = restored.setSelectInput(optionalPath, Select.Observation(Right(Some("BRL"))))
    corrected.submit._2 match
      case PageEffect.Command(_, args: Args, _) =>
        assertEquals(args, Args(Choice.BRL, Some(Choice.BRL), None))
      case other => fail(s"expected corrected command after restore, got $other")

  private def assigneeSelect(
      form: CommandFormHandle[Nothing, Unit, Assign],
      choices: NonEmptyList[SelectOption[RefTo[User]]]
  ): Html[Select.Observation[String]] =
    FormUi.selectPath(
      form,
      assigneePath,
      choices,
      placeholder = Some("Choose a member"),
      required = true,
      onInput = identity
    )

  private def optionalSelect(
      form: CommandFormHandle[Nothing, Unit, Args],
      choices: NonEmptyList[SelectOption[Choice]]
  ): Html[Select.Observation[String]] =
    FormUi.selectPath(form, optionalPath, choices, onInput = identity)

  private def missing[M](html: Html[M]): M =
    val validity = js.Dynamic.literal(valueMissing = true)
    val target = js.Dynamic.literal(value = "", validity = validity)
    handler(html, "invalid").msg(js.Dynamic.literal(target = target).asInstanceOf[Tyrian.Event])

  private def handler[M](html: Html[M], name: String): HtmlEvent[Tyrian.Event, M] =
    def find(element: Elem[M]): Option[HtmlEvent[Tyrian.Event, M]] =
      element match
        case tag: Tag[M] =>
          tag.attributes
            .collectFirst {
              case event: HtmlEvent[Tyrian.Event, M] @unchecked if event.name == name => event
            }
            .orElse(tag.children.iterator.flatMap(find).nextOption())
        case _ => None
    find(html).getOrElse(fail(s"Select must bind $name"))

  private def commandArgs(effect: PageEffect[?, ?, ?]): Any = effect match
    case PageEffect.Command(_, args, _) => args
    case other => fail(s"expected a command, got $other")

  private def change[M](
      html: Html[M],
      index: Int,
      wire: String
  ): (M, js.Dynamic) =
    val selected = js.Dynamic.literal(value = wire, removed = false)
    selected.updateDynamic("remove")(
      (() => selected.updateDynamic("removed")(true)): js.Function0[Unit]
    )
    val items = js.Dynamic.literal(item = ((_: Int) => selected): js.Function1[Int, js.Dynamic])
    val target = js.Dynamic.literal(value = wire, selectedIndex = index, options = items)
    val event = js.Dynamic.literal(target = target).asInstanceOf[Tyrian.Event]
    (handler(html, "change").msg(event), selected)

  test("change handler accepts exact typed choices, absence, and duplicate wires"):
    val html = Select[Select.State[Choice], Choice](
      choices,
      Right(Some(Choice.BRL)),
      "choice",
      identity,
      emptyLabel = Some("None")
    )
    assertEquals(change(html, 2, "USD")._1, Right(Some(Choice.USD)))
    assertEquals(change(html, 0, "")._1, Right(None))
    val duplicate =
      Select[Select.State[Choice], Choice](choices, Right(Some(Choice.BRL)), "choice", identity)(
        using SelectCoder(_ => "same")
      )
    assertEquals(change(duplicate, 1, "same")._1, Right(Some(Choice.USD)))

  test("change handler rejects malformed indexes, wires, disabled options and controls"):
    val html = Select[Select.State[Choice], Choice](
      choices,
      Right(Some(Choice.BRL)),
      "choice",
      identity,
      emptyLabel = Some("None")
    )
    val rejected: Select.State[Choice] = Left(SelectError.InvalidSelection)
    assertEquals(change(html, -1, "")._1, rejected)
    val unknown = change(html, 3, "unlisted")
    assertEquals(unknown._1, rejected)
    assertEquals(unknown._2.selectDynamic("removed").asInstanceOf[Boolean], true)
    val wrongWire = change(html, 2, "BRL")
    assertEquals(wrongWire._1, rejected)
    assertEquals(wrongWire._2.selectDynamic("value").asInstanceOf[String], "USD")
    val wrongEmpty = change(html, 0, "adulterated")
    assertEquals(wrongEmpty._1, rejected)
    assertEquals(wrongEmpty._2.selectDynamic("value").asInstanceOf[String], "")
    val disabledOption = Select[Select.State[Choice], Choice](
      List(SelectOption(Choice.USD, "Dollar", disabled = true)),
      Right(None),
      "choice",
      identity
    )
    assertEquals(change(disabledOption, 1, "USD")._1, rejected)
    assertEquals(change(disabledOption, 0, "")._1, rejected)
    val disabledControl = Select[Select.State[Choice], Choice](
      choices,
      Right(Some(Choice.BRL)),
      "choice",
      identity,
      disabled = true
    )
    assertEquals(change(disabledControl, 1, "USD")._1, rejected)
    val missing =
      Select[Select.State[Choice], Choice](Nil, Right(Some(Choice.BRL)), "choice", identity)
    assertEquals(change(missing, 0, "BRL")._1, rejected)
    val error = Select[Select.State[Choice], Choice](choices, rejected, "choice", identity)
    assertEquals(change(error, 0, "")._1, rejected)

  test("FormUi change rejection gates submit and its next selection emits exact command"):
    val initial = Save.form.setDraft("requiredChoice", "BRL")
    val html = FormUi.selectPath[Select.Observation[String], Args, Option[Choice], Choice](
      initial,
      optionalPath,
      typedChoices,
      onInput = identity
    )
    val rejected = initial.setSelectInput(optionalPath, change(html, -1, "")._1)
    assertEquals(rejected.submit._2, PageEffect.None)
    val nextHtml = FormUi.selectPath[Select.Observation[String], Args, Option[Choice], Choice](
      rejected,
      optionalPath,
      typedChoices,
      onInput = identity
    )
    val corrected = rejected.setSelectInput(optionalPath, change(nextHtml, 3, "USD")._1)
    corrected.submit._2 match
      case PageEffect.Command(_, args: Args, _) =>
        assertEquals(args, Args(Choice.BRL, Some(Choice.USD), None))
      case other => fail(s"expected corrected command, got $other")

  test("FormUi placeholder is disabled for a required field and clears an optional one"):
    val required = render(
      FormUi.selectPath[Unit, DefaultArgs, Choice, Choice](
        SaveDefault.form.setDraft("status", ""),
        statusPath,
        typedChoices,
        placeholder = Some("Choose currency"),
        onInput = _ => ()
      )
    )
    assert(
      required.contains("value=\"\" selected=\"\" disabled=\"\">Choose currency</option>"),
      required
    )
    val chosen = Save.form.setDraft("requiredChoice", "BRL").setDraft("optionalChoice", "USD")
    val optional = FormUi.selectPath[Select.Observation[String], Args, Option[Choice], Choice](
      chosen,
      optionalPath,
      typedChoices,
      placeholder = Some("No currency"),
      onInput = identity
    )
    val rendered = render(optional)
    assert(rendered.contains("<option value=\"\">No currency</option>"), rendered)
    assert(rendered.contains("value=\"USD\" selected=\"\""), rendered)
    val cleared = chosen.setSelectInput(optionalPath, change(optional, 0, "")._1)
    assertEquals(cleared.errorsOf(optionalPath), Nil)
    assertEquals(cleared.parse.map(_.optionalChoice), Right(None))

  test("FormUi refuses a choice whose draft text is empty or padded"):
    val blank = intercept[IllegalArgumentException](
      FormUi.selectPath[Unit, Args, Option[String], String](
        Save.form,
        textPath,
        NonEmptyList.of(SelectOption("", "Any"), SelectOption("pix", "Pix")),
        onInput = _ => ()
      )
    )
    assert(blank.getMessage.contains("placeholder"), blank.getMessage)
    val blankRef = intercept[IllegalArgumentException](
      FormUi.selectPath[Unit, Assign, RefTo[User], RefTo[User]](
        SaveAssign.form,
        assigneePath,
        NonEmptyList.of(SelectOption(RefTo[User](""), "-"), SelectOption(bia, "Bia")),
        onInput = _ => ()
      )
    )
    assert(blankRef.getMessage.contains("placeholder"), blankRef.getMessage)
    val blankSubmit = intercept[IllegalArgumentException](
      SaveAssign.form.submit(_.assigneeId, NonEmptyList.of(SelectOption(RefTo[User](""), "-")))
    )
    assert(blankSubmit.getMessage.contains("placeholder"), blankSubmit.getMessage)
    val padded = intercept[IllegalArgumentException](
      Save.form.submit(_.textChoice, NonEmptyList.of(SelectOption(" pro ", "Pro")))
    )
    assert(padded.getMessage.contains("surrounding whitespace: ' pro '"), padded.getMessage)

  test("FormUi choices must have the field's value type in a non-empty list"):
    val blankEnum = compileErrors(
      "FormUi.selectPath[Unit, DefaultArgs, Choice, String](SaveDefault.form, statusPath, " +
        "NonEmptyList.one(SelectOption(\"\", \"Choose\")), onInput = _ => ())"
    )
    assert(blankEnum.contains("cannot take SelectOption[String] choices"), blankEnum)
    val blankRef = compileErrors(
      "FormUi.select(SaveAssign.form, _.assigneeId, NonEmptyList.one(SelectOption(\"\", \"-\")), " +
        "onInput = (_: Select.Observation[String]) => ())"
    )
    assert(blankRef.contains("cannot take SelectOption[String] choices"), blankRef)
    val list = compileErrors(
      "FormUi.selectPath[Unit, DefaultArgs, Choice, Choice](SaveDefault.form, statusPath, " +
        "List(SelectOption(Choice.USD, \"Dollar\")), onInput = _ => ())"
    )
    assert(list.contains("NonEmptyList"), list)
    val submitBlankRef = compileErrors(
      "SaveAssign.form.submit(_.assigneeId, NonEmptyList.one(SelectOption(\"\", \"-\")))"
    )
    assert(submitBlankRef.contains("cannot take SelectOption[String] choices"), submitBlankRef)
    val submitBlankEnum = compileErrors(
      "Save.form.submit(_.optionalChoice, NonEmptyList.one(SelectOption(\"\", \"None\")))"
    )
    assert(submitBlankEnum.contains("cannot take SelectOption[String] choices"), submitBlankEnum)

  test("enumChoices lists an enum field's cases with translated labels"):
    I18n.install(
      Messages.of(
        Locale.PtBr,
        Catalog(Locale.PtBr, Map.empty, Map(EnumName("Choice") -> Map("USD" -> "Dólar")))
      )
    )
    val required: NonEmptyList[SelectOption[Choice]] =
      FormUi.enumChoices(Save.form, _.requiredChoice)
    assertEquals(
      required.toList.map(option => option.value -> option.label),
      List(Choice.BRL -> "BRL", Choice.USD -> "Dólar")
    )
    assertEquals(FormUi.enumChoices(Save.form, _.optionalChoice), required)
    val html = FormUi.select(
      Save.form,
      _.optionalChoice,
      FormUi.enumChoices(Save.form, _.optionalChoice),
      onInput = identity[Select.Observation[String]]
    )
    val chosen = Save.form
      .setDraft("requiredChoice", "BRL")
      .setSelectInput(optionalPath, change(html, 2, "USD")._1)
    assertEquals(chosen.parse.map(_.optionalChoice), Right(Some(Choice.USD)))
    assertEquals(
      commandArgs(chosen.submit(_.optionalChoice, FormUi.enumChoices(chosen, _.optionalChoice))._2),
      Args(Choice.BRL, Some(Choice.USD), None)
    )
    val usdOnly = NonEmptyList.one(SelectOption(Choice.USD, "Dólar"))
    assertEquals(chosen.submit(_.requiredChoice, usdOnly)._2, PageEffect.None)
    val text = compileErrors("FormUi.enumChoices(Save.form, _.textChoice)")
    assert(text.contains("takes a field typed as a Scala 3 enum"), text)

  test("FormUi canClear = false disables the blank of an optional field"):
    val optional = FormUi.selectPath[Select.Observation[String], Args, Option[Choice], Choice](
      Save.form,
      optionalPath,
      typedChoices,
      placeholder = Some("Choose currency"),
      canClear = false,
      onInput = identity
    )
    assertEquals(
      Save.form
        .setSelectInput(optionalPath, change(optional, 0, "")._1)
        .errorsOf(optionalPath)
        .map(_.code.value),
      List("INVALID_SELECT_VALUE")
    )
    val selected = render(
      FormUi.selectPath[Unit, Args, Option[Choice], Choice](
        Save.form.setDraft("optionalChoice", "USD"),
        optionalPath,
        typedChoices,
        placeholder = Some("Choose currency"),
        canClear = false,
        onInput = _ => ()
      )
    )
    assert(selected.contains("value=\"\" disabled=\"\">Choose currency</option>"), selected)
    assert(selected.contains("value=\"USD\" selected=\"\""), selected)
