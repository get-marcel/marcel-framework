package marcel.simulator

import cats.data.NonEmptyList
import marcel.core.{DefectCode, OperationError}
import marcel.i18n.TestMessages

/** The one rule both the command and the query path take to judge a refusal. */
class RefusalVerdictSpec extends munit.FunSuite:

  private def form(code: String): OperationError =
    OperationError.Form(code, TestMessages.text(code))

  private val handlerThrew = OperationError.defect(DefectCode.HandlerThrew, "boom")
  private val queryThrew = OperationError.defect(DefectCode.QueryThrew, "boom")
  private val slotTaken = form("SLOT_TAKEN")

  test("a step that demanded success treats any refusal as one it did not expect"):
    assertEquals(
      RefusalVerdict.of(ExpectedOutcome.Succeeds, List(slotTaken)),
      RefusalVerdict.NotExpected
    )

  test("`Rejected` accepts a refusal the app decided, whatever its code"):
    assertEquals(
      RefusalVerdict.of(ExpectedOutcome.Rejected, List(slotTaken)),
      RefusalVerdict.Expected
    )

  test("`Rejected` accepts several app-decided errors at once"):
    assertEquals(
      RefusalVerdict.of(ExpectedOutcome.Rejected, List(slotTaken, form("MIN_TIME_BEFORE"))),
      RefusalVerdict.Expected
    )

  test("`Rejected` refuses a converted CRASH — a handler that threw decided nothing"):
    assertEquals(
      RefusalVerdict.of(ExpectedOutcome.Rejected, List(handlerThrew)),
      RefusalVerdict.Crashed(NonEmptyList.of(DefectCode.HandlerThrew))
    )

  test("the query path's crash code is judged by the same rule"):
    assertEquals(
      RefusalVerdict.of(ExpectedOutcome.Rejected, List(queryThrew)),
      RefusalVerdict.Crashed(NonEmptyList.of(DefectCode.QueryThrew))
    )

  test("any defect is a crash, not only a converted throw"):
    assertEquals(
      RefusalVerdict.of(
        ExpectedOutcome.Rejected,
        List(OperationError.defect(DefectCode.MissingSecret, "STRIPE_KEY is not bound"))
      ),
      RefusalVerdict.Crashed(NonEmptyList.of(DefectCode.MissingSecret))
    )

  test("an app error that reuses a defect's code is still the app's refusal"):
    assertEquals(
      RefusalVerdict.of(ExpectedOutcome.Rejected, List(form("HANDLER_THREW"))),
      RefusalVerdict.Expected
    )

  test("a crash mixed with a real error still refuses: the run fell over either way"):
    RefusalVerdict.of(ExpectedOutcome.Rejected, List(slotTaken, handlerThrew)) match
      case RefusalVerdict.Crashed(codes) =>
        assertEquals(codes.toList, List(DefectCode.HandlerThrew))
      case other => fail(s"expected Crashed, got $other")

  test("`Rejected` refuses a refusal that carried no error at all — nothing was decided"):
    assertEquals(RefusalVerdict.of(ExpectedOutcome.Rejected, Nil), RefusalVerdict.NoReason)

  test("`RejectedWith` needs no empty-list guard: no errors cannot carry the code it demanded"):
    assertEquals(
      RefusalVerdict.of(ExpectedOutcome.RejectedWith("SLOT_TAKEN"), Nil),
      RefusalVerdict.WrongCode("SLOT_TAKEN")
    )

  test("a step that demanded success is unaffected by an empty error list"):
    assertEquals(RefusalVerdict.of(ExpectedOutcome.Succeeds, Nil), RefusalVerdict.NotExpected)

  test("`RejectedWith` naming the crash code accepts it — asserting a crash on purpose"):
    assertEquals(
      RefusalVerdict.of(ExpectedOutcome.RejectedWith("HANDLER_THREW"), List(handlerThrew)),
      RefusalVerdict.Expected
    )

  test("`RejectedWith` accepts exactly one error carrying the expected code"):
    assertEquals(
      RefusalVerdict.of(ExpectedOutcome.RejectedWith("SLOT_TAKEN"), List(slotTaken)),
      RefusalVerdict.Expected
    )

  test("`RejectedWith` reports the mismatch when the code is another one"):
    assertEquals(
      RefusalVerdict.of(ExpectedOutcome.RejectedWith("SLOT_TAKEN"), List(handlerThrew)),
      RefusalVerdict.WrongCode("SLOT_TAKEN")
    )

  test("`RejectedWith` stays exact: the same code twice is not one error carrying it"):
    assertEquals(
      RefusalVerdict.of(ExpectedOutcome.RejectedWith("SLOT_TAKEN"), List(slotTaken, slotTaken)),
      RefusalVerdict.WrongCode("SLOT_TAKEN")
    )

class OperationCrashedMessageSpec extends munit.FunSuite:

  private def crashed(errors: List[OperationError]): SimulatorError.OperationCrashed =
    SimulatorError.OperationCrashed(
      0,
      ".command X",
      "X",
      NonEmptyList.fromListUnsafe(errors.collect { case OperationError.Defect(code, _) => code }),
      errors
    )

  test("a crash with one error suggests the exact RejectedWith that asserts it"):
    val message = crashed(List(OperationError.defect(DefectCode.MissingSecret, "KEY"))).message
    assert(clue(message).contains("""RejectedWith("MISSING_SECRET")"""))
    assert(clue(message).contains("MISSING_SECRET: KEY"))

  test("a crash with several errors suggests no RejectedWith, which needs exactly one error"):
    val message = crashed(
      List(
        OperationError.defect(DefectCode.CaptureSourceFieldMissing, "a"),
        OperationError.defect(DefectCode.CaptureSourceFieldMissing, "b")
      )
    ).message
    assert(!clue(message).contains("RejectedWith("))

/** The success-side twin, shared by the same two paths. */
class SuccessVerdictSpec extends munit.FunSuite:

  test("a step that demanded success carries on"):
    assertEquals(SuccessVerdict.of(ExpectedOutcome.Succeeds), SuccessVerdict.Expected)

  test("a step that named a code reports the refusal that never came, with the code"):
    assertEquals(
      SuccessVerdict.of(ExpectedOutcome.RejectedWith("SLOT_TAKEN")),
      SuccessVerdict.RefusalMissing("SLOT_TAKEN")
    )

  test("a step that named no code reports only that the app allowed the operation"):
    assertEquals(SuccessVerdict.of(ExpectedOutcome.Rejected), SuccessVerdict.AnyRefusalMissing)

/** The command half of the rule, end to end — the query half is in [[SimulatorQuerySpec]]. */
class SimulatorCrashRefusalSpec extends SalonScenarioSuite:

  test("a handler that THROWS does not satisfy `Rejected` — the app decided nothing"):
    failureOf(
      seededSalon
        .commandExpecting("owner", ExplodeCommand("kaboom"), expecting = ExpectedOutcome.Rejected)
    ).map {
      case crashed: SimulatorError.OperationCrashed =>
        assertEquals(crashed.operationName, "ExplodeCommand")
        assertEquals(crashed.defectCodes.toList, List(DefectCode.HandlerThrew))
        assertEquals(crashed.stepDescription, ".command ExplodeCommand")
        assert(clue(crashed.message).contains("""RejectedWith("HANDLER_THREW")"""))
      case other => fail(s"expected the crash refusal, got ${other.message}")
    }

  test("naming HANDLER_THREW is still how a step asserts a crash on purpose"):
    traceOf(
      seededSalon.commandExpecting(
        "owner",
        ExplodeCommand("kaboom"),
        expecting = ExpectedOutcome.RejectedWith("HANDLER_THREW")
      )
    ).map { trace =>
      assertEquals(trace.rejections.map(_.errors.map(_.code)), List(List("HANDLER_THREW")))
    }

  test("`Rejected` still accepts a refusal the app really decided"):
    traceOf(
      seededSalon.commandExpecting(
        "owner",
        CreateServiceCommand("Barba", 0),
        expecting = ExpectedOutcome.Rejected
      )
    ).map { trace =>
      assertEquals(trace.rejections.map(_.errors.map(_.code)), List(List("NONPOSITIVE_MINUTES")))
    }
