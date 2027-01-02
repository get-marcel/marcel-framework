package marcel.test

import marcel.core.Rejection
import marcel.handlers.PureHandler
import munit.FunSuite

class CommandHandlerSpec extends FunSuite:
  import RejectionSpec.*

  private object SaveExpenseHandler extends PureHandler(SaveExpense)

  test("a handler shows a refusal as its spec does"):
    val blocked = Rejection.of[SaveExpense](budgetBlocked)
    assertEquals(
      SaveExpenseHandler.whenRejectedShows(SaveExpense(1, None, ""), blocked),
      blocked.at(_.amount, _.overrideReason)
    )
