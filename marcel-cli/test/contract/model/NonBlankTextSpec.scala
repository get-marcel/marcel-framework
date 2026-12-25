package marcel.cli.contract.model

import marcel.cli.contract.ContractFixtures
import munit.FunSuite

final class NonBlankTextSpec extends FunSuite:

  test("isBlank holds exactly when every code point is a separator, control or format") {
    ContractFixtures.blankProse.foreach(blank => assert(NonBlankText.isBlank(blank), blank))
    ContractFixtures.nonBlankProse.foreach(text => assert(!NonBlankText.isBlank(text), text))
  }

  test("parse rejects blank prose and keeps non-blank prose unchanged, padding included") {
    ContractFixtures.blankProse.foreach { blank =>
      assert(NonBlankText.parse(blank).isLeft, blank.map(_.toInt))
    }
    ContractFixtures.nonBlankProse.foreach { text =>
      assertEquals(NonBlankText.parse(text).map(_.value), Right(text))
    }
  }
