package marcel.cli.contract.model

import marcel.cli.report.*
import munit.FunSuite

final class DeclaredIdSpec extends FunSuite:

  test("duplicates reports each repeat of an id at the repeat's path, never the first") {
    val duplicates = DeclaredId.duplicates(
      List(
        DeclaredId("a", "x[0]"),
        DeclaredId("b", "x[1]"),
        DeclaredId("a", "x[2]"),
        DeclaredId("a", "x[3]")
      ),
      ContractCode.DuplicateRoleId
    )
    assertEquals(
      duplicates.map(duplicate => (duplicate.code, duplicate.path, duplicate.message)),
      List(
        (ContractCode.DuplicateRoleId, "x[2]", "duplicate id/ref 'a'"),
        (ContractCode.DuplicateRoleId, "x[3]", "duplicate id/ref 'a'")
      )
    )
    assertEquals(
      DeclaredId.duplicates(
        List(DeclaredId("a", "x[0]"), DeclaredId("b", "x[1]")),
        ContractCode.DuplicateRoleId
      ),
      Nil
    )
  }
