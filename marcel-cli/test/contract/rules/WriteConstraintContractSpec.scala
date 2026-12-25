package marcel.cli.contract.rules

import cats.data.{NonEmptyList, NonEmptySet}
import io.circe.syntax.*
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import munit.FunSuite

class WriteConstraintContractSpec extends FunSuite:
  import ContractFixtures.BookingHours.{document, entity, rule}

  test("one blocking rule may combine fail-fast validation and authoritative write constraint") {
    assertEquals(ContractFixtures.issuesOf(document), Nil)
    val decoded = document.asJson.as[ContractDocument].fold(error => fail(error.message), identity)
    assertEquals(decoded.domains.head.rules.head.enforcement, rule.enforcement)
    assert(
      document.asJson.hcursor
        .downField("domains")
        .downArray
        .downField("rules")
        .downArray
        .downField("enforcement")
        .focus
        .exists(_.isArray)
    )
  }

  test("write constraint enforcement validates its code and fields") {
    def withConstraint(constraint: Enforcement.WriteConstraint): ContractDocument =
      document.copy(domains =
        document.domains.map(domain =>
          domain.copy(rules = domain.rules.map(_.copy(enforcement = NonEmptyList.of(constraint))))
        )
      )
    val codes = ContractFixtures
      .issuesOf(
        withConstraint(
          Enforcement.WriteConstraint(
            "not-upper",
            entity.id,
            NonEmptySet.of(ContractMutationVerb.Update),
            Nil
          )
        )
      )
      .map(_.code)
      .toSet
    assert(codes(ContractCode.InvalidErrorCode), codes)
    assertEquals(
      ContractFixtures
        .issuesOf(
          withConstraint(
            Enforcement.WriteConstraint(
              "CODE",
              entity.id,
              NonEmptySet.of(ContractMutationVerb.Update),
              List("gone")
            )
          )
        )
        .map(issue => issue.code -> issue.path),
      List(ContractCode.UnknownFieldRef -> "domains[0].rules[0].enforcement.fields")
    )
  }
