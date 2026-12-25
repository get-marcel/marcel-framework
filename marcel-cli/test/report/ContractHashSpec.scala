package marcel.cli.report

import io.circe.syntax.*
import munit.FunSuite

final class ContractHashSpec extends FunSuite:

  test("the hash is the lowercase sha256 hex of the file's UTF-8 bytes") {
    assertEquals(
      ContractHash.of("").hex,
      "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
    )
    assertEquals(
      ContractHash.of("ção").hex,
      "4ab2d81279c483cb89ff8224683c386fc9ad7837c9fe19a3f6c32af25384bdaf"
    )
  }

  test("the report carries the hash as its hex string") {
    val report = ContractReport.from(Some(ContractHash.of("{}")), Nil)
    assertEquals(
      report.asJson.hcursor.get[String]("contractHash"),
      Right("44136fa355b3678a1146ad16f7e8649e94fb4fc21fe77e8310c060f61caaff8a")
    )
  }
