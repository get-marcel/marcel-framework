package marcel.cli.contract

import cats.data.NonEmptyList
import io.circe.parser.decode
import io.circe.syntax.*
import marcel.cli.contract.load.JsonSchemaCheck
import marcel.cli.contract.model.*
import marcel.cli.i18n.TranslatableContractText
import marcel.cli.report.ContractCode
import munit.FunSuite

import java.nio.file.{Files, Path}

final class RequestEffectTitleSpec extends FunSuite:
  private val title = NonBlankText.unsafe("Create Stripe checkout")
  private val effect = Effect.RequestEffect("CreateStripeCheckoutRequested", title = Some(title))

  private def document(effects: NonEmptyList[Effect]): ContractDocument =
    val previous = ContractFixtures.valid
    previous.copy(domains =
      previous.domains.map(domain =>
        domain.copy(cases = domain.cases.map {
          case command: UseCase.Command => command.copy(effects = effects)
          case useCase => useCase
        })
      )
    )

  test("previous persisted request effects read without a title") {
    val raw = Files.readString(Path.of("marcel-cli/test/fixtures/request-effect-v10.json"))
    assertEquals(decode[Effect](raw), Right(Effect.RequestEffect("CreateStripeCheckoutRequested")))
  }

  private def assertSchemaValid(document: ContractDocument)(using munit.Location): Unit =
    JsonSchemaCheck.run(
      Path.of("framework/contract/app-contract.schema.json"),
      ContractFixtures.json(document)
    ) match
      case JsonSchemaCheck.Outcome.Checked(violations) => assertEquals(violations, Nil)
      case JsonSchemaCheck.Outcome.ToolFailed(message) => fail(message)

  test("own action titles round trip") {
    assertEquals((effect: Effect).asJson.as[Effect], Right(effect))
  }

  test("own action titles reject blank prose") {
    val blank = (effect: Effect).asJson.mapObject(_.add("title", " \u200b ".asJson))
    assert(blank.as[Effect].isLeft)
  }

  test("the canonical schema accepts titled requests") {
    assertSchemaValid(document(NonEmptyList.one(effect)))
  }

  test("the canonical schema accepts legacy untitled requests") {
    assertSchemaValid(document(NonEmptyList.one(effect.copy(title = None))))
  }

  test("one effect reference has one authored title across commands") {
    val consistent = document(NonEmptyList.one(effect))
    def withStaffTitle(staffTitle: Option[NonBlankText]): ContractDocument =
      consistent.copy(domains =
        consistent.domains.map(domain =>
          domain.copy(cases = domain.cases.map {
            case command: UseCase.Command if command.id == "staff-cancel" =>
              command.copy(effects = NonEmptyList.one(effect.copy(title = staffTitle)))
            case useCase => useCase
          })
        )
      )
    val conflicting = withStaffTitle(Some(NonBlankText.unsafe("Start payment")))
    val conflicts = ContractFixtures
      .issuesOf(conflicting)
      .filter(_.code == ContractCode.DuplicateEffectTitle)
    assertEquals(conflicts.map(_.path), List("domains"))
    assertEquals(
      conflicts.map(_.message),
      List(
        "request-effect 'CreateStripeCheckoutRequested' has conflicting titles across the contract"
      )
    )
    assertEquals(
      ContractFixtures.issuesOf(consistent).filter(_.code == ContractCode.DuplicateEffectTitle),
      Nil
    )
    assertEquals(
      ContractFixtures
        .issuesOf(withStaffTitle(None))
        .filter(_.code == ContractCode.DuplicateEffectTitle),
      Nil
    )
  }

  test("stable ref keys deduplicate identical titles and preserve untitled duplicates") {
    val repeated = document(NonEmptyList.of(effect, effect))
    val entries = TranslatableContractText
      .entries(ContractFixtures.resolvedOnlyContract(repeated))
      .filter(_.path.render.contains(".effects."))
    assert(entries.nonEmpty)
    assert(entries.forall(_.path.render.endsWith(".effects.CreateStripeCheckoutRequested.title")))
    assert(entries.forall(_.english == title.value))
    assertEquals(entries.map(_.path).distinct.size, entries.size)
    assert(!ContractFixtures.issuesOf(repeated).exists(_.code == ContractCode.DuplicateEffectTitle))
    val untitled = effect.copy(title = None)
    assert(
      !ContractFixtures
        .issuesOf(document(NonEmptyList.of(untitled, untitled)))
        .exists(_.code == ContractCode.DuplicateEffectTitle)
    )
    val conflicting = effect.copy(title = Some(NonBlankText.unsafe("Send email")))
    assert(
      ContractFixtures
        .issuesOf(document(NonEmptyList.of(effect, conflicting)))
        .exists(_.code == ContractCode.DuplicateEffectTitle)
    )
  }
