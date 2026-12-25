package marcel.cli.contract.rules

import cats.data.NonEmptyList
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import munit.FunSuite

final class FieldValidationSpec extends FunSuite:

  test("UNSUPPORTED_FACET is reported at the field that declares it, and never blocks") {
    val entity = Entity(
      "service",
      "Serviço",
      "Service",
      "Um serviço.",
      List(
        Field(
          "durationMinutes",
          "Duração",
          ValueShape.Duration(TimeUnit.Minutes, NumericDomain.Range(Some(15), Some(240)))
        )
      ),
      visibility = Visibility.Authenticated
    )
    val issues = ContractFixtures.issuesOf(
      ContractFixtures.initializedDocument.copy(
        header = Some(ContractFixtures.appHeader("Agenda", "Reservas.", IdentityMode.Mixed)),
        model = ContractModel(entities = List(entity))
      )
    )
    assertEquals(
      issues.map(issue => (issue.code, issue.path, issue.severity)),
      List(
        (ContractCode.UnsupportedFacet, "model.entities[0].fields[0].type.min", Severity.Warning),
        (ContractCode.UnsupportedFacet, "model.entities[0].fields[0].type.max", Severity.Warning)
      )
    )
  }

  test("UNSUPPORTED_FACET on a list of references or enums names the item's Scala type") {
    val level = ContractEnum(
      "skill-level",
      "Nível",
      "SkillLevel",
      "Nível de habilidade.",
      NonEmptyList.of(EnumValue("basic", "Básico", "Basic", "Básico."))
    )
    val customer = Entity(
      "customer",
      "Cliente",
      "Customer",
      "Um cliente.",
      visibility = Visibility.Authenticated
    )
    val team = Entity(
      "team",
      "Equipe",
      "Team",
      "Uma equipe.",
      List(
        Field(
          "members",
          "Membros",
          ValueShape.ListOf(ValueShape.Reference("customer"), minItems = Some(1))
        ),
        Field(
          "levels",
          "Níveis",
          ValueShape.ListOf(ValueShape.EnumRef("skill-level"), minItems = Some(1))
        )
      ),
      visibility = Visibility.Authenticated
    )
    val issues = ContractFixtures.issuesOf(
      ContractFixtures.initializedDocument.copy(
        header = Some(ContractFixtures.appHeader("Agenda", "Reservas.", IdentityMode.Mixed)),
        model = ContractModel(entities = List(customer, team), enums = List(level))
      )
    )
    assertEquals(
      issues.map(issue => (issue.code, issue.path, issue.message)),
      List(
        (
          ContractCode.UnsupportedFacet,
          "model.entities[1].fields[0].type.minItems",
          "'minItems' is declared but List[RefTo[Customer]] does not carry it; the app only " +
            "honours it if the handler re-implements it by hand"
        ),
        (
          ContractCode.UnsupportedFacet,
          "model.entities[1].fields[1].type.minItems",
          "'minItems' is declared but List[SkillLevel] does not carry it; the app only honours " +
            "it if the handler re-implements it by hand"
        )
      )
    )
  }

  test("every range must be ordered; an allowed-value set is the schema's to check") {
    val reversed = List(
      ValueShape.Integer(NumericDomain.Range(Some(240), Some(15))),
      ValueShape.Duration(TimeUnit.Minutes, NumericDomain.Range(Some(240), Some(15))),
      ValueShape.Text(minLength = Some(5), maxLength = Some(1)),
      ValueShape.Decimal(min = Some(BigDecimal(2)), max = Some(BigDecimal(1))),
      ValueShape
        .Money(ContractFixtures.currency("BRL"), minCents = Some(200), maxCents = Some(100)),
      ValueShape.ListOf(ValueShape.Bool, Some(3), Some(1))
    )
    val ordered = List(
      ValueShape.Integer(NumericDomain.Range(Some(15), Some(240))),
      ValueShape.Duration(TimeUnit.Minutes, NumericDomain.Range(Some(15), None)),
      ValueShape.Integer(NumericDomain.Unbounded),
      ValueShape.Duration(
        TimeUnit.Minutes,
        NumericDomain.Allowed(AllowedValueSet.unsafe(15, 30, 45, 60, 90))
      ),
      ValueShape.Text(minLength = Some(1), maxLength = Some(1)),
      ValueShape.ListOf(ValueShape.Bool, Some(1), None)
    )
    def rangeFindings(shapes: List[ValueShape]): List[(String, String)] =
      val fields = shapes.zipWithIndex.map((shape, index) => Field(s"value$index", "Valor", shape))
      val entity =
        Entity(
          "sample",
          "Amostra",
          "Sample",
          "Uma amostra.",
          fields,
          visibility = Visibility.Authenticated
        )
      ContractFixtures
        .issuesOf(ContractFixtures.initializedDocument.copy(model = ContractModel(List(entity))))
        .collect {
          case issue if issue.code == ContractCode.InvalidRange => issue.path -> issue.message
        }
    val nested = List(
      ValueShape.ListOf(ValueShape.Integer(NumericDomain.Range(Some(9), Some(1)))),
      ValueShape.ObjectOf(
        List(Field("inner", "Interno", ValueShape.Text(minLength = Some(5), maxLength = Some(1))))
      )
    )
    assertEquals(
      rangeFindings(reversed ++ nested),
      List(
        "model.entities[0].fields[0].type" -> "integer min cannot exceed max",
        "model.entities[0].fields[1].type" -> "duration min cannot exceed max",
        "model.entities[0].fields[2].type" -> "invalid text length range",
        "model.entities[0].fields[3].type" -> "decimal min cannot exceed max",
        "model.entities[0].fields[4].type" -> "money min cannot exceed max",
        "model.entities[0].fields[5].type" -> "invalid list size range",
        "model.entities[0].fields[6].type.items" -> "integer min cannot exceed max",
        "model.entities[0].fields[7].type.fields[0].type" -> "invalid text length range"
      )
    )
    assertEquals(rangeFindings(ordered), Nil)
  }

  test("a field's label cannot be blank, at any depth") {
    def labelled(label: String): ContractDocument =
      val entity = Entity(
        "sample",
        "Amostra",
        "Sample",
        "Uma amostra.",
        List(
          Field("name", label, ValueShape.Text()),
          Field(
            "detail",
            "Detalhe",
            ValueShape.ObjectOf(List(Field("note", label, ValueShape.Text())))
          )
        ),
        visibility = Visibility.Authenticated
      )
      ContractFixtures.initializedDocument.copy(model = ContractModel(List(entity)))
    assertEquals(
      ContractFixtures.findingsOf(labelled(" ")),
      List(
        ContractCode.LabelRequired -> "model.entities[0].fields[0].label",
        ContractCode.LabelRequired -> "model.entities[0].fields[1].type.fields[0].label"
      )
    )
    assertEquals(ContractFixtures.issuesOf(labelled("Rótulo")), Nil)
  }
