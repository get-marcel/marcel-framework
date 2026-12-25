package marcel.cli.contract.rules

import cats.data.NonEmptyList
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import munit.FunSuite

final class EntityValidationSpec extends FunSuite:

  test("custom visibility must reference a described access rule") {
    val query = UseCase.ExternalQuery(
      "list-matches",
      "Listar partidas",
      "ListMatchesQuery",
      description = Some("Lista as partidas do jogador."),
      result = ValueShape.Bool,
      access = Access.Authenticated
    )
    val entity = Entity(
      "match",
      "Partida",
      "Match",
      "Partida entre dois jogadores.",
      List(Field("round", "Rodada", ValueShape.Text())),
      visibility = Visibility.Custom("match-participants")
    )
    val page = UseCase.Navigation(
      "matches-page",
      "Partidas",
      "MatchesPage",
      route = "/partidas",
      description = Some("Mostra as partidas do jogador."),
      uses = List(query.id)
    )
    def documentWith(rule: Rule): ContractDocument = ContractFixtures.initializedDocument.copy(
      model = ContractModel(entities = List(entity)),
      domains = List(Domain("matches", None, None, List(query, page), List(rule), Nil))
    )

    val notAccess = Rule(
      "match-participants",
      "Só os participantes veem a partida",
      Some("Only the two players of a match can read it."),
      List(query.id),
      RuleSeverity.Blocking,
      Enforcement.Validation("MATCH_PARTICIPANTS_ONLY")
    )
    assertEquals(
      ContractFixtures.findingsOf(documentWith(notAccess)),
      List(ContractCode.VisibilityRuleNotAccess -> "model.entities[0].visibility.rule")
    )

    val undescribed = notAccess.copy(
      description = Some("  "),
      enforcement =
        NonEmptyList.of(Enforcement.AccessRule("match-participants", "MATCH_PARTICIPANTS_ONLY"))
    )
    assertEquals(
      ContractFixtures.findingsOf(documentWith(undescribed)),
      List(ContractCode.VisibilityRuleDescriptionRequired -> "model.entities[0].visibility.rule")
    )
    val undescribedIssues = ContractFixtures.issuesOf(documentWith(undescribed))
    assertEquals(
      undescribedIssues.map(issue => issue.code -> issue.message),
      List(
        ContractCode.VisibilityRuleDescriptionRequired ->
          "visibility rule 'match-participants' description cannot be blank"
      )
    )
    assert(undescribedIssues.forall(_.hint.exists(_.contains("who can read which rows"))))

    val withoutDescriptionIssues =
      ContractFixtures.issuesOf(documentWith(undescribed.copy(description = None)))
    assertEquals(
      withoutDescriptionIssues.map(issue => issue.code -> issue.message),
      List(
        ContractCode.VisibilityRuleDescriptionRequired ->
          "visibility rule 'match-participants' has no description"
      )
    )
    assert(withoutDescriptionIssues.forall(_.hint.exists(_.contains("who can read which rows"))))
    assert(withoutDescriptionIssues.forall(_.hint.forall(!_.contains("Unicode separators"))))

    val described = undescribed.copy(description = notAccess.description)
    assertEquals(ContractFixtures.findingsOf(documentWith(described)), Nil)
  }

  private def userReferenceContract(matchEntity: Entity): ContractDocument =
    ContractFixtures.initializedDocument.copy(
      model = ContractModel(entities = List(matchEntity)),
      domains = List(Domain("main", None, None, Nil, Nil, Nil))
    )

  private val ownedMatch = Entity(
    "match",
    "Match",
    "Match",
    "A game between two players.",
    fields = List(
      Field("creatorId", "Creator", ValueShape.Reference("user")),
      Field("opponentId", "Opponent", ValueShape.Reference("user"))
    ),
    ownership = Some(Ownership("creatorId")),
    visibility = Visibility.Authenticated
  )

  test("an entity's blank title and description are each reported") {
    val blank = ownedMatch.copy(title = " ", description = " ")
    assertEquals(
      ContractFixtures.findingsOf(userReferenceContract(blank)),
      List(
        ContractCode.TitleRequired -> "model.entities[0].title",
        ContractCode.DescriptionRequired -> "model.entities[0].description"
      )
    )
  }

  test("a field may reference the system entity user, and ownership may point at it") {
    assertEquals(ContractFixtures.issuesOf(userReferenceContract(ownedMatch)), Nil)
  }

  test("the owner field must be a required reference to user") {
    def issuesFor(ownerField: Field): List[Diagnostic] =
      val entity = ownedMatch.copy(fields = ownerField :: ownedMatch.fields.tail)
      ContractFixtures.issuesOf(userReferenceContract(entity))

    List(
      Field("creatorId", "Creator", ValueShape.Text()),
      Field("creatorId", "Creator", ValueShape.Reference("user"), required = false),
      Field("creatorId", "Creator", ValueShape.Reference("match"))
    ).foreach { ownerField =>
      val issues = issuesFor(ownerField)
      assertEquals(
        issues.map(issue => (issue.code, issue.path, issue.message)),
        List(
          (
            ContractCode.OwnerFieldNotUserReference,
            "model.entities[0].ownership.ownerField",
            "owner field 'creatorId' must be a required reference to 'user'"
          )
        )
      )
      assert(issues.forall(_.hint.exists(_.contains("stamps the owner"))), issues)
    }
  }

  test("every repeat of a field name is reported, never its first declaration") {
    val note = Field("note", "Nota", ValueShape.Text())
    val repeated = ownedMatch.copy(fields = ownedMatch.fields ++ List(note, note, note))
    assertEquals(
      ContractFixtures.findingsOf(userReferenceContract(repeated)),
      List(
        ContractCode.DuplicateField -> "model.entities[0].fields[3].name",
        ContractCode.DuplicateField -> "model.entities[0].fields[4].name"
      )
    )
  }

  test("an app cannot declare an entity named after the system entity") {
    val shadowing = ownedMatch.copy(id = "user", ref = "User", ownership = None)
    assertEquals(
      ContractFixtures.findingsOf(userReferenceContract(shadowing)),
      List(
        ContractCode.ReservedEntityId -> "model.entities[0].id",
        ContractCode.ReservedEntityRef -> "model.entities[0].ref"
      )
    )
  }
