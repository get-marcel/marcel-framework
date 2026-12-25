package marcel.cli.contract.rules

import cats.data.NonEmptyList
import marcel.cli.contract.*
import marcel.cli.contract.model.*
import marcel.cli.report.*
import munit.FunSuite

final class IdentityValidationSpec extends FunSuite:
  private val publicOnly = ContractFixtures.initializedWithIdentity(IdentityMode.PublicOnly)

  private def findings(document: ContractDocument): List[(DiagnosticCode, String, String)] =
    IdentityValidation
      .diagnostics(document)
      .map(diagnostic => (diagnostic.code, diagnostic.path, diagnostic.message))

  private def pascal(id: String): String = id.split('-').map(_.capitalize).mkString

  private def entity(id: String, visibility: Visibility): Entity =
    Entity(id, id, pascal(id), s"A $id.", visibility = visibility)

  private val event = NonEmptyList.one(Effect.EmitEvent("Happened"))

  private def command(
      id: String,
      access: Access,
      effects: NonEmptyList[Effect] = event
  ): UseCase.Command =
    UseCase.Command(
      id,
      id,
      s"${pascal(id)}Command",
      effects = effects,
      description = Some(s"Runs $id."),
      access = access
    )

  test("public-only permits public and hidden data, public cases and driven transitions") {
    val status = ContractEnum(
      "item-status",
      "Item status",
      "ItemStatus",
      "Where an item stands.",
      NonEmptyList.of(
        EnumValue("open", "Open", "Open", "Open."),
        EnumValue("closed", "Closed", "Closed", "Closed.")
      )
    )
    val close = Transition(
      "close",
      NonEmptyList.one("open"),
      "closed",
      "ItemCloseCommand",
      access = Access.Authenticated
    )
    val item = Entity(
      "item",
      "Item",
      "Item",
      "An item.",
      fields = List(Field("status", "Status", ValueShape.EnumRef(status.id))),
      visibility = Visibility.Public,
      lifecycle = Some(Lifecycle("status", status.id, "open", List(close))),
      recordKind = RecordKind.LifecycleRecord
    )
    val closeItem = command(
      "close-item",
      Access.Public,
      NonEmptyList.one(Effect.Transition(item.id, close.id))
    )
    val hidden = entity("audit", Visibility.Hidden)
    val page = UseCase.Navigation(
      "home",
      "Home",
      "HomePage",
      route = "/",
      description = Some("Shows the app."),
      access = Access.Public
    )
    val document = publicOnly.copy(
      model = ContractModel(entities = List(item, hidden), enums = List(status)),
      domains = List(Domain("main", None, None, List(closeItem, page), Nil, Nil))
    )

    assertEquals(findings(document), Nil)
    assertEquals(ContractFixtures.issuesOf(document), Nil)
  }

  test("logged-in and mixed contracts keep their existing access vocabulary") {
    val privateEntity = entity("private-item", Visibility.Owner)
    val role = Role("admin", "Admin", "admin", "May administer the app.")
    val cases = List(command("manage", Access.Authenticated))
    val restricted = ContractModel(entities = List(privateEntity), roles = List(role))

    List(IdentityMode.LoggedIn, IdentityMode.Mixed).foreach { identity =>
      val document = ContractFixtures
        .initializedWithIdentity(identity)
        .copy(
          model = restricted,
          domains = List(Domain("main", None, None, cases, Nil, Nil))
        )
      assertEquals(findings(document), Nil)
    }
  }

  test("public-only reports each account role and account-bound entity visibility") {
    val role = Role("admin", "Admin", "admin", "May administer the app.")
    val document = publicOnly.copy(model =
      ContractModel(
        entities = List(
          entity("public-item", Visibility.Public),
          entity("audit", Visibility.Hidden),
          entity("members", Visibility.Authenticated),
          entity("owned", Visibility.Owner),
          entity("selected", Visibility.Custom("published-items"))
        ),
        roles = List(role)
      )
    )

    assertEquals(
      findings(document),
      List(
        (
          ContractCode.PublicOnlyRoleForbidden,
          "model.roles[0]",
          "public-only app cannot declare account role 'admin'"
        ),
        (
          ContractCode.PublicOnlyVisibilityForbidden,
          "model.entities[2].visibility",
          "public-only app entity 'members' cannot use 'authenticated' visibility"
        ),
        (
          ContractCode.PublicOnlyVisibilityForbidden,
          "model.entities[3].visibility",
          "public-only app entity 'owned' cannot use 'owner' visibility"
        )
      )
    )
  }

  test("public-only rejects actor-derived ownership but permits ordinary user references") {
    val owner = Field("creatorId", "Creator", ValueShape.Reference("user"))
    val viewer = Field("viewerId", "Viewer", ValueShape.Reference("user"))
    val owned = entity("owned", Visibility.Public).copy(
      fields = List(owner),
      ownership = Some(Ownership(owner.name))
    )
    val referenced = entity("referenced", Visibility.Public).copy(fields = List(viewer))
    val document = publicOnly.copy(model = ContractModel(entities = List(owned, referenced)))

    assertEquals(
      findings(document),
      List(
        (
          ContractCode.PublicOnlyOwnershipForbidden,
          "model.entities[0].ownership",
          "public-only app entity 'owned' cannot use actor-derived ownership"
        )
      )
    )
  }

  test("public-only reports account-bound cases at every depth and permits custom rules") {
    val cases = List(
      command(
        "parent",
        Access.Authenticated
      ).copy(subcases =
        List(
          command("scoped-child", Access.Scoped(NonEmptyList.one("admin"))),
          command("owned-child", Access.Owner("itemId", "item")),
          command("custom-child", Access.Custom("members-only"))
        )
      ),
      command("open", Access.Public)
    )
    val document = publicOnly.copy(domains = List(Domain("main", None, None, cases, Nil, Nil)))

    assertEquals(
      findings(document),
      List(
        (
          ContractCode.PublicOnlyAccessForbidden,
          "domains[0].cases[0].access",
          "public-only app use case 'parent' cannot use 'authenticated' access"
        ),
        (
          ContractCode.PublicOnlyAccessForbidden,
          "domains[0].cases[0].subcases[0].access",
          "public-only app use case 'scoped-child' cannot use 'scoped' access"
        ),
        (
          ContractCode.PublicOnlyAccessForbidden,
          "domains[0].cases[0].subcases[1].access",
          "public-only app use case 'owned-child' cannot use 'owner' access"
        )
      )
    )
  }

  test("public-only checks account-bound transition doors but ignores custom and driven edges") {
    val directAccesses = List[Access](
      Access.Authenticated,
      Access.Scoped(NonEmptyList.one("admin")),
      Access.Owner("ownerId", "item"),
      Access.Custom("members-only"),
      Access.Public
    )
    val directTransitions = directAccesses.zipWithIndex.map { (access, index) =>
      Transition(
        s"direct-$index",
        NonEmptyList.one("open"),
        "closed",
        s"ItemDirect${index}Command",
        access = access
      )
    }
    val driven = Transition(
      "driven",
      NonEmptyList.one("open"),
      "closed",
      "ItemDrivenCommand",
      access = Access.Custom("members-only")
    )
    val item = Entity(
      "item",
      "Item",
      "Item",
      "An item.",
      visibility = Visibility.Public,
      lifecycle = Some(
        Lifecycle("status", "item-status", "open", driven :: directTransitions)
      )
    )
    val drive = command(
      "drive",
      Access.Public,
      NonEmptyList.one(Effect.Transition("item", "driven"))
    )
    val document = publicOnly.copy(
      model = ContractModel(entities = List(item)),
      domains = List(Domain("main", None, None, List(drive), Nil, Nil))
    )

    assertEquals(
      findings(document),
      List(
        (
          ContractCode.PublicOnlyAccessForbidden,
          "model.entities[0].lifecycle.transitions[1].access",
          "public-only app direct transition door 'direct-0' cannot use 'authenticated' access"
        ),
        (
          ContractCode.PublicOnlyAccessForbidden,
          "model.entities[0].lifecycle.transitions[2].access",
          "public-only app direct transition door 'direct-1' cannot use 'scoped' access"
        ),
        (
          ContractCode.PublicOnlyAccessForbidden,
          "model.entities[0].lifecycle.transitions[3].access",
          "public-only app direct transition door 'direct-2' cannot use 'owner' access"
        )
      )
    )
  }

  test("public-only admits people by invitation only") {
    val signUps = List(
      EntryPolicyDeclaration.OpenSignUp(Nil) -> "open-sign-up",
      EntryPolicyDeclaration.ApprovalRequired(Nil, Nil) -> "approval-required"
    )
    signUps.foreach { (entry, kind) =>
      val policy = ContractFixtures.inviteOnlyPolicy.copy(entry = entry)
      assertEquals(
        findings(publicOnly.copy(accessPolicy = Some(policy))),
        List(
          (
            ContractCode.PublicOnlySignUpForbidden,
            "accessPolicy.entry",
            s"public-only app cannot use '$kind' entry"
          )
        )
      )
    }
    assertEquals(findings(publicOnly), Nil)
  }
