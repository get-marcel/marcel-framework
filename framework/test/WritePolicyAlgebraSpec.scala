package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.async.*
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.values.*
import marcel.i18n.Messages
import munit.FunSuite
import marcel.i18n.TestMessages

/** Direct unit coverage of the write-authorization algebra itself: `WriteRule.forVerb` / `perVerb`
  * / `assignedTo` / `frameworkOnly`, `WriteRuleEntry.authorizeJson`,
  * `WriteRules.allowsScopeGrants`, and every `WriteRowGate` implementation of `check` /
  * `checkUserScopes` / `allowsOwnerReassignment` / `enforcesRowPolicies`.
  *
  * `WritePolicySpec` exercises the same algebra end-to-end through the runtime; this spec pins each
  * function's contract on its own, deny cases included, so an authorization regression fails here
  * with the offending code instead of hiding behind a runtime flow.
  */
class WritePolicyAlgebraSpec extends FunSuite:

  @ownedBy("ownerId")
  case class Memo(
      id: RefTo[Memo],
      createdAt: Instant,
      updatedAt: Instant,
      title: String,
      ownerId: RefTo[User]
  ) extends Entity[Memo] derives MarcelCodec, MarcelEntity:
    def owner(using db: TypedDb[Any]): Option[User] = ownerId.resolve

  case class Ticket(
      id: RefTo[Ticket],
      createdAt: Instant,
      updatedAt: Instant,
      subject: String,
      assigneeId: RefTo[User]
  ) extends Entity[Ticket] derives MarcelCodec, MarcelEntity:
    def assignee(using db: TypedDb[Any]): Option[User] = assigneeId.resolve

  private val memoDef: EntityDef[Memo] = MarcelEntity.of[Memo]
  private val ticketDef: EntityDef[Ticket] = MarcelEntity.of[Ticket]
  private val userDef: EntityDef[User] = User.marcelEntity.entityDef

  private val secretVaultName = EntityName("__marcel.secret_vault")
  private val secretVaultDef: EntityDef[Json] =
    EntityDef[Json](
      name = secretVaultName,
      fields = Map("token" -> FieldDef.Str(required = true)),
      system = true
    )

  private val aliceRef = RefTo[User]("019e2188-aaaa-7000-8000-00000000a11c")
  private val bobRef = RefTo[User]("019e2188-bbbb-7000-8000-00000000b0b0")
  private val manageMembers = PermissionScope("members:manage")

  private def user(id: RefTo[User], scopes: PermissionScope*): User =
    User(
      id = id,
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      email = Email.unsafe(s"${id.value.takeRight(4)}@example.com"),
      isActive = true,
      scopes = PermissionScopes(scopes.toSet)
    )

  private val alice = user(aliceRef)
  private val bob = user(bobRef)
  private val aliceTheGrantor = user(aliceRef, manageMembers)

  private val aliceMemo =
    Memo(RefTo[Memo]("memo-1"), Instant.EPOCH, Instant.EPOCH, "alice's memo", aliceRef)

  private val ticketForAlice =
    Ticket(RefTo[Ticket]("ticket-1"), Instant.EPOCH, Instant.EPOCH, "printer on fire", aliceRef)

  private def rowOf[A](value: A)(using ed: EntityDef[A]): EntityInstance =
    encodeAsMap(value)(using ed.encoder)

  private val undecodableRow: EntityInstance = Map("title" -> Json.fromString("no id, no owner"))

  private def ctxFor(actor: Option[User]): AccessCtx[Any, Unit] =
    AccessCtx(actor, TypedDb.detached[Any](Map.empty), ())

  private def codesOf(errors: List[OperationError]): List[String] =
    errors.map(OperationError.code)

  private def writerCodesOf(errors: List[WriterError]): List[String] = errors.map(_.code)

  private val memoRules: WriteRules[Any, Unit] =
    WriteRules.unsafe[Any, Unit](WriteRule.ownedBy[Memo])

  private val verbProbe: WriteRule[Any, Unit, Ticket] =
    WriteRule[Any, Unit, Ticket](
      create = AccessRule.deny("CREATE_BRANCH", app.Copy.createBranch),
      update = AccessRule.deny("UPDATE_BRANCH", app.Copy.updateBranch),
      delete = AccessRule.deny("DELETE_BRANCH", app.Copy.deleteBranch)
    )

  test("forVerb selects the create rule for WriteVerb.Create"):
    assertEquals(
      codesOf(verbProbe.forVerb(WriteVerb.Create).authorize(ticketForAlice, ctxFor(Some(alice)))),
      List("CREATE_BRANCH")
    )

  test("forVerb selects the update rule for WriteVerb.Update"):
    assertEquals(
      codesOf(verbProbe.forVerb(WriteVerb.Update).authorize(ticketForAlice, ctxFor(Some(alice)))),
      List("UPDATE_BRANCH")
    )

  test("forVerb selects the delete rule for WriteVerb.Delete"):
    assertEquals(
      codesOf(verbProbe.forVerb(WriteVerb.Delete).authorize(ticketForAlice, ctxFor(Some(alice)))),
      List("DELETE_BRANCH")
    )

  private val perVerbEntry: WriteRuleEntry[Any, Unit, Ticket] =
    WriteRule.perVerb[Any, Unit, Ticket](
      create = AccessRule.authenticated,
      update = AccessRule.sameUser[Any, Ticket](_.assigneeId),
      delete = AccessRule.deny("DELETE_DISABLED", app.Copy.ticketsAreNeverDeleted)
    )

  test("perVerb binds the entry to the entity def of its rule target"):
    assertEquals(perVerbEntry.entityName, ticketDef.name)

  test("perVerb lets any authenticated actor create while the update rule still guards the row"):
    val ticketRow = rowOf(ticketForAlice)(using ticketDef)
    assertEquals(perVerbEntry.authorizeJson(WriteVerb.Create, ticketRow, ctxFor(Some(bob))), Nil)
    assertEquals(
      codesOf(perVerbEntry.authorizeJson(WriteVerb.Update, ticketRow, ctxFor(Some(bob)))),
      List("NOT_OWNER")
    )

  test("perVerb applies the delete rule independently of create and update"):
    val ticketRow = rowOf(ticketForAlice)(using ticketDef)
    assertEquals(
      codesOf(perVerbEntry.authorizeJson(WriteVerb.Delete, ticketRow, ctxFor(Some(alice)))),
      List("DELETE_DISABLED")
    )

  private val ownedMemoEntry: WriteRuleEntry[Any, Any, Memo] = WriteRule.ownedBy[Memo]

  test("authorizeJson permits the row owner"):
    assertEquals(
      ownedMemoEntry.authorizeJson(
        WriteVerb.Update,
        rowOf(aliceMemo)(using memoDef),
        ctxFor(Some(alice))
      ),
      Nil
    )

  test("authorizeJson rejects a row owned by a different user with NOT_OWNER"):
    assertEquals(
      codesOf(
        ownedMemoEntry.authorizeJson(
          WriteVerb.Delete,
          rowOf(aliceMemo)(using memoDef),
          ctxFor(Some(bob))
        )
      ),
      List("NOT_OWNER")
    )

  test("authorizeJson rejects an anonymous actor with REQUIRES_LOGIN"):
    assertEquals(
      codesOf(
        ownedMemoEntry.authorizeJson(
          WriteVerb.Update,
          rowOf(aliceMemo)(using memoDef),
          ctxFor(None)
        )
      ),
      List("REQUIRES_LOGIN")
    )

  test("authorizeJson fails closed with WRITE_RULE_ROW_UNDECODABLE on an undecodable row"):
    val errors = ownedMemoEntry.authorizeJson(WriteVerb.Update, undecodableRow, ctxFor(Some(alice)))
    assertEquals(codesOf(errors), List("WRITE_RULE_ROW_UNDECODABLE"))
    errors.head match
      case OperationError.Form(_, message, _) =>
        assert(
          Messages.source(message).contains("memo"),
          s"the message must name the entity, got: $message"
        )
      case other => fail(s"expected a Form error, got: $other")

  test("authorizeJson fails closed even when the rule itself is public"):
    val publicEntry: WriteRuleEntry[Any, Any, Memo] = WriteRule.public[Memo]
    assertEquals(
      codesOf(publicEntry.authorizeJson(WriteVerb.Create, undecodableRow, ctxFor(None))),
      List("WRITE_RULE_ROW_UNDECODABLE")
    )

  private val assignedEntry: WriteRuleEntry[Any, Any, Ticket] =
    WriteRule.assignedTo[Ticket](_.assigneeId)

  test("assignedTo permits the user the row points at"):
    assertEquals(
      assignedEntry.rule.forVerb(WriteVerb.Update).authorize(ticketForAlice, ctxFor(Some(alice))),
      Nil
    )

  test("assignedTo rejects a different user with NOT_ASSIGNED"):
    val errors =
      assignedEntry.rule.forVerb(WriteVerb.Update).authorize(ticketForAlice, ctxFor(Some(bob)))
    assertEquals(codesOf(errors), List("NOT_ASSIGNED"))
    errors.head match
      case OperationError.Permission(_, message, _) =>
        assert(
          Messages.source(message).contains("ticket"),
          s"the message must name the entity, got: $message"
        )
      case other => fail(s"expected a Permission error, got: $other")

  test("assignedTo rejects an anonymous actor with REQUIRES_LOGIN, not NOT_ASSIGNED"):
    assertEquals(
      codesOf(assignedEntry.rule.forVerb(WriteVerb.Update).authorize(ticketForAlice, ctxFor(None))),
      List("REQUIRES_LOGIN")
    )

  test("assignedTo installs the same rule on all three verbs"):
    val ticketRow = rowOf(ticketForAlice)(using ticketDef)
    val deniedVerbs = List(WriteVerb.Create, WriteVerb.Update, WriteVerb.Delete).map(verb =>
      verb -> codesOf(assignedEntry.authorizeJson(verb, ticketRow, ctxFor(Some(bob))))
    )
    assertEquals(
      deniedVerbs,
      List(
        WriteVerb.Create -> List("NOT_ASSIGNED"),
        WriteVerb.Update -> List("NOT_ASSIGNED"),
        WriteVerb.Delete -> List("NOT_ASSIGNED")
      )
    )

  private val frameworkOnlyEntry: WriteRuleEntry[Any, Any, Memo] = WriteRule.frameworkOnly[Memo]

  test("frameworkOnly denies the row owner on every verb"):
    val memoRow = rowOf(aliceMemo)(using memoDef)
    val verdicts = List(WriteVerb.Create, WriteVerb.Update, WriteVerb.Delete).map(verb =>
      codesOf(frameworkOnlyEntry.authorizeJson(verb, memoRow, ctxFor(Some(alice))))
    )
    assertEquals(
      verdicts,
      List(List("WRITE_FORBIDDEN"), List("WRITE_FORBIDDEN"), List("WRITE_FORBIDDEN"))
    )

  test("frameworkOnly names the entity in its rejection message"):
    frameworkOnlyEntry.rule.create.authorize(aliceMemo, ctxFor(Some(alice))).head match
      case OperationError.Permission(_, message, _) =>
        assert(
          Messages.source(message).contains("memo"),
          s"the message must name the entity, got: $message"
        )
      case other => fail(s"expected a Permission error, got: $other")

  test("allowsScopeGrants is false for a declared policy without a scopes-grant rule"):
    assertEquals(memoRules.allowsScopeGrants, false)

  test("allowsScopeGrants is true once userScopesGrantedBy is declared"):
    assertEquals(
      memoRules.userScopesGrantedBy(AccessRule.requireScope(manageMembers)).allowsScopeGrants,
      true
    )

  test("allowsScopeGrants is true for an unguarded policy"):
    assertEquals(WriteRules.unguarded[Any, Unit].allowsScopeGrants, true)

  test("entry resolves a declared entity and returns None for an undeclared one"):
    assertEquals(memoRules.entry(memoDef.name).map(_.entityName), Some(memoDef.name))
    assertEquals(memoRules.entry(ticketDef.name).map(_.entityName), None)

  private val gatedPolicy: WriteRules[Any, Unit] =
    memoRules.userScopesGrantedBy(AccessRule.requireScope(manageMembers))

  private def gateFor(actor: Option[User], skipRowChecks: Boolean = false): WriteRowGate =
    gatedPolicy.gate(actor, (), skipRowChecks)

  test("gate.check permits the owner's update"):
    assertEquals(
      gateFor(Some(alice)).check(
        WriteVerb.Update,
        memoDef,
        rowOf(aliceMemo)(using memoDef),
        TypedDb.detached(Map.empty)
      ),
      Nil
    )

  test("gate.check rejects a non-owner's delete with NOT_OWNER"):
    assertEquals(
      writerCodesOf(
        gateFor(Some(bob)).check(
          WriteVerb.Delete,
          memoDef,
          rowOf(aliceMemo)(using memoDef),
          TypedDb.detached(Map.empty)
        )
      ),
      List("NOT_OWNER")
    )

  test("gate.check rejects an entity with no declared rule (WRITE_RULE_MISSING)"):
    val errors = gateFor(Some(alice)).check(
      WriteVerb.Create,
      ticketDef,
      rowOf(ticketForAlice)(using ticketDef),
      TypedDb.detached(Map.empty)
    )
    assertEquals(writerCodesOf(errors), List("WRITE_RULE_MISSING"))
    assert(
      errors.head.message.contains("ticket"),
      s"the message must name the entity, got: ${errors.head.message}"
    )

  test("gate.check leaves system entities to the system gate instead of the row rules"):
    assertEquals(
      gateFor(Some(bob)).check(
        WriteVerb.Create,
        secretVaultDef,
        Map("token" -> Json.fromString("s3cret")),
        TypedDb.detached(Map.empty)
      ),
      Nil
    )

  test("gate.check is a no-op when the command overrides the write policy"):
    assertEquals(
      gateFor(Some(bob), skipRowChecks = true).check(
        WriteVerb.Delete,
        memoDef,
        rowOf(aliceMemo)(using memoDef),
        TypedDb.detached(Map.empty)
      ),
      Nil
    )

  test("gate.check is a no-op on an unguarded policy"):
    assertEquals(
      WriteRules
        .unguarded[Any, Unit]
        .gate(Some(bob), ())
        .check(
          WriteVerb.Delete,
          memoDef,
          rowOf(aliceMemo)(using memoDef),
          TypedDb.detached(Map.empty)
        ),
      Nil
    )

  test("directAppend.check permits an app-row write with no actor at all"):
    assertEquals(
      WriteRowGate.directAppend.check(
        WriteVerb.Delete,
        memoDef,
        rowOf(aliceMemo)(using memoDef),
        TypedDb.detached(Map.empty)
      ),
      Nil
    )

  test("missingActor.check rejects with ASYNC_ACTOR_DELETED and names the actor"):
    val errors = WriteRowGate
      .missingActor(aliceRef)
      .check(
        WriteVerb.Update,
        memoDef,
        rowOf(aliceMemo)(using memoDef),
        TypedDb.detached(Map.empty)
      )
    assertEquals(writerCodesOf(errors), List("ASYNC_ACTOR_DELETED"))
    assert(
      errors.head.message.contains(aliceRef.value),
      s"the message must name the actor, got: ${errors.head.message}"
    )

  test("inactiveActor.check rejects with ASYNC_ACTOR_INACTIVE and names the actor"):
    val errors = WriteRowGate
      .inactiveActor(aliceRef)
      .check(
        WriteVerb.Update,
        memoDef,
        rowOf(aliceMemo)(using memoDef),
        TypedDb.detached(Map.empty)
      )
    assertEquals(writerCodesOf(errors), List("ASYNC_ACTOR_INACTIVE"))
    assert(
      errors.head.message.contains(aliceRef.value),
      s"the message must name the actor, got: ${errors.head.message}"
    )

  test("bounded.check permits an entity named by the declared async scope"):
    assertEquals(
      WriteRowGate
        .bounded(AsyncWriteScope.ofEntities(memoDef.name))
        .check(
          WriteVerb.Update,
          memoDef,
          rowOf(aliceMemo)(using memoDef),
          TypedDb.detached(Map.empty)
        ),
      Nil
    )

  test("bounded.check rejects an entity outside the declared async scope"):
    val errors = WriteRowGate
      .bounded(AsyncWriteScope.ofEntities(ticketDef.name))
      .check(
        WriteVerb.Update,
        memoDef,
        rowOf(aliceMemo)(using memoDef),
        TypedDb.detached(Map.empty)
      )
    assertEquals(writerCodesOf(errors), List("ASYNC_WRITE_SCOPE_DENIED"))
    assert(
      errors.head.message.contains("memo"),
      s"the message must name the entity, got: ${errors.head.message}"
    )

  private def deniedMessage(errors: List[WriterError]): marcel.i18n.Message =
    errors.headOption.getOrElse(fail("expected a rejection")) match
      case WriterError.PermissionDenied(denied) => OperationError.message(denied)
      case other => other.userMessage

  test("every write-policy rejection renders its sentence in English and in pt-BR"):
    FrameworkCatalog.assertRenders(
      OperationError.message(
        ownedMemoEntry.rule.forVerb(WriteVerb.Update).authorize(aliceMemo, ctxFor(Some(bob))).head
      ),
      "Only the owner of this memo may change it.",
      "Só o dono deste(a) memo pode alterá-lo(a)."
    )
    FrameworkCatalog.assertRenders(
      OperationError.message(
        assignedEntry.rule
          .forVerb(WriteVerb.Update)
          .authorize(ticketForAlice, ctxFor(Some(bob)))
          .head
      ),
      "Only the user assigned to this ticket may change it.",
      "Só quem está designado para este(a) ticket pode alterá-lo(a)."
    )
    FrameworkCatalog.assertRenders(
      OperationError.message(
        frameworkOnlyEntry.rule.create.authorize(aliceMemo, ctxFor(Some(alice))).head
      ),
      "memo rows are only written by framework paths.",
      "Os registros de memo só são escritos pelo próprio framework."
    )
    FrameworkCatalog.assertRenders(
      OperationError.message(
        ownedMemoEntry.authorizeJson(WriteVerb.Update, undecodableRow, ctxFor(Some(alice))).head
      ),
      "The write rule for memo could not be evaluated: the row does not decode.",
      "Não foi possível avaliar a regra de escrita de memo: o registro não pôde ser lido."
    )

  test("every async-gate rejection renders its sentence in English and in pt-BR"):
    FrameworkCatalog.assertRenders(
      deniedMessage(
        gateFor(Some(alice)).check(
          WriteVerb.Create,
          ticketDef,
          rowOf(ticketForAlice)(using ticketDef),
          TypedDb.detached(Map.empty)
        )
      ),
      "No write rule is declared for ticket.",
      "Nenhuma regra de escrita foi declarada para ticket."
    )
    FrameworkCatalog.assertRenders(
      deniedMessage(
        WriteRowGate
          .missingActor(aliceRef)
          .check(
            WriteVerb.Update,
            memoDef,
            rowOf(aliceMemo)(using memoDef),
            TypedDb.detached(Map.empty)
          )
      ),
      s"The async principal ${aliceRef.value} no longer exists.",
      s"O responsável assíncrono ${aliceRef.value} não existe mais."
    )
    FrameworkCatalog.assertRenders(
      deniedMessage(
        WriteRowGate
          .inactiveActor(aliceRef)
          .check(
            WriteVerb.Update,
            memoDef,
            rowOf(aliceMemo)(using memoDef),
            TypedDb.detached(Map.empty)
          )
      ),
      s"The async principal ${aliceRef.value} is inactive.",
      s"O responsável assíncrono ${aliceRef.value} está inativo."
    )
    FrameworkCatalog.assertRenders(
      deniedMessage(
        WriteRowGate
          .bounded(AsyncWriteScope.ofEntities(ticketDef.name))
          .check(
            WriteVerb.Update,
            memoDef,
            rowOf(aliceMemo)(using memoDef),
            TypedDb.detached(Map.empty)
          )
      ),
      "System async authority does not permit writes to memo.",
      "A autoridade assíncrona do sistema não permite escrever em memo."
    )

  test("every scopes-grant rejection renders its sentence in English and in pt-BR"):
    FrameworkCatalog.assertRenders(
      deniedMessage(
        memoRules
          .gate(Some(aliceTheGrantor), ())
          .checkUserScopes(userRow(bob), TypedDb.detached(Map.empty))
      ),
      "Granting or revoking scopes requires a declared rule.",
      "Conceder ou revogar escopos exige uma regra declarada."
    )
    FrameworkCatalog.assertRenders(
      deniedMessage(
        WriteRowGate.directAppend.checkUserScopes(userRow(bob), TypedDb.detached(Map.empty))
      ),
      "Scopes can only be granted from a gated command or a migration.",
      "Escopos só podem ser concedidos por um comando protegido ou por uma migração."
    )
    FrameworkCatalog.assertRenders(
      deniedMessage(
        WriteRowGate
          .bounded(AsyncWriteScope.ofEntities(userDef.name))
          .checkUserScopes(userRow(bob), TypedDb.detached(Map.empty))
      ),
      "Bounded async system authority cannot grant or revoke user scopes.",
      "A autoridade assíncrona limitada do sistema não pode conceder nem revogar escopos."
    )
    FrameworkCatalog.assertRenders(
      deniedMessage(
        gateFor(Some(aliceTheGrantor))
          .checkUserScopes(Map("email" -> Json.fromInt(7)), TypedDb.detached(Map.empty))
      ),
      "The scopes-grant rule could not be evaluated: the user row does not decode.",
      "Não foi possível avaliar a regra de concessão de escopos: o registro do usuário não pôde ser lido."
    )

  test("bounded.check rejects an empty scope"):
    assertEquals(
      writerCodesOf(
        WriteRowGate
          .bounded(AsyncWriteScope.none)
          .check(
            WriteVerb.Update,
            memoDef,
            rowOf(aliceMemo)(using memoDef),
            TypedDb.detached(Map.empty)
          )
      ),
      List("ASYNC_WRITE_SCOPE_DENIED")
    )

  test("bounded.check rejects a system entity even when the scope explicitly names it"):
    assertEquals(
      writerCodesOf(
        WriteRowGate
          .bounded(AsyncWriteScope.ofEntities(secretVaultName))
          .check(
            WriteVerb.Create,
            secretVaultDef,
            Map("token" -> Json.fromString("s3cret")),
            TypedDb.detached(Map.empty)
          )
      ),
      List("ASYNC_WRITE_SCOPE_DENIED")
    )

  test("system.check permits a system-entity write"):
    assertEquals(
      WriteRowGate.system.check(
        WriteVerb.Create,
        secretVaultDef,
        Map("token" -> Json.fromString("s3cret")),
        TypedDb.detached(Map.empty)
      ),
      Nil
    )

  private def userRow(value: User): EntityInstance = rowOf(value)(using userDef)

  test("gate.checkUserScopes rejects when the policy declares no scopes-grant rule"):
    val errors = memoRules
      .gate(Some(aliceTheGrantor), ())
      .checkUserScopes(userRow(bob), TypedDb.detached(Map.empty))
    assertEquals(writerCodesOf(errors), List("SCOPES_WRITE_FORBIDDEN"))
    val detail = errors.head match
      case WriterError.PermissionDenied(denied) => OperationError.detail(denied)
      case other => fail(s"expected PermissionDenied, got: $other")
    assert(
      detail.exists(_.contains("userScopesGrantedBy")),
      s"the detail must point at the missing declaration, got: $detail"
    )

  test("gate.checkUserScopes permits a grantor satisfying the declared rule"):
    assertEquals(
      gateFor(Some(aliceTheGrantor)).checkUserScopes(userRow(bob), TypedDb.detached(Map.empty)),
      Nil
    )

  test("gate.checkUserScopes rejects a grantor lacking the required scope"):
    assertEquals(
      writerCodesOf(
        gateFor(Some(alice)).checkUserScopes(userRow(bob), TypedDb.detached(Map.empty))
      ),
      List("FORBIDDEN")
    )

  test("gate.checkUserScopes rejects an anonymous grantor with REQUIRES_LOGIN"):
    assertEquals(
      writerCodesOf(gateFor(None).checkUserScopes(userRow(bob), TypedDb.detached(Map.empty))),
      List("REQUIRES_LOGIN")
    )

  test("gate.checkUserScopes still enforces the rule when row checks are skipped"):
    assertEquals(
      writerCodesOf(
        gateFor(Some(alice), skipRowChecks = true)
          .checkUserScopes(userRow(bob), TypedDb.detached(Map.empty))
      ),
      List("FORBIDDEN"),
      "overridesWritePolicy must not become a privilege-escalation path"
    )

  test("gate.checkUserScopes permits everything on an unguarded policy"):
    assertEquals(
      WriteRules
        .unguarded[Any, Unit]
        .gate(None, ())
        .checkUserScopes(userRow(bob), TypedDb.detached(Map.empty)),
      Nil
    )

  test("gate.checkUserScopes fails closed when the target user row does not decode"):
    val errors =
      gateFor(Some(aliceTheGrantor))
        .checkUserScopes(Map("email" -> Json.fromInt(7)), TypedDb.detached(Map.empty))
    assertEquals(writerCodesOf(errors), List("WRITE_RULE_ROW_UNDECODABLE"))

  test("directAppend.checkUserScopes always rejects with SCOPES_WRITE_FORBIDDEN"):
    assertEquals(
      writerCodesOf(
        WriteRowGate.directAppend.checkUserScopes(userRow(bob), TypedDb.detached(Map.empty))
      ),
      List("SCOPES_WRITE_FORBIDDEN")
    )

  test("missingActor.checkUserScopes rejects with ASYNC_ACTOR_DELETED"):
    assertEquals(
      writerCodesOf(
        WriteRowGate
          .missingActor(aliceRef)
          .checkUserScopes(userRow(bob), TypedDb.detached(Map.empty))
      ),
      List("ASYNC_ACTOR_DELETED")
    )

  test("inactiveActor.checkUserScopes rejects with ASYNC_ACTOR_INACTIVE"):
    assertEquals(
      writerCodesOf(
        WriteRowGate
          .inactiveActor(aliceRef)
          .checkUserScopes(userRow(bob), TypedDb.detached(Map.empty))
      ),
      List("ASYNC_ACTOR_INACTIVE")
    )

  test("bounded.checkUserScopes rejects even when the async scope names the user entity"):
    assertEquals(
      writerCodesOf(
        WriteRowGate
          .bounded(AsyncWriteScope.ofEntities(userDef.name))
          .checkUserScopes(userRow(bob), TypedDb.detached(Map.empty))
      ),
      List("SCOPES_WRITE_FORBIDDEN")
    )

  test("system.checkUserScopes permits the grant (migrations seed the first admin)"):
    assertEquals(
      WriteRowGate.system.checkUserScopes(userRow(bob), TypedDb.detached(Map.empty)),
      Nil
    )

  test("gate.allowsOwnerReassignment is false for an enforcing command principal"):
    assertEquals(gateFor(Some(alice)).allowsOwnerReassignment, false)

  test("gate.allowsOwnerReassignment is true when the command overrides the write policy"):
    assertEquals(gateFor(Some(alice), skipRowChecks = true).allowsOwnerReassignment, true)

  test("gate.allowsOwnerReassignment is true on an unguarded policy"):
    assertEquals(
      WriteRules
        .unguarded[Any, Unit]
        .gate(Some(alice), ())
        .allowsOwnerReassignment,
      true
    )

  test("directAppend.allowsOwnerReassignment is true"):
    assertEquals(WriteRowGate.directAppend.allowsOwnerReassignment, true)

  test("missingActor.allowsOwnerReassignment is false"):
    assertEquals(WriteRowGate.missingActor(aliceRef).allowsOwnerReassignment, false)

  test("inactiveActor.allowsOwnerReassignment is false"):
    assertEquals(WriteRowGate.inactiveActor(aliceRef).allowsOwnerReassignment, false)

  test("bounded.allowsOwnerReassignment is false even for a scope naming the entity"):
    assertEquals(
      WriteRowGate.bounded(AsyncWriteScope.ofEntities(memoDef.name)).allowsOwnerReassignment,
      false
    )

  test("system.allowsOwnerReassignment is true"):
    assertEquals(WriteRowGate.system.allowsOwnerReassignment, true)

  test("gate.enforcesRowPolicies is true for an enforcing command principal"):
    assertEquals(gateFor(Some(alice)).enforcesRowPolicies, true)

  test("gate.enforcesRowPolicies is false when the command overrides the write policy"):
    assertEquals(gateFor(Some(alice), skipRowChecks = true).enforcesRowPolicies, false)

  test("gate.enforcesRowPolicies is false on an unguarded policy"):
    assertEquals(
      WriteRules.unguarded[Any, Unit].gate(Some(alice), ()).enforcesRowPolicies,
      false
    )

  test("directAppend.enforcesRowPolicies is false"):
    assertEquals(WriteRowGate.directAppend.enforcesRowPolicies, false)

  test("missingActor.enforcesRowPolicies is true"):
    assertEquals(WriteRowGate.missingActor(aliceRef).enforcesRowPolicies, true)

  test("inactiveActor.enforcesRowPolicies is true"):
    assertEquals(WriteRowGate.inactiveActor(aliceRef).enforcesRowPolicies, true)

  test("bounded.enforcesRowPolicies is true"):
    assertEquals(WriteRowGate.bounded(AsyncWriteScope.none).enforcesRowPolicies, true)

  test("system.enforcesRowPolicies is false"):
    assertEquals(WriteRowGate.system.enforcesRowPolicies, false)

  test("gate.check evaluates the rule against the state passed for this event position"):
    val stateAwareRules = WriteRules.unsafe[Any, Unit](
      WriteRule.of[Any, Unit, Memo](
        AccessRule.when[Any, Unit, Memo](
          (_, ctx) => ctx.db.rawDb.get(EntityName("ticket")).exists(_.contains(Ref("ticket-1"))),
          OperationError.Permission(
            "NO_TICKET",
            TestMessages.text("the memo needs its ticket in the batch state")
          )
        )
      )
    )
    val gate = stateAwareRules.gate(Some(alice), ())
    val memoRow = rowOf(aliceMemo)(using memoDef)
    val withTicket: RawDb =
      Map(EntityName("ticket") -> Map(Ref("ticket-1") -> rowOf(ticketForAlice)(using ticketDef)))
    assertEquals(
      writerCodesOf(gate.check(WriteVerb.Update, memoDef, memoRow, TypedDb.detached(Map.empty))),
      List("NO_TICKET")
    )
    assertEquals(gate.check(WriteVerb.Update, memoDef, memoRow, TypedDb.detached(withTicket)), Nil)

  test("unsafe builds an enforcing policy while unguarded turns row checks off"):
    assertEquals(memoRules.unguarded, false)
    assertEquals(WriteRules.unguarded[Any, Unit].unguarded, true)
    assertEquals(WriteRules.unguarded[Any, Unit].entries, Nil)

  test("a scopes-grant rule declared twice keeps the last declaration"):
    val policy = memoRules
      .userScopesGrantedBy(AccessRule.deny("FIRST_RULE", app.Copy.firstReason))
      .userScopesGrantedBy(AccessRule.deny("SECOND_RULE", app.Copy.secondReason))
    assertEquals(
      writerCodesOf(
        policy.gate(Some(alice), ()).checkUserScopes(userRow(bob), TypedDb.detached(Map.empty))
      ),
      List("SECOND_RULE")
    )

  test("the owner spoof case: a candidate create row carrying a foreign owner is rejected"):
    val spoofed = aliceMemo.copy(ownerId = bobRef)
    assertEquals(
      writerCodesOf(
        gateFor(Some(alice)).check(
          WriteVerb.Create,
          memoDef,
          rowOf(spoofed)(using memoDef),
          TypedDb.detached(Map.empty)
        )
      ),
      List("NOT_OWNER")
    )

  test("notAdmittedActor rejects every write with ASYNC_ACTOR_NOT_ADMITTED naming the actor"):
    val gate = WriteRowGate.notAdmittedActor(aliceRef)
    val rowErrors =
      gate.check(
        WriteVerb.Update,
        memoDef,
        rowOf(aliceMemo)(using memoDef),
        TypedDb.detached(Map.empty)
      )
    assertEquals(writerCodesOf(rowErrors), List("ASYNC_ACTOR_NOT_ADMITTED"))
    assert(rowErrors.head.message.contains(aliceRef.value), rowErrors.head.message)
    assertEquals(
      writerCodesOf(gate.checkUserScopes(userRow(bob), TypedDb.detached(Map.empty))),
      List("ASYNC_ACTOR_NOT_ADMITTED")
    )
    assertEquals(gate.allowsOwnerReassignment, false)
    assertEquals(gate.enforcesRowPolicies, true)
