package marcel.test

import java.time.Instant

import io.circe.Json
import marcel.codec.*
import marcel.core.*
import marcel.entity.*
import marcel.policy.*
import marcel.read.*
import marcel.values.*
import marcel.test.AppAccessFixtures.withActiveMember
import munit.FunSuite

class ReadPolicyAlgebraSpec extends FunSuite:

  case class Board(
      id: RefTo[Board],
      createdAt: Instant,
      updatedAt: Instant,
      name: String
  ) extends Entity[Board] derives MarcelCodec, MarcelEntity

  case class Card(
      id: RefTo[Card],
      createdAt: Instant,
      updatedAt: Instant,
      boardId: RefTo[Board],
      mirroredBoardId: Option[RefTo[Board]],
      title: String
  ) extends Entity[Card] derives MarcelCodec, MarcelEntity:
    def board(using db: TypedDb[Any]): Option[Board] = boardId.resolve
    def mirroredBoard(using db: TypedDb[Any]): Option[Board] = mirroredBoardId.resolve

  private val boardDef: EntityDef[Board] = MarcelEntity.of[Board]
  private val cardDef: EntityDef[Card] = MarcelEntity.of[Card]
  private val boardName = boardDef.name
  private val cardName = cardDef.name

  private val boardOne = RefTo[Board]("board-1")
  private val boardTwo = RefTo[Board]("board-2")
  private val aliceRef = RefTo[User]("019e2188-aaaa-7000-8000-00000000a11c")
  private val ghostRef = RefTo[User]("019e2188-9999-7000-8000-0000000090st")

  private def card(
      id: String,
      boardId: RefTo[Board],
      mirroredBoardId: Option[RefTo[Board]] = None
  ): Card =
    Card(RefTo[Card](id), Instant.EPOCH, Instant.EPOCH, boardId, mirroredBoardId, s"card $id")

  private def rowOf[A](value: A)(using ed: EntityDef[A]): EntityInstance =
    encodeAsMap(value)(using ed.encoder)

  private def cardRows(cards: Card*): Map[Ref, EntityInstance] =
    cards.map(value => value.id.toRef -> rowOf(value)(using cardDef)).toMap

  private def alice: User =
    User(
      id = aliceRef,
      createdAt = Instant.EPOCH,
      updatedAt = Instant.EPOCH,
      email = Email.unsafe("alice@example.com"),
      isActive = true,
      scopes = PermissionScopes.empty
    )

  private val dbWithAlice: RawDb =
    withActiveMember(
      Map(
        EntityName("user") -> Map(aliceRef.toRef -> rowOf(alice)(using User.marcelEntity.entityDef))
      ),
      alice.email
    )

  private def ctxFor(actor: Option[User], state: RawDb = Map.empty): AccessCtx[Any, Unit] =
    AccessCtx(actor, TypedDb.detached[Any](state), ())

  private val publicCards: ReadRuleEntry[Any, Unit, Card] =
    ReadRuleEntry(cardDef, ReadRule.public)

  private val hiddenCards: ReadRuleEntry[Any, Unit, Card] =
    ReadRuleEntry(cardDef, ReadRule.hidden)

  private val boardOneCards: ReadRuleEntry[Any, Unit, Card] =
    ReadRuleEntry(
      cardDef,
      ReadRule.fromPredicate(
        ReadPredicate.where[Any, Unit, Card](_.boardId == boardOne)
      )
    )

  test("allowsJson admits a row its rule accepts"):
    assertEquals(
      boardOneCards.allowsJson(rowOf(card("c1", boardOne))(using cardDef), ctxFor(None)),
      true
    )

  test("allowsJson hides a row its rule rejects"):
    assertEquals(
      boardOneCards.allowsJson(rowOf(card("c2", boardTwo))(using cardDef), ctxFor(None)),
      false
    )

  test("allowsJson fails closed on a row that does not decode, even under a public rule"):
    val undecodable: EntityInstance = Map("title" -> Json.fromString("no id, no board"))
    assertEquals(publicCards.allowsJson(undecodable, ctxFor(None)), false)

  test("ReadRule.hidden refuses every row for every viewer"):
    assertEquals(
      hiddenCards.allowsJson(rowOf(card("c1", boardOne))(using cardDef), ctxFor(Some(alice))),
      false
    )

  test("ReadRule.authenticated admits a logged-in viewer and refuses an anonymous one"):
    val authenticatedCards: ReadRuleEntry[Any, Unit, Card] =
      ReadRuleEntry(cardDef, ReadRule.authenticated)
    val row = rowOf(card("c1", boardOne))(using cardDef)
    assertEquals(authenticatedCards.allowsJson(row, ctxFor(Some(alice))), true)
    assertEquals(authenticatedCards.allowsJson(row, ctxFor(None)), false)

  test("allowsJson reports the entity name of the def it was built with"):
    assertEquals(publicCards.entityName, cardName)

  private object ActorEmailPolicy extends ReadPolicy[Any]:
    type AuthContext = Option[String]
    def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): AuthContext =
      actor.map(_.email.value)
    def rules: ReadRules[Any, AuthContext] = ReadRules.unsafePartial[Any, AuthContext]()

  private object BoardCountPolicy extends ReadPolicy[Any]:
    type AuthContext = Int
    def buildAuthContext(actor: Option[User])(using db: TypedDb[Any]): AuthContext =
      db.rawDb.getOrElse(boardName, Map.empty).size
    def rules: ReadRules[Any, AuthContext] = ReadRules.unsafePartial[Any, AuthContext]()

  test("buildAuthContextFor hydrates the actor ref into its User row"):
    assertEquals(
      ActorEmailPolicy.buildAuthContextFor(Some(aliceRef), TypedDb.detached(dbWithAlice)),
      Some("alice@example.com")
    )

  test("buildAuthContextForAdmitted builds the facts of the User it is given, without lookup"):
    assertEquals(
      ActorEmailPolicy.buildAuthContextForAdmitted(Some(alice), TypedDb.detached(Map.empty)),
      Some("alice@example.com")
    )
    assertEquals(
      ActorEmailPolicy.buildAuthContextForAdmitted(None, TypedDb.detached(dbWithAlice)),
      None
    )

  test("buildAuthContextFor yields anonymous facts for an actor whose User row is gone"):
    assertEquals(
      ActorEmailPolicy.buildAuthContextFor(Some(ghostRef), TypedDb.detached(dbWithAlice)),
      None
    )

  test("buildAuthContextFor yields anonymous facts when there is no actor"):
    assertEquals(ActorEmailPolicy.buildAuthContextFor(None, TypedDb.detached(dbWithAlice)), None)

  test("buildAuthContextFor exposes the raw db to the policy as a TypedDb"):
    val state: RawDb = Map(
      boardName -> Map(
        boardOne.toRef -> rowOf(Board(boardOne, Instant.EPOCH, Instant.EPOCH, "One"))(using
          boardDef
        ),
        boardTwo.toRef -> rowOf(Board(boardTwo, Instant.EPOCH, Instant.EPOCH, "Two"))(using
          boardDef
        )
      )
    )
    assertEquals(BoardCountPolicy.buildAuthContextFor(None, TypedDb.detached(state)), 2)

  test("Invalidation.selfRowOnly declares no dependency paths"):
    assertEquals(Invalidation.selfRowOnly[Card].paths, Nil)

  test("Invalidation.byRef declares one path targeting the referenced entity"):
    assertEquals(
      Invalidation.byRef[Card, Board](_.boardId).paths.map(_.target),
      List(boardName)
    )

  test("Invalidation.byOptionalRef declares one path targeting the referenced entity"):
    assertEquals(
      Invalidation.byOptionalRef[Card, Board](_.mirroredBoardId).paths.map(_.target),
      List(boardName)
    )

  test("Invalidation.byRefs declares one path targeting the referenced entity"):
    assertEquals(
      Invalidation.byRefs[Card, Board](value => List(value.boardId.toRef)).paths.map(_.target),
      List(boardName)
    )

  test("Invalidation.and concatenates the paths of both declarations"):
    val combined =
      Invalidation.byRef[Card, Board](_.boardId).and(Invalidation.selfRowOnly[Card])
    assertEquals(combined.paths.map(_.target), List(boardName))
    assertEquals(
      Invalidation
        .byRef[Card, Board](_.boardId)
        .and(Invalidation.byOptionalRef[Card, Board](_.mirroredBoardId))
        .paths
        .map(_.target),
      List(boardName, boardName)
    )

  private def entryInvalidatedByBoard: ReadRuleEntry[Any, Unit, Card] =
    ReadRuleEntry(cardDef, ReadRule.public[Any, Unit, Card].invalidatedBy[Board](_.boardId))

  private def entryInvalidatedByMirror: ReadRuleEntry[Any, Unit, Card] =
    ReadRuleEntry(
      cardDef,
      ReadRule.public[Any, Unit, Card].invalidatedByOptional[Board](_.mirroredBoardId)
    )

  private def entryInvalidatedByBothRefs: ReadRuleEntry[Any, Unit, Card] =
    ReadRuleEntry(
      cardDef,
      ReadRule
        .public[Any, Unit, Card]
        .invalidatedByRefs[Board](value =>
          value.boardId.toRef :: value.mirroredBoardId.toList.map(_.toRef)
        )
    )

  test("invalidatedBy appends one dependency path on the referenced entity"):
    assertEquals(
      entryInvalidatedByBoard.rule.dependencies.map(_.target),
      List(boardName)
    )

  test("invalidatedByRefs keeps the paths already declared on the rule"):
    val chained = ReadRule
      .public[Any, Unit, Card]
      .invalidatedBy[Board](_.boardId)
      .invalidatedByOptional[Board](_.mirroredBoardId)
    assertEquals(chained.dependencies.map(_.target), List(boardName, boardName))

  test("invalidatedByRefs preserves the rule's own access verdict"):
    val hiddenWithEdge = ReadRule.hidden[Any, Unit, Card].invalidatedBy[Board](_.boardId)
    assertEquals(
      ReadRuleEntry(cardDef, hiddenWithEdge)
        .allowsJson(rowOf(card("c1", boardOne))(using cardDef), ctxFor(Some(alice))),
      false
    )

  test("the access of a rule keeps its errors and reachability through every combinator"):
    val signedIn = ReadRule
      .public[Any, Unit, Card]
      .and(ReadRule.authenticated)
      .invalidatedBy[Board](_.boardId)
      .access
    val anonymousErrors = signedIn.authorize(card("c1", boardOne), ctxFor(None))
    assertEquals(anonymousErrors.map(_.code), List(FrameworkErrors.RequiresLogin))
    assertEquals(signedIn.authorize(card("c1", boardOne), ctxFor(Some(alice))), Nil)
    assertEquals(signedIn.requiresAuth, true)

  test("the access of a rule reads its targets anew on each check"):
    val onOpenBoard = ReadRule
      .fromPredicate(
        ReadPredicate.viaRef[Any, Unit, Card, Board](_.boardId)(
          ReadPredicate.where(_.name == "open")
        )
      )
      .access
    def isAllowedOnBoard(name: String): Boolean =
      val board = Board(boardOne, Instant.EPOCH, Instant.EPOCH, name)
      val state: RawDb = Map(boardName -> Map(boardOne.toRef -> rowOf(board)(using boardDef)))
      onOpenBoard.allows(card("c1", boardOne), ctxFor(None, state))
    assertEquals(List("open", "closed", "open").map(isAllowedOnBoard), List(true, false, true))

  test("ReadRules.visible answers for one row by the rule of its entity"):
    val rules = ReadRules.unsafePartial[Any, Unit](boardOneCards)
    val definitions = Map[EntityName, EntityDef[?]](boardName -> boardDef, cardName -> cardDef)
    def isVisible(entity: EntityName, boardId: RefTo[Board]): Boolean =
      rules.visible(entity, rowOf(card("c1", boardId))(using cardDef), ctxFor(None), definitions)
    assertEquals(isVisible(cardName, boardOne), true)
    assertEquals(isVisible(cardName, boardTwo), false)
    assertEquals(isVisible(boardName, boardOne), false)

  private val cardsOnBoardOne: Map[Ref, EntityInstance] =
    cardRows(card("c1", boardOne), card("c2", boardTwo), card("c3", boardOne, Some(boardTwo)))

  private val stateWithCards: RawDb = Map(cardName -> cardsOnBoardOne)

  test("affectedByDependencies returns the source rows pointing at a touched target"):
    assertEquals(
      entryInvalidatedByBoard.affectedByDependencies(
        Map(boardName -> Set(boardOne.toRef)),
        stateWithCards,
        stateWithCards
      ),
      Set(RowKey(cardName, Ref("c1")), RowKey(cardName, Ref("c3")))
    )

  test("affectedByDependencies returns nothing when no target ref was touched"):
    assertEquals(
      entryInvalidatedByBoard.affectedByDependencies(Map.empty, stateWithCards, stateWithCards),
      Set.empty[RowKey]
    )

  test("affectedByDependencies ignores touches on an entity the rule does not depend on"):
    assertEquals(
      entryInvalidatedByBoard.affectedByDependencies(
        Map(cardName -> Set(Ref("c1"))),
        stateWithCards,
        stateWithCards
      ),
      Set.empty[RowKey]
    )

  test("affectedByDependencies over an optional ref skips rows whose ref is absent"):
    assertEquals(
      entryInvalidatedByMirror.affectedByDependencies(
        Map(boardName -> Set(boardTwo.toRef)),
        stateWithCards,
        stateWithCards
      ),
      Set(RowKey(cardName, Ref("c3")))
    )

  test("affectedByDependencies unions every declared ref of a multi-ref path"):
    assertEquals(
      entryInvalidatedByBothRefs.affectedByDependencies(
        Map(boardName -> Set(boardTwo.toRef)),
        stateWithCards,
        stateWithCards
      ),
      Set(RowKey(cardName, Ref("c2")), RowKey(cardName, Ref("c3")))
    )

  test("affectedByDependencies still invalidates a row whose target no longer exists"):
    // The board row was deleted in this commit: the card's ref now dangles, and the card must
    // still be re-evaluated — otherwise a client keeps a row whose visibility just changed.
    assertEquals(
      entryInvalidatedByBoard.affectedByDependencies(
        Map(boardName -> Set(boardOne.toRef)),
        stateWithCards,
        Map(cardName -> cardRows(card("c1", boardOne)))
      ),
      Set(RowKey(cardName, Ref("c1")), RowKey(cardName, Ref("c3")))
    )

  test("affectedByDependencies skips source rows that fail to decode"):
    val withBrokenRow: RawDb = Map(
      cardName -> (cardsOnBoardOne + (Ref("broken") -> Map("title" -> Json.fromString("junk"))))
    )
    assertEquals(
      entryInvalidatedByBoard.affectedByDependencies(
        Map(boardName -> Set(boardOne.toRef)),
        withBrokenRow,
        withBrokenRow
      ),
      Set(RowKey(cardName, Ref("c1")), RowKey(cardName, Ref("c3")))
    )

  test("a rule without dependency paths is never invalidated by another entity's touches"):
    assertEquals(
      publicCards.affectedByDependencies(
        Map(boardName -> Set(boardOne.toRef)),
        stateWithCards,
        stateWithCards
      ),
      Set.empty[RowKey]
    )

  private val boardDependency: DependencyHop[Card] =
    DependencyHop(cardDef, None, value => List(value.boardId.toRef), boardName)

  private def affectedByBoard(
      boards: Set[Ref],
      before: Map[Ref, EntityInstance],
      after: Map[Ref, EntityInstance]
  ): Set[Ref] =
    boardDependency.affectedSourceRefs(
      boards,
      Map(cardDef.name -> before),
      Map(cardDef.name -> after)
    )

  test("affectedSourceRefs returns the refs of rows pointing at a touched target"):
    assertEquals(
      affectedByBoard(Set(boardOne.toRef), cardsOnBoardOne, cardsOnBoardOne),
      Set(Ref("c1"), Ref("c3"))
    )

  test("affectedSourceRefs short-circuits on an empty target set"):
    assertEquals(
      affectedByBoard(Set.empty, cardsOnBoardOne, cardsOnBoardOne),
      Set.empty[Ref]
    )

  test("affectedSourceRefs still matches a source row that was deleted in this commit"):
    assertEquals(
      affectedByBoard(Set(boardOne.toRef), cardsOnBoardOne, Map.empty),
      Set(Ref("c1"), Ref("c3"))
    )

  test("affectedSourceRefs judges a moved row by its after state, not its before state"):
    // c1 pointed at board-1 before and points at board-2 after. The row itself was touched, so
    // it is already a direct candidate — the dependency walk deliberately reads the newer row.
    val movedCard = cardRows(card("c1", boardTwo))
    assertEquals(
      affectedByBoard(Set(boardOne.toRef), cardRows(card("c1", boardOne)), movedCard),
      Set.empty[Ref]
    )
    assertEquals(
      affectedByBoard(Set(boardTwo.toRef), cardRows(card("c1", boardOne)), movedCard),
      Set(Ref("c1"))
    )

  test("affectedSourceRefs returns nothing when no source row points at the touched target"):
    assertEquals(
      affectedByBoard(Set(Ref("board-unrelated")), cardsOnBoardOne, cardsOnBoardOne),
      Set.empty[Ref]
    )

  test("DbPatch.empty is empty and stays empty once clientReqIds are attached"):
    assertEquals(DbPatch.empty(EventId("c1")).isEmpty, true)
    assertEquals(DbPatch.empty(EventId("c1"), List(ClientReqId("rid"))).isEmpty, false)

  test("DbPatch.applyTo deletes before it upserts and drops emptied entities"):
    val cardRow = rowOf(card("c1", boardOne))(using cardDef)
    val renamed = rowOf(card("c1", boardTwo))(using cardDef)
    val base: RawDb = Map(cardName -> Map(Ref("c1") -> cardRow, Ref("c2") -> cardRow))
    val patch = DbPatch(
      baseCursor = EventId("base"),
      cursor = EventId("cursor"),
      upserts = Map(cardName -> Map(Ref("c1") -> renamed)),
      deletes = Map(cardName -> Set(Ref("c1"), Ref("c2")))
    )
    assertEquals(DbPatch.applyTo(base, patch), Map(cardName -> Map(Ref("c1") -> renamed)): RawDb)

  test("DbPatch.applyTo drops an entity whose rows were all deleted"):
    val cardRow = rowOf(card("c1", boardOne))(using cardDef)
    val base: RawDb = Map(cardName -> Map(Ref("c1") -> cardRow))
    val patch = DbPatch(
      baseCursor = EventId("base"),
      cursor = EventId("cursor"),
      upserts = Map.empty,
      deletes = Map(cardName -> Set(Ref("c1")))
    )
    assertEquals(DbPatch.applyTo(base, patch), Map.empty: RawDb)
