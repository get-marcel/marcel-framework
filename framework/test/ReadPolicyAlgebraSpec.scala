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

/** Direct unit coverage of the read-visibility algebra: `ReadRuleEntry.allowsJson` /
  * `affectedByDependencies`, `VisibleState.toRawDb`, `ReadPolicy.buildAuthContextFor`, the
  * `Invalidation` constructors, the `ReadRule.invalidatedBy*` edge builders, and
  * `ReadDependency.affectedSourceRefs`.
  *
  * `ReadPolicySpec` / `CatchUpPatchSpec` cover the same machinery through whole patch flows; here
  * each function is pinned on its own, with the hidden/denied cases and the structural edges (empty
  * touched set, absent optional ref, ref pointing at a row that no longer exists, undecodable row).
  */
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

  test("toRawDb of the empty visible state is the empty db"):
    assertEquals(VisibleState.empty.toRawDb, Map.empty: RawDb)

  test("toRawDb groups rows by entity, keyed by ref"):
    val firstCard = rowOf(card("c1", boardOne))(using cardDef)
    val secondCard = rowOf(card("c2", boardTwo))(using cardDef)
    val boardRow = rowOf(Board(boardOne, Instant.EPOCH, Instant.EPOCH, "Board One"))(using boardDef)
    val state = VisibleState(
      Map(
        RowKey(cardName, Ref("c1")) -> firstCard,
        RowKey(cardName, Ref("c2")) -> secondCard,
        RowKey(boardName, boardOne.toRef) -> boardRow
      )
    )
    assertEquals(
      state.toRawDb,
      Map(
        cardName -> Map(Ref("c1") -> firstCard, Ref("c2") -> secondCard),
        boardName -> Map(boardOne.toRef -> boardRow)
      ): RawDb
    )

  test("toRawDb keeps a single row under its own entity, not merged with its neighbours"):
    val boardRow = rowOf(Board(boardOne, Instant.EPOCH, Instant.EPOCH, "Board One"))(using boardDef)
    assertEquals(
      VisibleState(Map(RowKey(boardName, boardOne.toRef) -> boardRow)).toRawDb,
      Map(boardName -> Map(boardOne.toRef -> boardRow)): RawDb
    )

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

  private val boardDependency: ReadDependency[Card] =
    ReadDependency[Card](boardName, value => List(value.boardId.toRef))

  test("affectedSourceRefs returns the refs of rows pointing at a touched target"):
    assertEquals(
      boardDependency.affectedSourceRefs(
        Set(boardOne.toRef),
        cardsOnBoardOne,
        cardsOnBoardOne,
        cardDef.decoder
      ),
      Set(Ref("c1"), Ref("c3"))
    )

  test("affectedSourceRefs short-circuits on an empty target set"):
    assertEquals(
      boardDependency
        .affectedSourceRefs(Set.empty, cardsOnBoardOne, cardsOnBoardOne, cardDef.decoder),
      Set.empty[Ref]
    )

  test("affectedSourceRefs still matches a source row that was deleted in this commit"):
    assertEquals(
      boardDependency.affectedSourceRefs(
        Set(boardOne.toRef),
        cardsOnBoardOne,
        Map.empty,
        cardDef.decoder
      ),
      Set(Ref("c1"), Ref("c3"))
    )

  test("affectedSourceRefs judges a moved row by its after state, not its before state"):
    // c1 pointed at board-1 before and points at board-2 after. The row itself was touched, so
    // it is already a direct candidate — the dependency walk deliberately reads the newer row.
    val movedCard = cardRows(card("c1", boardTwo))
    assertEquals(
      boardDependency.affectedSourceRefs(
        Set(boardOne.toRef),
        cardRows(card("c1", boardOne)),
        movedCard,
        cardDef.decoder
      ),
      Set.empty[Ref]
    )
    assertEquals(
      boardDependency.affectedSourceRefs(
        Set(boardTwo.toRef),
        cardRows(card("c1", boardOne)),
        movedCard,
        cardDef.decoder
      ),
      Set(Ref("c1"))
    )

  test("affectedSourceRefs returns nothing when no source row points at the touched target"):
    assertEquals(
      boardDependency.affectedSourceRefs(
        Set(Ref("board-unrelated")),
        cardsOnBoardOne,
        cardsOnBoardOne,
        cardDef.decoder
      ),
      Set.empty[Ref]
    )

  test("ReadDependency exposes the entity its edge points at"):
    assertEquals(boardDependency.target, boardName)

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
