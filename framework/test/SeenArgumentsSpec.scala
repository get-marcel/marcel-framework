package marcel.test

import java.nio.file.{Files as JFiles, Path}
import java.time.Instant
import java.util.concurrent.atomic.AtomicInteger

import cats.effect.{IO, Resource}
import cats.syntax.all.*
import io.circe.{Encoder, Json}
import io.circe.syntax.*
import marcel.boot.*
import marcel.codec.*
import marcel.core.*
import marcel.effects.{
  Clock,
  CommandPortRegistry,
  InMemoryFileStorage,
  PresenceRegistry,
  PresenceStaging
}
import marcel.entity.*
import marcel.forms.{FileContent, MarcelValidator, ValidationCode, ValidationError}
import marcel.handlers.*
import marcel.i18n.{Message, TestMessages}
import marcel.policy.*
import marcel.read.*
import marcel.rules.*
import marcel.runtime.*
import marcel.runtime.store.EventStore
import marcel.server.*
import marcel.transport.{SeenArgument, SeenForm}
import munit.CatsEffectSuite

class SeenArgumentsSpec extends CatsEffectSuite:
  import SeenArgumentsSpec.*

  private type App = Runtime[IO, Unit, Unit, Unit]

  private def runtime(
      policy: ReadPolicy.Aux[Schema, Unit] = EveryoneReads,
      invariants: InvariantSet = InvariantSet.empty
  ): Resource[IO, App] =
    Resource.eval(freshPath).flatMap(runtimeAt(_, policy, invariants))

  private def freshPath: IO[Path] =
    IO(JFiles.createTempDirectory("seen-arguments-").resolve("app.db"))

  private def runtimeAt(
      path: Path,
      policy: ReadPolicy.Aux[Schema, Unit] = EveryoneReads,
      invariants: InvariantSet = InvariantSet.empty,
      store: Option[EventStore] = None
  ): Resource[IO, App] =
    Runtime.create(
      RuntimeOptions[Unit, Unit, Unit](
        appPublicUrl = AppPublicUrl.forScenarios,
        commandPorts = CommandPortRegistry(()),
        readPolicy = policy,
        authContextEncoder = Encoder.encodeUnit,
        dbPath = path,
        entities = List(
          MarcelEntity.of[Budget],
          MarcelEntity.of[Memo],
          MarcelEntity.of[Receipt],
          MarcelEntity.of[Pointer]
        ),
        ports = (),
        invariants = invariants,
        fileStorage = Some(new InMemoryFileStorage),
        handlers = List(
          ReplaceReceipt,
          pureHandler(SetBudget),
          pureHandler(SetCarefully),
          pureHandler(SetEveryMode),
          pureHandler(SetLabels),
          pureHandler(SetTwo),
          pureHandler(SetQuietly),
          pureHandler(SetPicky),
          pureHandler(SetWatched),
          pureHandler(SetModeOfOne),
          pureHandler(SetKnownMode),
          SetProvenHandler,
          pureHandler(Recategorize),
          pureHandler(EditBudget),
          pureHandler(EditUnchecked),
          pureHandler(PlacePointer),
          pureHandler(MovePointer),
          pureHandler(RemoveBudget)
        ),
        eventStoreOverride = store
      )
    )

  private def now(rt: App): IO[Opened] =
    rt.currentDb.map(db => Opened(db.basis.cursorOrStart))

  private def save(
      rt: App,
      seen: Opened,
      limit: Int,
      mode: String = "warn",
      spec: CommandSpec[?, ?, BudgetArgs, ?] = SetBudget,
      id: ClientReqId = ClientReqId.fresh(),
      category: String = "food",
      typed: Set[String] = Set.empty
  ): IO[List[OperationError]] =
    val args = BudgetArgs(category, limit, mode)
    send(rt, spec, args, seen.copy(typed = typed).showing("category", "limit", "mode"), id)

  private def send[A: Encoder](
      rt: App,
      spec: CommandSpec[?, ?, A, ?],
      args: A,
      seen: SeenForm = SeenForm.none,
      id: ClientReqId = ClientReqId.fresh()
  ): IO[List[OperationError]] = sendJson(rt, spec.name, args.asJson, seen, id)

  private def sendJson(
      rt: App,
      name: CommandName,
      args: Json,
      seen: SeenForm,
      id: ClientReqId = ClientReqId.fresh()
  ): IO[List[OperationError]] =
    rt.invokeByNameCommit(name, args, clientReqId = id, seen = seen).attempt.map {
      case Right(_) => Nil
      case Left(rejected: CommandRejectedError) => rejected.errors
      case Left(error) => throw error
    }

  private def rows(rt: App): IO[List[(Int, String, Int)]] =
    rt.currentDb.map(_.view[Budget].all.map(row => (row.limit, row.mode, row.saves)))

  private def budgetRef(rt: App): IO[RefTo[Budget]] = rt.currentDb.map(_.view[Budget].all.head.id)

  private def factsOf(errors: List[OperationError]): ConflictFacts =
    errors.collectFirst { case error: OperationError.Conflict => error.facts }.flatten.get

  test("a limit someone else changed refuses the save, and the next one confirms over it"):
    runtime().use { rt =>
      for
        _ <- save(rt, Opened.atLogStart, 500)
        opened <- now(rt)
        _ <- save(rt, opened, 800)
        refused <- save(rt, opened, 600)
        kept <- rows(rt)
        confirmed <- save(rt, Opened(factsOf(refused).compared.at), 600)
        stored <- rows(rt)
      yield
        assertEquals(
          refused,
          List(
            OperationError.Conflict(
              Some("limit"),
              "EDIT_CONFLICT",
              limitChanged(800),
              facts = Some(factsOf(refused))
            )
          )
        )
        assertEquals(
          factsOf(refused).changes,
          List(ConflictFacts.Change("limit", Some(500.asJson), 800.asJson))
        )
        assertEquals(kept, List((800, "warn", 2)))
        assertEquals(confirmed, Nil)
        assertEquals(stored, List((600, "warn", 3)))
    }

  test("a field the person left alone keeps the newer value, and a counter is no conflict"):
    runtime().use { rt =>
      for
        _ <- save(rt, Opened.atLogStart, 500)
        opened <- now(rt)
        _ <- save(rt, opened, 500, "block")
        saved <- save(rt, opened, 600)
        stored <- rows(rt)
      yield
        assertEquals(saved, Nil)
        assertEquals(stored, List((600, "block", 3)))
    }

  test("a refusal stores nothing and says which fields the person left alone"):
    runtime().use { rt =>
      for
        _ <- save(rt, Opened.atLogStart, 500)
        opened <- now(rt)
        _ <- save(rt, opened, 800, "block")
        refused <- save(rt, opened, 600)
        stored <- rows(rt)
      yield
        assertEquals(factsOf(refused).changes.map(_.field), List("limit"))
        assertEquals(
          factsOf(refused).compared.newer,
          Map("mode" -> "block".asJson)
        )
        assertEquals(stored, List((800, "block", 2)))
    }

  test("a row created meanwhile refuses the save"):
    runtime().use { rt =>
      for
        opened <- now(rt)
        _ <- save(rt, opened, 800)
        refused <- save(rt, opened, 600)
      yield
        assertEquals(factsOf(refused).kind, Conflict.Kind.Created)
        assertEquals(
          factsOf(refused).changes,
          List(ConflictFacts.Change("limit", None, 800.asJson))
        )
    }

  test("a row deleted meanwhile refuses the save, and the next one creates it again"):
    runtime().use { rt =>
      for
        _ <- save(rt, Opened.atLogStart, 500)
        opened <- now(rt)
        ref <- budgetRef(rt)
        _ <- send(rt, RemoveBudget, RemoveArgs(ref))
        refused <- save(rt, opened, 600)
        gone <- rows(rt)
        created <- save(rt, Opened(factsOf(refused).compared.at), 600)
        stored <- rows(rt)
      yield
        assertEquals(factsOf(refused).kind, Conflict.Kind.Removed)
        assertEquals(
          refused.map { case error: OperationError.Conflict => error.field; case _ => None },
          List(None)
        )
        assertEquals(gone, Nil)
        assertEquals(created, Nil)
        assertEquals(stored, List((600, "warn", 1)))
    }

  test("a row this tab created and someone else deleted refuses the save that recreates it"):
    val own = ClientReqId.fresh()
    runtime().use { rt =>
      for
        opened <- now(rt)
        _ <- save(rt, opened, 500, id = own)
        ref <- budgetRef(rt)
        _ <- send(rt, RemoveBudget, RemoveArgs(ref))
        refused <- save(rt, opened.copy(own = List(own)), 600)
        gone <- rows(rt)
      yield
        assertEquals(factsOf(refused).kind, Conflict.Kind.Removed)
        assertEquals(gone, Nil)
    }

  test("a deleted row counts under the key this tab gave it last"):
    val rename = ClientReqId.fresh()
    runtime().use { rt =>
      for
        _ <- save(rt, Opened.atLogStart, 500)
        opened <- now(rt).map(_.copy(own = List(rename)))
        ref <- budgetRef(rt)
        _ <- send(rt, Recategorize, RecategorizeArgs(ref, "meals"), id = rename)
        _ <- send(rt, RemoveBudget, RemoveArgs(ref))
        refused <- save(rt, opened, 600, category = "meals")
        another <- save(rt, opened, 600, category = "food")
      yield
        assertEquals(factsOf(refused).kind, Conflict.Kind.Removed)
        assertEquals(another, Nil)
    }

  test("a text left alone keeps the newer value although the form strips what it sends"):
    runtime().use { rt =>
      for
        _ <- save(rt, Opened.atLogStart, 500, " warn\n")
        opened <- now(rt)
        unchanged <- save(rt, opened, 600, "warn")
        _ <- send(rt, SetQuietly, BudgetArgs("food", 600, " warn\n"))
        padded <- now(rt)
        _ <- save(rt, padded, 600, "block", typed = Set("mode"))
        saved <- save(rt, padded, 700, "warn", typed = Set("limit"))
        stored <- rows(rt)
      yield
        assertEquals((unchanged, saved), (Nil, Nil))
        assertEquals(stored.map(row => (row._1, row._2)), List((700, "block")))
    }

  test("an access rule never reads arguments that their validator refuses"):
    runtime().use { rt =>
      for
        opened <- now(rt)
        seen = opened.showing("category", "limit")
        refused <- send(rt, SetProven, ProvenArgs("food", 0), seen)
      yield assertEquals(refused.map(_.code), List("MUST_BE_POSITIVE"))
    }

  test("the person's own saves since the form opened are no conflict"):
    val own = ClientReqId.fresh()
    runtime().use { rt =>
      for
        _ <- save(rt, Opened.atLogStart, 500)
        opened <- now(rt)
        _ <- save(rt, opened, 800, id = own)
        saved <- save(rt, opened.copy(own = List(own)), 600)
        stored <- rows(rt)
      yield
        assertEquals(saved, Nil)
        assertEquals(stored.map(_._1), List(600))
    }

  test("the spec decides by looking at the conflict, and its answer covers the whole save"):
    runtime().use { rt =>
      for
        _ <- save(rt, Opened.atLogStart, 500)
        opened <- now(rt)
        _ <- save(rt, opened, 500, "block")
        overwritten <- save(rt, opened, 500, "off", SetPicky)
        afterMode <- rows(rt)
        _ <- save(rt, opened, 800, "off", SetQuietly)
        refused <- save(rt, opened, 600, "none", SetPicky)
        stored <- rows(rt)
      yield
        assertEquals(overwritten, Nil)
        assertEquals(afterMode.map(_._2), List("off"))
        assertEquals(factsOf(refused).changes.map(_.field).sorted, List("limit", "mode"))
        assertEquals(stored.map(row => (row._1, row._2)), List((800, "off")))
    }

  test("a command that declares nothing, or a save without positions, overwrites"):
    runtime().use { rt =>
      for
        _ <- save(rt, Opened.atLogStart, 500)
        opened <- now(rt)
        _ <- save(rt, opened, 800)
        quiet <- save(rt, opened, 600, spec = SetQuietly)
        oldTab <- send(rt, SetBudget, BudgetArgs("food", 700, "warn"))
        stored <- rows(rt)
      yield
        assertEquals((quiet, oldTab), (Nil, Nil))
        assertEquals(stored.map(_._1), List(700))
    }

  test("a position of another log says nothing, so the save is not compared"):
    runtime().use { rt =>
      for
        _ <- save(rt, Opened.atLogStart, 500)
        saved <- save(rt, Opened(EventId("another-log")), 600)
        stored <- rows(rt)
      yield
        assertEquals(saved, Nil)
        assertEquals(stored.map(_._1), List(600))
    }

  test("a row the sender may not read is not compared, so nothing in it is revealed"):
    runtime(NobodyReads).use { rt =>
      for
        _ <- save(rt, Opened.atLogStart, 500)
        opened <- now(rt)
        _ <- save(rt, opened, 800)
        saved <- save(rt, opened, 600)
      yield assertEquals(saved, Nil)
    }

  private def modes(rt: App): IO[Map[String, String]] =
    rt.currentDb.map(_.view[Budget].all.map(row => row.category -> row.mode).toMap)

  test("a value the person typed is a change, even when the row held it while the form opened"):
    runtime().use { rt =>
      for
        _ <- save(rt, Opened.atLogStart, 500)
        opened <- now(rt)
        _ <- save(rt, opened, 800)
        refused <- save(rt, opened, 500, typed = Set("limit"))
        stored <- rows(rt)
      yield
        assertEquals(
          factsOf(refused).changes,
          List(ConflictFacts.Change("limit", Some(500.asJson), 800.asJson))
        )
        assertEquals(stored.map(_._1), List(800))
    }

  test("an argument written to rows that disagree is not replaced by the value of one of them"):
    runtime().use { rt =>
      for
        start <- now(rt)
        _ <- save(rt, start, 1, "warn", category = "a")
        _ <- save(rt, start, 1, "off", category = "b")
        _ <- save(rt, start, 1, "off", category = "c")
        opened <- now(rt)
        _ <- save(rt, opened, 1, "block", category = "a")
        _ <- send(rt, SetEveryMode, ModeArgs("warn"), opened.showing("mode"))
        stored <- modes(rt)
      yield assertEquals(stored, Map("a" -> "warn", "b" -> "warn", "c" -> "warn"))
    }

  test("a newer value replaces an untouched one in every row, whatever a file upload did before"):
    val photo = FileContent("receipt.png", Some("image/png"), Vector[Byte](1, 2, 3))
    def replace(rt: App, seen: Opened, mode: String): IO[List[OperationError]] =
      val args = ReceiptArgs("food", mode, photo)
      send(rt, ReplaceReceiptCommand, args, seen.showing("category", "mode", "image"))
    PresenceRegistry.clear()
    runtime().use { rt =>
      for
        start <- now(rt)
        first <- replace(rt, start, "warn")
        opened <- now(rt)
        _ <- replace(rt, opened, "block")
        _ <- IO(PresenceRegistry.clear())
        saved <- replace(rt, opened, "warn")
        stored <- rt.currentDb.map(_.view[Receipt].all.map(_.mode))
      yield
        assertEquals((first, saved), (Nil, Nil))
        assertEquals(stored, List("block"))
        assertEquals(PresenceRegistry.claim("warn", Instant.EPOCH), None)
        assertEquals(PresenceRegistry.claim("block", Instant.EPOCH), Some("food"))
    }

  private val strictly: InvariantSet =
    Invariants.unsafe(
      Invariant.row[Budget](TestMessages.text("A blocking budget needs at least 700."))((row, _) =>
        isAllowed(row.mode, row.limit)
      )
    )

  List(
    ("its validation", InvariantSet.empty, SetCarefully),
    ("an invariant", strictly, SetBudget)
  ).foreach { (refusing, invariants, spec) =>
    test(s"a newer value that $refusing refuses becomes a change the command decides on"):
      runtime(invariants = invariants).use { rt =>
        for
          start <- now(rt)
          _ <- save(rt, start, 800)
          opened <- now(rt)
          _ <- save(rt, opened, 800, "block")
          refused <- save(rt, opened, 600, spec = spec)
          confirmed <- save(rt, Opened(factsOf(refused).compared.at), 600, spec = spec)
          stored <- rows(rt)
        yield
          assertEquals(
            factsOf(refused).changes,
            List(ConflictFacts.Change("mode", Some("warn".asJson), "block".asJson))
          )
          assertEquals(confirmed, Nil)
          assertEquals(stored.map(row => (row._1, row._2)), List((600, "warn")))
      }
  }

  test("a value left alone is not refused for what it was when a newer one makes the save valid"):
    runtime().use { rt =>
      for
        start <- now(rt)
        _ <- save(rt, start, 500)
        opened <- now(rt)
        _ <- save(rt, opened, 800)
        saved <- save(rt, opened, 500, "block", SetCarefully, typed = Set("mode"))
        stored <- rows(rt)
      yield
        assertEquals(saved, Nil)
        assertEquals(stored.map(row => (row._1, row._2)), List((800, "block")))
    }

  test("a save invalid with either value answers the newer one"):
    runtime().use { rt =>
      for
        start <- now(rt)
        _ <- save(rt, start, 500)
        opened <- now(rt)
        _ <- save(rt, opened, 600)
        refused <- save(rt, opened, 500, "block", SetCarefully, typed = Set("mode"))
        stored <- rows(rt)
      yield
        assertEquals(
          factsOf(refused).changes,
          List(ConflictFacts.Change("limit", Some(500.asJson), 600.asJson))
        )
        assertEquals(stored.map(row => (row._1, row._2)), List((600, "warn")))
    }

  test("a newer value the command cannot read becomes a change it decides on"):
    runtime().use { rt =>
      for
        start <- now(rt)
        _ <- save(rt, start, 500)
        opened <- now(rt)
        _ <- save(rt, opened, 500, "block")
        args = KnownModeArgs(KnownMode.warn)
        refused <- send(rt, SetKnownMode, args, opened.showing("mode"))
      yield assertEquals(
        factsOf(refused).changes,
        List(ConflictFacts.Change("mode", Some("warn".asJson), "block".asJson))
      )
    }

  test("an accepted save says which newer values it kept, also to a retry after a restart"):
    val id = ClientReqId.fresh()
    def keptBy(rt: App, opened: Opened): IO[Option[ComparedArguments]] =
      val seen = opened.copy(typed = Set("limit")).showing("category", "limit", "mode")
      rt.invokeByNameCommit(
        SetBudget.name,
        BudgetArgs("food", 600, "warn").asJson,
        clientReqId = id,
        seen = seen
      ).map(
        _.events.collectFirst { case invoked: Event.CommandInvoked => invoked.compared }.flatten
      )
    for
      path <- freshPath
      answers <- runtimeAt(path).use { rt =>
        for
          start <- now(rt)
          _ <- save(rt, start, 500)
          opened <- now(rt)
          _ <- save(rt, opened, 500, "block")
          before <- now(rt)
          kept <- keptBy(rt, opened)
        yield (opened, before, kept)
      }
      (opened, before, kept) = answers
      retried <- runtimeAt(path).use(keptBy(_, opened))
    yield
      val newer = Map("mode" -> "block".asJson)
      assertEquals(
        kept,
        Some(ComparedArguments(before.at, List("category", "limit", "mode"), newer))
      )
      assertEquals(retried, kept)

  test("a patch and a plain argument are decided together, and a hidden row before either"):
    def refusal(
        policy: ReadPolicy.Aux[Schema, Unit],
        shown: String*
    ): IO[List[OperationError]] =
      runtime(policy).use { rt =>
        for
          start <- now(rt)
          _ <- save(rt, start, 500)
          opened <- now(rt)
          budget <- rt.currentDb.map(_.view[Budget].all.head)
          _ <- save(rt, opened, 800, "block", SetQuietly)
          edit = EditArgs(Patch.fromRow[BudgetLimit](budget).set(_.limit, 600), "off")
          typed = opened.copy(typed = Set("mode", "budget/limit"))
          refused <- send(rt, EditBudget, edit, typed.showing(shown*))
        yield refused
      }
    for
      refused <- refusal(EveryoneReads, "mode")
      placed <- refusal(EveryoneReads, "mode", "budget/limit")
      hidden <- refusal(NobodyReads, "mode")
    yield
      assertEquals(
        factsOf(refused).changes,
        List(
          ConflictFacts.Change("budget/limit", Some(500.asJson), 800.asJson),
          ConflictFacts.Change("mode", Some("warn".asJson), "block".asJson)
        )
      )
      assertEquals(factsOf(placed).changes, factsOf(refused).changes)
      assertEquals(hidden.map(OperationError.code), List(FrameworkErrors.Forbidden))

  private def editLimit(
      rt: App,
      seen: Opened,
      limit: Int,
      spec: CommandSpec[?, ?, EditArgs, ?] = EditBudget
  ): IO[List[OperationError]] =
    budgetRef(rt).flatMap { budget =>
      val edit = EditArgs(Patch.of[BudgetLimit](budget).set(_.limit, limit), "warn")
      val typed = seen.copy(typed = Set("budget/limit"))
      send(rt, spec, edit, typed.showing("budget/limit"))
    }

  test("a patch is compared with what its row held where the form showed it"):
    runtime().use { rt =>
      for
        _ <- save(rt, Opened.atLogStart, 500)
        opened <- now(rt)
        _ <- save(rt, opened, 800)
        refused <- editLimit(rt, opened, 600)
        kept <- rows(rt)
        sameValue <- editLimit(rt, opened, 800)
        confirmed <- editLimit(rt, Opened(factsOf(refused).compared.at), 600)
        stored <- rows(rt)
      yield
        assertEquals(
          factsOf(refused).changes,
          List(ConflictFacts.Change("budget/limit", Some(500.asJson), 800.asJson))
        )
        assertEquals(kept.map(_._1), List(800))
        assertEquals((sameValue, confirmed), (Nil, Nil))
        assertEquals(stored.map(_._1), List(600))
    }

  test("a patch whose row the same tab changed since is compared with what its form showed"):
    val own = ClientReqId.fresh()
    runtime().use { rt =>
      for
        _ <- save(rt, Opened.atLogStart, 500)
        opened <- now(rt)
        _ <- send(rt, SetQuietly, BudgetArgs("food", 700, "warn"))
        _ <- send(rt, SetQuietly, BudgetArgs("food", 800, "warn"), id = own)
        refused <- editLimit(rt, opened.copy(own = List(own)), 650)
        kept <- rows(rt)
      yield
        assertEquals(
          factsOf(refused).changes,
          List(ConflictFacts.Change("budget/limit", Some(500.asJson), 800.asJson))
        )
        assertEquals(kept.map(_._1), List(800))
    }

  test("a patch conflict found by position is answered before the command validates or runs"):
    runtime().use { rt =>
      for
        _ <- save(rt, Opened.atLogStart, 500)
        opened <- now(rt)
        _ <- save(rt, opened, 800)
        refused <- editLimit(rt, opened, 600, EditUnchecked)
      yield assertEquals(
        factsOf(refused).changes,
        List(ConflictFacts.Change("budget/limit", Some(500.asJson), 800.asJson))
      )
    }

  test("an edit of an ephemeral row over someone else's is refused, whatever position it names"):
    runtime().use { rt =>
      for
        _ <- send(rt, PlacePointer, PointerArgs(1))
        opened <- now(rt)
        shown <- rt.currentDb.map(_.view[Pointer].all.head)
        moveTo = (x: Int) => MoveArgs(Patch.fromRow[PointerPlace](shown).set(_.x, x))
        other <- send(rt, MovePointer, moveTo(2))
        refused <- send(rt, MovePointer, moveTo(3), opened.showing("pointer/x"))
        kept <- rt.currentDb.map(_.view[Pointer].all.map(_.x))
      yield
        assertEquals(other, Nil)
        assertEquals(
          factsOf(refused).changes,
          List(ConflictFacts.Change("pointer/x", Some(1.asJson), 2.asJson))
        )
        assertEquals(kept, List(2))
    }

  test("a patch whose position tells nothing asks the command, and never overwrites in silence"):
    runtime().use { rt =>
      for
        _ <- save(rt, Opened.atLogStart, 500)
        refused <- editLimit(rt, Opened(EventId("of-another-log")), 600)
        kept <- rows(rt)
      yield
        assertEquals(
          factsOf(refused).changes,
          List(ConflictFacts.Change("budget/limit", None, 500.asJson))
        )
        assertEquals(kept.map(_._1), List(500))
    }

  test("a patch never tells what a past row held that the sender may not read"):
    runtime(OpenRowsRead).use { rt =>
      for
        _ <- save(rt, Opened.atLogStart, 111, "hidden")
        opened <- now(rt)
        _ <- send(rt, SetBudget, BudgetArgs("food", 800, "open"))
        refused <- editLimit(rt, opened, 600)
      yield assertEquals(
        factsOf(refused).changes,
        List(ConflictFacts.Change("budget/limit", None, 800.asJson))
      )
    }

  test("a save that met no conflict does not ask the command"):
    runtime().use { rt =>
      for
        start <- now(rt)
        first <- save(rt, start, 500, spec = SetWatched)
        opened <- now(rt)
        second <- save(rt, opened, 600, spec = SetWatched)
      yield
        assertEquals((first, second), (Nil, Nil))
        assertEquals(SetWatched.timesAsked.get, 0)
    }

  test("a row that holds the value already does not stop a newer one from staying in another"):
    runtime().use { rt =>
      for
        start <- now(rt)
        _ <- save(rt, start, 1, "warn", category = "a")
        _ <- save(rt, start, 1, "warn", category = "b")
        opened <- now(rt)
        _ <- save(rt, opened, 1, "block", category = "a")
        saved <- send(rt, SetModeOfOne, ModeArgs("warn"), opened.showing("mode"))
        stored <- modes(rt)
      yield
        assertEquals(saved, Nil)
        assertEquals(stored, Map("a" -> "block", "b" -> "warn"))
    }

  // What an app that still had the case wrote.
  private def storeStage(
      path: Path,
      stage: String,
      command: ClientReqId = ClientReqId.fresh()
  ): IO[EventId] =
    EventStore.open(path).use { store =>
      for
        events <- store.readAll
        created = events.collectFirst { case event: Event.EntityCreated => event }.get
        id = EventId(s"stage-$stage")
        envelope = created.envelope.copy(id = id, txn = TxnId(id.value))
        _ <- store.append(
          List(
            Event.CommandInvoked(
              envelope.copy(id = EventId(s"command-$stage")),
              CommandName("SetStage"),
              Map.empty,
              None,
              command
            ),
            Event.FieldUpdated(
              envelope,
              created.entity,
              created.ref,
              Map("stage" -> stage.asJson),
              created.version
            )
          )
        )
      yield id
    }

  test("an older version that no longer decodes leaves later ones comparable, itself not"):
    for
      path <- freshPath
      _ <- runtimeAt(path).use(save(_, Opened.atLogStart, 500))
      retired <- storeStage(path, "Retired")
      reopened <- storeStage(path, "Open")
      answers <- runtimeAt(path).use { rt =>
        for
          _ <- save(rt, Opened(reopened), 800)
          refused <- save(rt, Opened(reopened), 600)
          saved <- save(rt, Opened(retired), 700)
          stored <- rows(rt)
        yield (refused, saved, stored)
      }
      (refused, saved, stored) = answers
    yield
      assertEquals(factsOf(refused).changes.map(_.field), List("limit"))
      assertEquals(saved, Nil)
      assertEquals(stored.map(_._1), List(700))

  test("a patch is compared where its form showed the row, though a later version is unreadable"):
    val own = ClientReqId.fresh()
    for
      path <- freshPath
      opened <- runtimeAt(path).use(rt => save(rt, Opened.atLogStart, 500) *> now(rt))
      _ <- storeStage(path, "Retired", own)
      _ <- storeStage(path, "Open")
      refused <- runtimeAt(path).use(rt =>
        send(rt, SetQuietly, BudgetArgs("food", 800, "warn")) *>
          editLimit(rt, opened.copy(own = List(own)), 600)
      )
    yield assertEquals(
      factsOf(refused).changes,
      List(ConflictFacts.Change("budget/limit", Some(500.asJson), 800.asJson))
    )

  test("one save reads the history of a row once, and not at all when the row did not change"):
    val pastReads = AtomicInteger(0)
    def reads(save: IO[List[OperationError]]): IO[Int] =
      IO(pastReads.set(0)) *> save *> IO(pastReads.get)
    for
      path <- freshPath
      counts <- EventStore.open(path).use { opened =>
        val counting = new EventStore:
          export opened.{rowWrites as _, *}
          private[marcel] def rowWrites(row: RowKey, afterSeq: Long, lastSeq: Long) =
            IO(pastReads.updateAndGet(reads => if afterSeq == 0L then reads + 1 else reads)) *>
              opened.rowWrites(row, afterSeq, lastSeq)
        runtimeAt(path, store = Some(counting)).use { rt =>
          for
            _ <- save(rt, Opened.atLogStart, 500)
            form <- now(rt)
            unchanged <- reads(save(rt, form, 600))
            changed <- reads(save(rt, form, 700, "block"))
          yield (unchanged, changed)
        }
      }
    yield assertEquals(counts, (0, 1))

  test("one save over many changed rows reads this tab's commands once"):
    val ownReads = AtomicInteger(0)
    val own = ClientReqId.fresh()
    for
      path <- freshPath
      saved <- EventStore.open(path).use { opened =>
        val counting = new EventStore:
          export opened.{transactionsOf as _, *}
          private[marcel] def transactionsOf(ids: List[ClientReqId]) =
            IO(ownReads.incrementAndGet()) *> opened.transactionsOf(ids)
        runtimeAt(path, store = Some(counting)).use { rt =>
          for
            start <- now(rt)
            _ <- List("a", "b", "c").traverse_(name => save(rt, start, 1, category = name))
            form <- now(rt)
            _ <- send(rt, SetEveryMode, ModeArgs("block"), id = own)
            _ <- IO(ownReads.set(0))
            saved <- send(
              rt,
              SetEveryMode,
              ModeArgs("off"),
              form.copy(own = List(own), typed = Set("mode")).showing("mode")
            )
          yield saved
        }
      }
    yield
      assertEquals(saved, Nil)
      assertEquals(ownReads.get, 1)

  test("a past row the sender may not read counts as one they did not see"):
    runtime(OpenRowsRead).use { rt =>
      for
        start <- now(rt)
        _ <- save(rt, start, 111, "hidden")
        opened <- now(rt)
        _ <- send(rt, SetBudget, BudgetArgs("food", 800, "open"))
        refused <- save(rt, opened, 600, "open")
      yield assertEquals(
        factsOf(refused).changes,
        List(ConflictFacts.Change("limit", None, 800.asJson))
      )
    }

  test("a name the command no longer has is ignored"):
    runtime().use { rt =>
      for
        start <- now(rt)
        _ <- save(rt, start, 500)
        opened <- now(rt)
        _ <- save(rt, opened, 800)
        names = opened.showing("saves", "gone")
        saved <- send(rt, SetBudget, BudgetArgs("food", 600, "warn"), names)
        stored <- rows(rt)
      yield
        assertEquals(saved, Nil)
        assertEquals(stored.map(_._1), List(600))
    }

  test("the same set in another order is no change"):
    val names = List("a", "b", "c")
    def label(rt: App, seen: Opened, labels: List[String]): IO[List[OperationError]] =
      val args = Json.obj("category" -> "food".asJson, "labels" -> labels.asJson)
      sendJson(rt, SetLabels.name, args, seen.showing("category", "labels"))
    runtime().use { rt =>
      for
        start <- now(rt)
        _ <- save(rt, start, 500)
        opened <- now(rt)
        _ <- label(rt, opened, names)
        filled <- now(rt)
        _ <- label(rt, filled, names :+ "d")
        saved <- label(rt, filled, names.reverse)
        stored <- rt.currentDb.map(_.view[Budget].all.map(_.labels))
      yield
        assertEquals(saved, Nil)
        assertEquals(stored, List((names :+ "d").toSet))
    }

  test("what the same tab changed from another control is no conflict"):
    val (deletion, raise) = (ClientReqId.fresh(), ClientReqId.fresh())
    runtime().use { rt =>
      for
        start <- now(rt)
        _ <- save(rt, start, 500)
        opened <- now(rt)
        ref <- budgetRef(rt)
        _ <- send(rt, RemoveBudget, RemoveArgs(ref), id = deletion)
        again <- save(rt, opened.copy(own = List(deletion)), 500)
        reopened <- now(rt)
        _ <- send(rt, SetQuietly, BudgetArgs("food", 600, "warn"), id = raise)
        saved <- save(rt, reopened.copy(own = List(raise)), 500, "block")
        stored <- rows(rt)
      yield
        assertEquals((again, saved), (Nil, Nil))
        assertEquals(stored.map(row => (row._1, row._2)), List((600, "block")))
    }

  test("a refusal that holds a change says Changed even when another row was removed"):
    runtime().use { rt =>
      for
        start <- now(rt)
        _ <- save(rt, start, 500, category = "a")
        ref <- budgetRef(rt)
        _ <- save(rt, start, 500, category = "b")
        opened <- now(rt)
        _ <- send(rt, RemoveBudget, RemoveArgs(ref))
        _ <- save(rt, opened, 800, category = "b")
        refused <- send(rt, SetTwo, LimitArgs(600), opened.showing("limit"))
      yield
        assertEquals(factsOf(refused).kind, Conflict.Kind.Changed)
        assertEquals(
          factsOf(refused).changes,
          List(ConflictFacts.Change("limit", Some(500.asJson), 800.asJson))
        )
    }

  test("many changed fields carry what happened once"):
    runtime().use { rt =>
      for
        start <- now(rt)
        _ <- save(rt, start, 500)
        opened <- now(rt)
        _ <- save(rt, opened, 800, "block")
        refused <- save(rt, opened, 600, "off")
      yield
        val carried = refused.collect { case error: OperationError.Conflict => error.facts }
        assertEquals(carried.map(_.isDefined), List(true, false))
        assertEquals(factsOf(refused).compared.names, List("category", "limit", "mode"))
    }

object SeenArgumentsSpec:
  /** A form that filled every field at the event `at`, except those `typed`. */
  final case class Opened(
      at: EventId,
      own: List[ClientReqId] = Nil,
      typed: Set[String] = Set.empty
  ):
    def showing(fields: String*): SeenForm =
      SeenForm(fields.map(name => name -> SeenArgument(at, !typed(name))).toMap, own)

  object Opened:
    val atLogStart: Opened = Opened(EventId.logStart)

  type Schema = (budgets: Budget, memos: Memo, receipts: Receipt, pointers: Pointer)

  def limitChanged(current: Int): Message =
    TestMessages.text("Someone else set this limit to {current}.", "current" -> current)

  val limitGone: Message = TestMessages.text("Someone else removed this limit.")

  enum Stage derives EnumCodec:
    case Open

  @uniqueKeys("category")
  final case class Budget(
      id: RefTo[Budget],
      createdAt: Instant,
      updatedAt: Instant,
      category: String,
      limit: Int,
      mode: String,
      saves: Int,
      labels: Set[String],
      stage: Stage
  ) extends Entity[Budget] derives MarcelCodec, MarcelEntity

  object Budget extends MarcelEntityCompanion[Budget]

  final case class NewBudget(
      category: String,
      limit: Int,
      mode: String,
      saves: Int,
      labels: Set[String] = Set.empty,
      stage: Stage = Stage.Open
  ) derives MarcelCodec

  final case class Memo(id: RefTo[Memo], createdAt: Instant, updatedAt: Instant, body: String)
      extends Entity[Memo] derives MarcelCodec, MarcelEntity

  final case class Receipt(
      id: RefTo[Receipt],
      createdAt: Instant,
      updatedAt: Instant,
      category: String,
      mode: String,
      image: StoredFileRef
  ) extends Entity[Receipt] derives MarcelCodec, MarcelEntity

  object Receipt extends MarcelEntityCompanion[Receipt]

  final case class NewReceipt(category: String, mode: String, image: StoredFileRef)
      derives MarcelCodec

  @ephemeral
  final case class Pointer(id: RefTo[Pointer], createdAt: Instant, updatedAt: Instant, x: Int)
      extends Entity[Pointer] derives MarcelCodec, MarcelEntity

  object Pointer extends MarcelEntityCompanion[Pointer]

  final case class PointerPlace(x: Int) extends PatchShape[Pointer] derives PatchSchema

  final case class PointerArgs(x: Int) derives MarcelCodec

  object PlacePointer extends CommandSpec[Schema, Unit, PointerArgs, Unit]:
    def access = AccessRule.public[Schema, PointerArgs]
    def validate(args: PointerArgs, db: TypedDb[Schema], clock: Clock) = Nil
    def optimisticHint(args: PointerArgs, db: TypedDb[Schema]) = List(Pointer.create(args).draft)

  final case class MoveArgs(pointer: Patch[PointerPlace]) derives MarcelCodec

  object MovePointer extends CommandSpec[Schema, Unit, MoveArgs, Unit]:
    def access = AccessRule.public[Schema, MoveArgs]
    override def whenDataChangedSinceSeen(conflict: Conflict[MoveArgs]) = Reject(limitGone)
    def validate(args: MoveArgs, db: TypedDb[Schema], clock: Clock) = Nil
    def optimisticHint(args: MoveArgs, db: TypedDb[Schema]) =
      List(EventDraft.updateEntity(args.pointer))

  def isAllowed(mode: String, limit: Int): Boolean = mode != "block" || limit >= 700

  final case class BudgetArgs(category: String, limit: Int, mode: String) derives MarcelCodec

  abstract class CreateOrUpdate extends CommandSpec[Schema, Unit, BudgetArgs, Unit]:
    def access = AccessRule.public[Schema, BudgetArgs]
    def validate(args: BudgetArgs, db: TypedDb[Schema], clock: Clock) = Nil
    def optimisticHint(args: BudgetArgs, db: TypedDb[Schema]) =
      db.budgets.all.find(_.category == args.category) match
        case Some(row) =>
          List(
            row
              .update(_.copy(limit = args.limit, mode = args.mode, saves = row.saves + 1))
              .draft
          )
        case None =>
          List(Budget.create(NewBudget(args.category, args.limit, args.mode, 1)).draft)

  object SetBudget extends CreateOrUpdate:
    override def whenDataChangedSinceSeen(conflict: Conflict[BudgetArgs]) =
      conflict.current(_.limit).fold(Reject(limitGone))(limit => Reject(limitChanged(limit)))

  object SetQuietly extends CreateOrUpdate

  object SetPicky extends CreateOrUpdate:
    override def whenDataChangedSinceSeen(conflict: Conflict[BudgetArgs]) =
      if conflict.changed(_.limit) then Reject(TestMessages.text("Look again.")) else Overwrite

  object SetCarefully extends CreateOrUpdate:
    override def validate(args: BudgetArgs, db: TypedDb[Schema], clock: Clock) =
      if isAllowed(args.mode, args.limit) then Nil
      else List(OperationError.Form("LOW_LIMIT", TestMessages.text("Needs at least 700.")))
    override def whenDataChangedSinceSeen(conflict: Conflict[BudgetArgs]) = Reject(limitGone)

  final case class ModeArgs(mode: String) derives MarcelCodec

  object SetEveryMode extends CommandSpec[Schema, Unit, ModeArgs, Unit]:
    def access = AccessRule.public[Schema, ModeArgs]
    override def whenDataChangedSinceSeen(conflict: Conflict[ModeArgs]) = Overwrite
    def validate(args: ModeArgs, db: TypedDb[Schema], clock: Clock) = Nil
    def optimisticHint(args: ModeArgs, db: TypedDb[Schema]) =
      db.budgets.all.map(_.update(_.copy(mode = args.mode)).draft)

  final case class LabelArgs(category: String, labels: Set[String]) derives MarcelCodec

  object SetLabels extends CommandSpec[Schema, Unit, LabelArgs, Unit]:
    def access = AccessRule.public[Schema, LabelArgs]
    override def whenDataChangedSinceSeen(conflict: Conflict[LabelArgs]) = Overwrite
    def validate(args: LabelArgs, db: TypedDb[Schema], clock: Clock) = Nil
    def optimisticHint(args: LabelArgs, db: TypedDb[Schema]) =
      db.budgets.all
        .filter(_.category == args.category)
        .map(_.update(_.copy(labels = args.labels)).draft)

  final case class LimitArgs(limit: Int) derives MarcelCodec

  /** Updates budget "b" and creates "a" again. */
  object SetTwo extends CommandSpec[Schema, Unit, LimitArgs, Unit]:
    def access = AccessRule.public[Schema, LimitArgs]
    override def whenDataChangedSinceSeen(conflict: Conflict[LimitArgs]) = Reject(limitGone)
    def validate(args: LimitArgs, db: TypedDb[Schema], clock: Clock) = Nil
    def optimisticHint(args: LimitArgs, db: TypedDb[Schema]) =
      Budget.create(NewBudget("a", args.limit, "warn", 1)).draft ::
        db.budgets.all.map(_.update(_.copy(limit = args.limit)).draft)

  final case class ReceiptArgs(category: String, mode: String, image: FileContent)
      derives MarcelCodec

  object ReplaceReceiptCommand extends CommandSpec[Schema, Unit, ReceiptArgs, Unit]:
    def access = AccessRule.public[Schema, ReceiptArgs]
    override def whenDataChangedSinceSeen(conflict: Conflict[ReceiptArgs]) = Reject(limitGone)
    def validate(args: ReceiptArgs, db: TypedDb[Schema], clock: Clock) = Nil
    def optimisticHint(args: ReceiptArgs, db: TypedDb[Schema]) = Nil

  object ReplaceReceipt
      extends CommandHandler[Schema, Unit, Unit, ReceiptArgs, Unit](ReplaceReceiptCommand):
    def handle(args: ReceiptArgs, proof: Unit, ports: Unit)(using db: TypedDb[Schema]) =
      val upload = StoredFileRef.upload(args.image)
      PresenceStaging.record(args.mode, args.category)
      val stored = db.receipts.all.find(_.category == args.category) match
        case Some(row) => row.update(_.copy(mode = args.mode, image = upload.file)).draft
        case None => Receipt.create(NewReceipt(args.category, args.mode, upload.file)).draft
      Right(List(upload.draft, stored))

  object SetWatched extends CreateOrUpdate:
    val timesAsked: AtomicInteger = AtomicInteger(0)
    override def whenDataChangedSinceSeen(conflict: Conflict[BudgetArgs]) =
      timesAsked.incrementAndGet(): Unit
      Overwrite

  /** Sets the mode of budget "a" and only counts a save of the others. */
  object SetModeOfOne extends CommandSpec[Schema, Unit, ModeArgs, Unit]:
    def access = AccessRule.public[Schema, ModeArgs]
    override def whenDataChangedSinceSeen(conflict: Conflict[ModeArgs]) = Reject(limitGone)
    def validate(args: ModeArgs, db: TypedDb[Schema], clock: Clock) = Nil
    def optimisticHint(args: ModeArgs, db: TypedDb[Schema]) =
      db.budgets.all.map(row =>
        if row.category == "a" then row.update(_.copy(mode = args.mode)).draft
        else row.update(_.copy(saves = row.saves + 1)).draft
      )

  enum KnownMode derives EnumCodec:
    case warn

  final case class KnownModeArgs(mode: KnownMode) derives MarcelCodec

  object SetKnownMode extends CommandSpec[Schema, Unit, KnownModeArgs, Unit]:
    def access = AccessRule.public[Schema, KnownModeArgs]
    override def whenDataChangedSinceSeen(conflict: Conflict[KnownModeArgs]) = Reject(limitGone)
    def validate(args: KnownModeArgs, db: TypedDb[Schema], clock: Clock) = Nil
    def optimisticHint(args: KnownModeArgs, db: TypedDb[Schema]) =
      db.budgets.all.map(_.update(_.copy(mode = args.mode.toString)).draft)

  final case class BudgetLimit(limit: Int) extends PatchShape[Budget] derives PatchSchema

  final case class EditArgs(budget: Patch[BudgetLimit], mode: String) derives MarcelCodec

  object EditBudget extends CommandSpec[Schema, Unit, EditArgs, Unit]:
    def access = AccessRule.public[Schema, EditArgs]
    override def whenDataChangedSinceSeen(conflict: Conflict[EditArgs]) = Reject(limitGone)
    def validate(args: EditArgs, db: TypedDb[Schema], clock: Clock) = Nil
    def optimisticHint(args: EditArgs, db: TypedDb[Schema]) =
      EventDraft.updateEntity(args.budget) ::
        db.budgets.all.map(_.update(_.copy(mode = args.mode)).draft)

  object EditUnchecked extends CommandSpec[Schema, Unit, EditArgs, Unit]:
    def access = AccessRule.public[Schema, EditArgs]
    override def whenDataChangedSinceSeen(conflict: Conflict[EditArgs]) = Reject(limitGone)
    def validate(args: EditArgs, db: TypedDb[Schema], clock: Clock) =
      throw IllegalStateException("validated an edit in conflict")
    def optimisticHint(args: EditArgs, db: TypedDb[Schema]) = Nil

  final case class ProvenArgs(category: String, limit: Int) derives MarcelCodec

  object ProvenArgs:
    given MarcelValidator[ProvenArgs] with
      def validate(args: ProvenArgs): List[ValidationError] =
        if args.limit > 0 then Nil
        else List(ValidationError.Field("limit", ValidationCode.MustBePositive))

  /** Its access rule relies on a validated limit. */
  object SetProven extends CommandSpec[Schema, Unit, ProvenArgs, Unit]:
    def access = AccessRule.proving((args, _) =>
      require(args.limit > 0)
      Right(())
    )
    override def whenDataChangedSinceSeen(conflict: Conflict[ProvenArgs]) = Reject(limitGone)
    def validate(args: ProvenArgs, db: TypedDb[Schema], clock: Clock) = Nil
    def optimisticHint(args: ProvenArgs, db: TypedDb[Schema]) = Nil

  object SetProvenHandler extends PureHandler(SetProven)

  final case class RecategorizeArgs(budgetId: RefTo[Budget], category: String) derives MarcelCodec

  object Recategorize extends CommandSpec[Schema, Unit, RecategorizeArgs, Unit]:
    def access = AccessRule.public[Schema, RecategorizeArgs]
    def validate(args: RecategorizeArgs, db: TypedDb[Schema], clock: Clock) = Nil
    def optimisticHint(args: RecategorizeArgs, db: TypedDb[Schema]) =
      db.budgets.all
        .filter(_.id == args.budgetId)
        .map(_.update(_.copy(category = args.category)).draft)

  final case class RemoveArgs(budgetId: RefTo[Budget]) derives MarcelCodec

  object RemoveBudget extends CommandSpec[Schema, Unit, RemoveArgs, Unit]:
    def access = AccessRule.public[Schema, RemoveArgs]
    def validate(args: RemoveArgs, db: TypedDb[Schema], clock: Clock) = Nil
    def optimisticHint(args: RemoveArgs, db: TypedDb[Schema]) =
      List(EventDraft.deleteEntity[Budget](args.budgetId))

  private def policyOf(budgets: ReadRule[Schema, Unit, Budget]): ReadPolicy.Aux[Schema, Unit] =
    new ReadPolicy[Schema]:
      type AuthContext = Unit
      def buildAuthContext(actor: Option[User])(using db: TypedDb[Schema]): Unit = ()
      def rules = ReadRules.exhaustive[Schema, Unit](
        ReadRuleEntry.of[Schema, Unit, Budget](budgets),
        ReadRuleEntry.of[Schema, Unit, Memo](ReadRule.public),
        ReadRuleEntry.of[Schema, Unit, Receipt](ReadRule.public),
        ReadRuleEntry.of[Schema, Unit, Pointer](ReadRule.public)
      )

  val EveryoneReads: ReadPolicy.Aux[Schema, Unit] = policyOf(ReadRule.public)
  val NobodyReads: ReadPolicy.Aux[Schema, Unit] = policyOf(ReadRule.hidden)
  val OpenRowsRead: ReadPolicy.Aux[Schema, Unit] = policyOf(
    ReadRule.fromPredicate(
      ReadPredicate.auth[Schema, Unit, Budget]((row, _) => row.mode != "hidden")
    )
  )
