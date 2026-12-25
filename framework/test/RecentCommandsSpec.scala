package marcel.test

import cats.effect.{Deferred, IO}
import marcel.core.*
import marcel.runtime.*
import munit.CatsEffectSuite

class RecentCommandsSpec extends CatsEffectSuite:

  private def commit(cursor: String): Commit =
    Commit(Nil, Map.empty, Map.empty, EventId.logStart, EventId(cursor))

  private def settledAs(cursor: String): AcceptedCommand.Settled =
    new AcceptedCommand.Settled(commit(cursor))

  private val pending: IO[AcceptedCommand.Pending] =
    Deferred[IO, Either[Throwable, PublishedCommit]].map(new AcceptedCommand.Pending(_, None))

  private val (a, b, c) = (ClientReqId("a"), ClientReqId("b"), ClientReqId("c"))

  test("settling past the capacity evicts the oldest settled command and no pending one"):
    pending.map { waiting =>
      val registered = List(a, b, c, ClientReqId("waiting"))
        .foldLeft(RecentCommands.empty(2))(_.register(_, waiting))
      val settled = registered.settle(b, commit("b")).settle(a, commit("a")).settle(c, commit("c"))
      assertEquals(settled.get(b), None)
      assertEquals(settled.get(a), Some(settledAs("a")))
      assertEquals(settled.get(c), Some(settledAs("c")))
      assertEquals(settled.get(ClientReqId("waiting")), Some(waiting))
    }

  test("only a pending command settles"):
    pending.map { waiting =>
      val settled =
        RecentCommands.empty(2).register(a, waiting).settle(a, commit("a")).settle(a, commit("x"))
      assertEquals(settled.get(a), Some(settledAs("a")))
      assertEquals(settled.settle(b, commit("b")).get(b), None)
    }

  test("a capacity of zero keeps pending commands only"):
    pending.map { waiting =>
      val registered = RecentCommands.empty(0).register(a, waiting)
      assertEquals(registered.get(a), Some(waiting))
      assertEquals(registered.settle(a, commit("a")).get(a), None)
    }

  test("a negative capacity is refused"):
    val _ = intercept[IllegalArgumentException](RecentCommands.empty(-1))
