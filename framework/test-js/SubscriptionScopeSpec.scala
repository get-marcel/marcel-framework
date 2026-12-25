package marcel.test

import cats.effect.IO
import cats.effect.std.{AtomicCell, Dispatcher, Queue}
import cats.effect.unsafe.implicits.global
import marcel.runtime.SubscriptionScope
import munit.FunSuite
import tyrian.Sub
import tyrian.runtime.{SubHelper, TyrianRuntime}

import scala.concurrent.duration.DurationInt

class SubscriptionScopeSpec extends FunSuite:

  private def inert[A](id: String, value: A): Sub[IO, A] =
    val observable: IO[(Either[Throwable, Unit] => Unit) => IO[Option[IO[Unit]]]] =
      IO.pure(_ => IO.pure(None))
    Sub.Observe(id, observable, (_: Unit) => Some(value))

  private def tracked(
      id: String,
      starts: Queue[IO, Unit],
      cancellations: Queue[IO, Unit]
  ): Sub[IO, Unit] =
    Sub.make[IO, Unit, Unit](id)(_ => starts.offer(()))(_ => cancellations.offer(()))

  private def awaitSignal(queue: Queue[IO, Unit]): IO[Unit] = queue.take.timeout(2.seconds)

  test("namespace prefixes every nested leaf identity"):
    val source = Sub.Batch(
      inert("first", 1),
      Sub.Combine(inert("second", 2), Sub.None)
    )

    val scoped = SubscriptionScope.namespace("page/9", source)

    assertEquals(
      SubHelper.flatten(scoped).map(_.id).toSet,
      Set("page/9/first", "page/9/second")
    )

  test("namespace preserves delivery through Tyrian's runtime"):
    val result: IO[Unit] = Dispatcher
      .sequential[IO]
      .use: dispatcher =>
        for
          current <- AtomicCell[IO].of(List.empty[(String, IO[Unit])])
          messages <- Queue.unbounded[IO, Int]
          released <- Queue.unbounded[IO, Unit]
          source = Sub.make[IO, Int, Unit]("answer") { callback =>
            IO(callback(Right(42)))
          }(_ => released.offer(()))
          _ <- TyrianRuntime.runSubscriptions(current, messages, dispatcher)(
            SubscriptionScope.namespace("app", source)
          )
          delivered <- messages.take.timeout(2.seconds)
          _ <- TyrianRuntime.runSubscriptions(current, messages, dispatcher)(Sub.None)
          _ <- awaitSignal(released)
        yield assertEquals(delivered, 42)

    result.unsafeToFuture()

  test("Tyrian reconciliation cancels and reacquires a page subscription when its epoch changes"):
    val result: IO[Unit] = Dispatcher
      .sequential[IO]
      .use: dispatcher =>
        for
          current <- AtomicCell[IO].of(List.empty[(String, IO[Unit])])
          messages <- Queue.unbounded[IO, Unit]
          starts <- Queue.unbounded[IO, Unit]
          cancellations <- Queue.unbounded[IO, Unit]
          page = tracked("clock", starts, cancellations)
          _ <- TyrianRuntime.runSubscriptions(current, messages, dispatcher)(
            SubscriptionScope.namespace("page/1", page)
          )
          _ <- awaitSignal(starts)
          _ <- TyrianRuntime.runSubscriptions(current, messages, dispatcher)(
            SubscriptionScope.namespace("page/2", page)
          )
          _ <- awaitSignal(cancellations)
          _ <- awaitSignal(starts)
          _ <- TyrianRuntime.runSubscriptions(current, messages, dispatcher)(Sub.None)
          _ <- awaitSignal(cancellations)
          remaining <- current.get
        yield assertEquals(remaining, Nil)

    result.unsafeToFuture()

  test("Tyrian reconciliation retains the app subscription while replacing the page subscription"):
    val result: IO[Unit] = Dispatcher
      .sequential[IO]
      .use: dispatcher =>
        for
          current <- AtomicCell[IO].of(List.empty[(String, IO[Unit])])
          messages <- Queue.unbounded[IO, Unit]
          appStarts <- Queue.unbounded[IO, Unit]
          appCancellations <- Queue.unbounded[IO, Unit]
          pageStarts <- Queue.unbounded[IO, Unit]
          pageCancellations <- Queue.unbounded[IO, Unit]
          app = SubscriptionScope.namespace(
            "app",
            tracked("clock", appStarts, appCancellations)
          )
          firstPage = SubscriptionScope.namespace(
            "page/1",
            tracked("clock", pageStarts, pageCancellations)
          )
          secondPage = SubscriptionScope.namespace(
            "page/2",
            tracked("clock", pageStarts, pageCancellations)
          )
          _ <- TyrianRuntime.runSubscriptions(current, messages, dispatcher)(
            Sub.Batch(app, firstPage)
          )
          _ <- awaitSignal(appStarts)
          _ <- awaitSignal(pageStarts)
          _ <- TyrianRuntime.runSubscriptions(current, messages, dispatcher)(
            Sub.Batch(app, secondPage)
          )
          _ <- awaitSignal(pageCancellations)
          _ <- awaitSignal(pageStarts)
          aliveAfterNavigation <- current.get
          _ <- TyrianRuntime.runSubscriptions(current, messages, dispatcher)(Sub.None)
          _ <- awaitSignal(appCancellations)
          _ <- awaitSignal(pageCancellations)
        yield assertEquals(aliveAfterNavigation.map(_._1).toSet, Set("app/clock", "page/2/clock"))

    result.unsafeToFuture()
