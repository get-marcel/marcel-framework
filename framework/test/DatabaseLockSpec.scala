package marcel.test

import cats.effect.IO
import marcel.runtime.store.{DatabaseFile, DatabaseLock, EventStore}
import munit.CatsEffectSuite

import java.nio.file.Files as JFiles
import scala.concurrent.duration.*

class DatabaseLockSpec extends CatsEffectSuite:

  private val dbPath = ResourceFunFixture(
    fs2.io.file.Files[IO].tempDirectory.map(_.toNioPath.resolve("data").resolve("app.db"))
  )

  dbPath.test("one holder at a time, and the next one gets the lock after it"): path =>
    for
      (first, release) <- DatabaseLock.hold(path).allocated
      second <- DatabaseLock.hold(path).use(IO.pure)
      _ <- release
      third <- DatabaseLock.hold(path).use(IO.pure)
    yield
      assert(first)
      assert(!second)
      assert(third)

  dbPath.test("a holder that came too early gets the lock when it is free"): path =>
    for
      (_, release) <- DatabaseLock.hold(path).allocated
      isTaken <- DatabaseLock
        .hold(path)
        .surround(release *> IO.sleep(1500.millis) *> DatabaseLock.hold(path).use(IO.pure).map(!_))
    yield assert(isTaken)

  dbPath.test("a store is open while a connection to it exists"): path =>
    for
      _ <- IO.blocking(JFiles.createDirectories(path.getParent))
      whileOpen <- EventStore.open(path).surround(DatabaseFile.isOpen(path))
      afterwards <- DatabaseFile.isOpen(path)
      reopened <- EventStore.open(path).use(_ => IO.pure(true))
    yield
      assert(whileOpen)
      assert(!afterwards)
      assert(reopened)
