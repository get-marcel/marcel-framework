package marcel.cli.dev

import munit.FunSuite

import java.nio.file.{Files, Path}
import java.util.concurrent.{LinkedBlockingQueue, SynchronousQueue, TimeUnit}

class DevViewsSpec extends FunSuite:
  private type Built = Either[String, Option[String]]

  private def sources(names: String*): Fingerprint =
    Fingerprint.of(names.map(SourceFile(_, 0L, 0L)))

  private def app(page: String, server: String = "server"): BuiltApp =
    BuiltApp(
      BuiltPart(sources(server), Nil),
      BuiltPart(sources(page), Path.of("app.js")),
      BuiltPart(sources("style"), Path.of("app.css"))
    )

  /** A build waits in `started` until the test hands it an answer, and then the saved page. */
  private final class Fixture:
    private val directory = Files.createTempDirectory("dev-views-spec")
    val jar: Path = directory.resolve("views.jar")
    val said: LinkedBlockingQueue[String] = LinkedBlockingQueue()
    private val started = LinkedBlockingQueue[BuiltApp]()
    private val answers = SynchronousQueue[Built]()
    private val savedPages = SynchronousQueue[Fingerprint]()
    val views: DevViews = DevViews(
      jar,
      built =>
        started.put(built)
        answers.take().map(_.map(Files.writeString(directory.resolve("built.jar"), _)))
      ,
      () => savedPages.take()
    )

    def save(built: BuiltApp): Unit =
      views.withdrawUnlessFrom(built)
      views.buildAfterwards(built)(said.put)

    def nextBuild(): Option[BuiltApp] = Option(started.poll(10, TimeUnit.SECONDS))

    def isBuilding: Boolean = started.poll(200, TimeUnit.MILLISECONDS) != null

    def answer(built: Built): Unit = hand(answers, built)

    def answer(built: Built, savedPage: String): Unit =
      answer(built)
      hand(savedPages, sources(savedPage))

    private def hand[A](queue: SynchronousQueue[A], value: A): Unit =
      assert(queue.offer(value, 10, TimeUnit.SECONDS), s"nothing asked for $value")

    def served: Option[String] = Option.when(Files.exists(jar))(Files.readString(jar))

    def awaitServed(content: String): Unit =
      val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10)
      while !served.contains(content) && System.nanoTime() < deadline do Thread.sleep(5)
      assertEquals(served, Some(content))

  test("the views of a save are served once built, and withdrawn by the next one") {
    val dev = Fixture()
    dev.save(app("a"))
    assertEquals(dev.nextBuild(), Some(app("a")))
    assertEquals(dev.served, None)
    dev.answer(Right(Some("views of a")), savedPage = "a")
    dev.awaitServed("views of a")
    dev.save(app("b"))
    assertEquals(dev.served, None)
  }

  test("a server change keeps the views of the same page") {
    val dev = Fixture()
    dev.save(app("a"))
    val _ = dev.nextBuild()
    dev.answer(Right(Some("views of a")), savedPage = "a")
    dev.awaitServed("views of a")
    dev.save(app("a", server = "changed"))
    assertEquals(dev.served, Some("views of a"))
    assert(!dev.isBuilding)
  }

  test("a server change asks again whether an app describes pages") {
    val dev = Fixture()
    dev.save(app("a"))
    val _ = dev.nextBuild()
    dev.answer(Right(None), savedPage = "a")
    dev.save(app("a", server = "changed"))
    assertEquals(dev.nextBuild(), Some(app("a", server = "changed")))
    dev.answer(Right(Some("views of a")), savedPage = "a")
    dev.awaitServed("views of a")
  }

  test("views that a newer save replaced while they built are not served") {
    val dev = Fixture()
    dev.save(app("a"))
    val _ = dev.nextBuild()
    dev.save(app("b"))
    dev.save(app("c"))
    dev.answer(Right(Some("views of a")))
    assertEquals(dev.nextBuild(), Some(app("c")))
    assertEquals(dev.served, None)
    dev.answer(Right(Some("views of c")), savedPage = "c")
    dev.awaitServed("views of c")
  }

  test("views built while a file was being saved are dropped, and built again on return") {
    val dev = Fixture()
    dev.save(app("a"))
    val _ = dev.nextBuild()
    dev.answer(Right(Some("views of a broken save")), savedPage = "broken")
    dev.save(app("a"))
    assertEquals(dev.nextBuild(), Some(app("a")))
    assertEquals(dev.served, None)
    dev.answer(Right(Some("views of a")), savedPage = "a")
    dev.awaitServed("views of a")
  }

  test("views that do not build are reported and leave the pages to the browser") {
    val dev = Fixture()
    dev.save(app("a"))
    val _ = dev.nextBuild()
    dev.answer(Left("js/Home.scala:3: not found"), savedPage = "a")
    val report = Option(dev.said.poll(10, TimeUnit.SECONDS))
    assert(report.exists(_.contains("js/Home.scala:3: not found")), report)
    assertEquals(dev.served, None)
  }
