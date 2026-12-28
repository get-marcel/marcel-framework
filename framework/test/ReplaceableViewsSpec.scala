package marcel.server

import cats.effect.IO
import marcel.i18n.Messages
import marcel.policy.SettledRows
import munit.CatsEffectSuite

import java.lang.ref.WeakReference
import java.nio.file.{Files, Path, StandardCopyOption}
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.zip.{ZipEntry, ZipOutputStream}
import javax.tools.ToolProvider
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.Using

private object LoadedViews:
  private val loaders = ConcurrentLinkedQueue[WeakReference[ClassLoader]]()

  def add(views: PublicPageViews): Unit =
    val _ = loaders.add(WeakReference(views.getClass.getClassLoader))

  def inMemory: Int = loaders.asScala.count(_.get != null)

class ReplaceableViewsSpec extends CatsEffectSuite:

  // Loading the jar's views runs the Java statements in `onLoad`.
  private def viewsDrawing(text: String, onLoad: String = ""): Path =
    val directory = Files.createTempDirectory("replaceable-views-spec-")
    val source = directory.resolve("AppViews.java")
    val _ = Files.writeString(
      source,
      s"""package marcel.views;
         |public class AppViews implements marcel.server.PublicPageViews {
         |  static final ThreadLocal<AppViews> page = new ThreadLocal<>();
         |  public AppViews() throws Exception { page.set(this); $onLoad }
         |  public scala.Option<String> html(
         |      String path, marcel.policy.SettledRows rows,
         |      scala.Function1 resultOf, marcel.i18n.Messages messages) {
         |    page.set(this);
         |    return scala.Option.apply("$text");
         |  }
         |  public scala.util.Either staticSite(marcel.i18n.Messages messages) {
         |    throw new UnsupportedOperationException();
         |  }
         |}""".stripMargin
    )
    val classpath =
      List(
        classOf[PublicPageViews],
        classOf[SettledRows[?]],
        classOf[Messages],
        classOf[Option[?]],
        LoadedViews.getClass
      ).map(shared => Path.of(shared.getProtectionDomain.getCodeSource.getLocation.toURI))
        .distinct
        .mkString(java.io.File.pathSeparator)
    val exitCode = ToolProvider.getSystemJavaCompiler
      .run(null, null, null, "-cp", classpath, "-d", directory.toString, source.toString)
    assertEquals(exitCode, 0)
    val jar = directory.resolve("views.jar")
    Using.resource(ZipOutputStream(Files.newOutputStream(jar))) { output =>
      output.putNextEntry(ZipEntry(ViewsLoader.Root + "marcel/views/AppViews.class"))
      output.write(Files.readAllBytes(directory.resolve("marcel/views/AppViews.class")))
    }
    jar

  private def place(jar: Path, target: Path): IO[Unit] = IO.blocking {
    val _ = Files.move(
      jar,
      target,
      StandardCopyOption.ATOMIC_MOVE,
      StandardCopyOption.REPLACE_EXISTING
    )
  }

  private def drawn(views: Option[PublicPageViews]): Option[String] =
    views.flatMap(_.html("/", null, null, null))

  test("each page is drawn by the views in the jar at that moment"):
    for
      target <- IO.blocking(
        Files.createTempDirectory("replaceable-views-spec-").resolve("views.jar")
      )
      views <- ServerPages.replaceableViews(target)
      absent <- views
      _ <- place(viewsDrawing("first"), target)
      first <- views
      again <- views
      _ <- place(viewsDrawing("later"), target)
      later <- views
      _ <- IO.blocking(Files.delete(target))
      withdrawn <- views
    yield
      assertEquals(
        List(absent, first, later, withdrawn).map(drawn),
        List(None, Some("first"), Some("later"), None)
      )
      assert(first.zip(again).exists((held, reused) => held eq reused))

  test("a load goes on after its only visitor leaves, and the next visitor gets it"):
    for
      directory <- IO.blocking(Files.createTempDirectory("replaceable-views-spec-"))
      loads = directory.resolve("loads")
      mayFinish = directory.resolve("may-finish")
      waiting =
        s"""var loads = java.nio.file.Path.of("$loads");
           |java.nio.file.Files.writeString(loads, "load;",
           |    java.nio.file.StandardOpenOption.CREATE, java.nio.file.StandardOpenOption.APPEND);
           |while (!java.nio.file.Files.exists(java.nio.file.Path.of("$mayFinish")))
           |  Thread.sleep(5);""".stripMargin
      target = directory.resolve("views.jar")
      _ <- place(viewsDrawing("slow", onLoad = waiting), target)
      views <- ServerPages.replaceableViews(target)
      visitor <- views.start
      _ <- (IO.sleep(5.millis) *> IO.blocking(Files.exists(loads))).iterateUntil(identity)
      _ <- visitor.cancel
        .timeout(5.seconds)
        .guarantee(IO.blocking {
          val _ = Files.createFile(mayFinish)
        })
      next <- views
      started <- IO.blocking(Files.readString(loads))
    yield
      assertEquals(drawn(next), Some("slow"))
      assertEquals(started, "load;")

  test("replaced views leave the memory, also after they drew a page"):
    for
      target <- IO.blocking(
        Files.createTempDirectory("replaceable-views-spec-").resolve("views.jar")
      )
      views <- ServerPages.replaceableViews(target)
      _ <- place(viewsDrawing("first", onLoad = "marcel.server.LoadedViews.add(this);"), target)
      first <- views.flatMap(current => IO.blocking(drawn(current)))
      _ <- place(viewsDrawing("later"), target)
      later <- views.flatMap(current => IO.blocking(drawn(current)))
      held <- (IO.blocking(System.gc()) *> IO.sleep(20.millis) *> IO(LoadedViews.inMemory))
        .iterateUntil(_ == 0)
        .timeoutTo(10.seconds, IO(LoadedViews.inMemory))
    yield assertEquals((first, later, held), (Some("first"), Some("later"), 0))

  test("a jar that does not load costs its pages, and the next jar brings them back"):
    for
      target <- IO.blocking(Files.createTempFile("replaceable-views-spec-", ".jar"))
      _ <- IO.blocking(Files.writeString(target, "not a jar"))
      views <- ServerPages.replaceableViews(target)
      failed <- views.attempt
      _ <- place(viewsDrawing("repaired"), target)
      repaired <- views
    yield
      assert(failed.isLeft)
      assertEquals(drawn(repaired), Some("repaired"))
