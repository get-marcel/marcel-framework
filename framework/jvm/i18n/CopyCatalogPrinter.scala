package marcel.i18n

import marcel.boot.MarcelApp

import java.nio.charset.StandardCharsets

/** Prints an app's English copy and its languages as JSON, from the packaged app artifact.
  *
  * This is the whole bridge between a compiled app and `marcel i18n`. The CLI runs it in a separate
  * JVM against the app's classpath:
  *
  * {{{
  * java -cp <candidate-app.jar> marcel.i18n.CopyCatalogPrinter
  * }}}
  *
  * A subprocess rather than a classloader, because the CLI carries its own copy of the framework
  * classes and the app carries another: loading the app's `Copy` in-process would either pick the
  * wrong `CopyCatalog` or fail on a linkage error.
  *
  * It reads `app.Copy.definitions` and `app.AppMain.locales`. Loading `AppMain` opens no database
  * and starts nothing, as when the build prints the app's schema.
  */
object CopyCatalogPrinter:

  /** What the CLI reads off the exit code. Anything non-zero comes with a line on stderr. */
  private val FailureExitCode = 3

  private val CopyClassName = "app.Copy$"
  private val AppClassName = "app.AppMain$"
  private val ModuleFieldName = "MODULE$"
  private val ManifestMethodName = "definitions"

  def main(args: Array[String]): Unit =
    val document = System.out
    // App code may print while it loads, and stdout carries only the document.
    System.setOut(System.err)
    appCopy() match
      case Right(copy) =>
        // stdout may use an ASCII locale even when the JVM's default file encoding is UTF-8.
        document.write((AppCopy.encode(copy).noSpaces + "\n").getBytes(StandardCharsets.UTF_8))
        document.flush()
        // App code may leave a thread running.
        sys.exit(0)
      case Left(failure) =>
        System.err.println(failure.render)
        sys.exit(FailureExitCode)

  private def appCopy(): Either[CopyManifestUnreadable, AppCopy] =
    for
      definitions <- catalogOf()
      locales <- localesOf()
    yield AppCopy(locales.supported, definitions)

  /** Everything but the printing, so the whole path is unit-testable against a fixture app. */
  private[marcel] def catalogOf(): Either[CopyManifestUnreadable, CopyCatalog] =
    loading("app.Copy") {
      try
        val moduleClass = Class.forName(CopyClassName)
        val module = moduleClass.getField(ModuleFieldName).get(null)
        moduleClass.getMethod(ManifestMethodName).invoke(module) match
          case catalog: CopyCatalog => Right(catalog)
          case other => Left(CopyManifestUnreadable.NotACopyCatalog(other.getClass.getName))
      catch
        case _: ClassNotFoundException => Left(CopyManifestUnreadable.NoCopyObject)
        case _: NoSuchMethodException | _: NoSuchFieldException =>
          Left(CopyManifestUnreadable.NoManifestField)
    }

  private[marcel] def localesOf(): Either[CopyManifestUnreadable, Locales] =
    loading("app.AppMain") {
      try
        Class.forName(AppClassName).getField(ModuleFieldName).get(null) match
          case app: MarcelApp[?, ?, ?, ?, ?] => Right(app.locales)
          case _ => Left(CopyManifestUnreadable.NoApp)
      catch
        case _: ClassNotFoundException | _: NoSuchFieldException =>
          Left(CopyManifestUnreadable.NoApp)
    }

  /** An exception thrown while the object initializes names its cause, not the wrapper. */
  private def loading[A](objectName: String)(
      load: => Either[CopyManifestUnreadable, A]
  ): Either[CopyManifestUnreadable, A] =
    try load
    catch
      case error @ (_: ReflectiveOperationException | _: ExceptionInInitializerError) =>
        val cause = Option(error.getCause).getOrElse(error)
        Left(
          CopyManifestUnreadable.InitializerThrew(
            objectName,
            cause.getClass.getName,
            Option(cause.getMessage).getOrElse("")
          )
        )

/** Why the packaged app could not be asked what it says.
  *
  * The cases are the different things a caller has to DO about it — write a `Copy.scala`, finish it
  * with the manifest, assign the manifest what `CopyCatalog.complete` returns, or fix a definition
  * that throws — so they stay apart rather than collapsing into one line of prose.
  */
enum CopyManifestUnreadable:
  case NoCopyObject
  case NoManifestField
  case NotACopyCatalog(actualType: String)
  case NoApp
  case InitializerThrew(objectName: String, cause: String, detail: String)

  def render: String = this match
    case NoCopyObject =>
      "this app has no `app.Copy`. Add shared/Copy.scala with " +
        "`val definitions = CopyCatalog.complete[Schema]()` as its last field."
    case NoManifestField =>
      "`app.Copy` has no public `definitions` — the manifest must be its last field."
    case NotACopyCatalog(actualType) =>
      s"`app.Copy.definitions` is a $actualType, not a CopyCatalog — it must be the value " +
        "CopyCatalog.complete[Schema](...) returns."
    case NoApp =>
      "this app has no `app.AppMain` that extends MarcelApp, which declares its languages."
    case InitializerThrew(objectName, cause, detail) =>
      s"`$objectName` failed to initialize: $cause: $detail"
