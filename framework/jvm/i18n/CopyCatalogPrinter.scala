package marcel.i18n

import java.nio.charset.StandardCharsets

/** Prints an app's source copy manifest as JSON, from the packaged app artifact.
  *
  * This is the whole bridge between a compiled app and `marcel i18n`. The CLI runs it in a separate
  * JVM against the candidate assembly:
  *
  * {{{
  * java -cp <candidate-app.jar> marcel.i18n.CopyCatalogPrinter
  * }}}
  *
  * A subprocess rather than a classloader, because the CLI carries its own copy of the framework
  * classes and the assembly carries another: loading the app's `Copy` in-process would either pick
  * the wrong `CopyCatalog` or fail on a linkage error.
  *
  * It loads exactly one module, `app.Copy`, and never `app.AppMain`. `Copy` is by construction a
  * bag of pure definitions plus the manifest that closes them; `AppMain`'s initialization wires
  * secrets, paths and effects, and running that to read a list of English sentences would be a
  * side-effecting way to answer a pure question.
  *
  * It writes to stdout and nothing else — no file is created, no workspace is resolved.
  */
object CopyCatalogPrinter:

  /** What the CLI reads off the exit code. Anything non-zero comes with a line on stderr. */
  private val FailureExitCode = 3

  private val ModuleClassName = "app.Copy$"
  private val ModuleFieldName = "MODULE$"
  private val ManifestMethodName = "definitions"

  def main(args: Array[String]): Unit =
    catalogOf() match
      case Right(catalog) =>
        val document = CopyCatalog.encode(catalog).noSpaces + "\n"
        // stdout may use an ASCII locale even when the JVM's default file encoding is UTF-8.
        System.out.write(document.getBytes(StandardCharsets.UTF_8))
        System.out.flush()
      case Left(failure) =>
        System.err.println(failure.render)
        sys.exit(FailureExitCode)

  /** Everything but the printing, so the whole path is unit-testable against a fixture app. */
  private[marcel] def catalogOf(): Either[CopyManifestUnreadable, CopyCatalog] =
    try
      val moduleClass = Class.forName(ModuleClassName)
      val module = moduleClass.getField(ModuleFieldName).get(null)
      moduleClass.getMethod(ManifestMethodName).invoke(module) match
        case catalog: CopyCatalog => Right(catalog)
        case other => Left(CopyManifestUnreadable.NotACopyCatalog(other.getClass.getName))
    catch
      case _: ClassNotFoundException => Left(CopyManifestUnreadable.NoCopyObject)
      case _: NoSuchMethodException | _: NoSuchFieldException =>
        Left(CopyManifestUnreadable.NoManifestField)
      case error: ReflectiveOperationException =>
        // An exception thrown while `Copy` initializes: a duplicate the macro could not see, or a
        // definition whose construction throws. Name the cause, not the reflection wrapper.
        val cause = Option(error.getCause).getOrElse(error)
        Left(
          CopyManifestUnreadable.InitializerThrew(
            cause.getClass.getName,
            Option(cause.getMessage).getOrElse("")
          )
        )

/** Why the packaged app could not be asked what it says.
  *
  * The cases are the four different things a caller has to DO about it — write a `Copy.scala`,
  * finish it with the manifest, assign the manifest what `CopyCatalog.complete` returns, or fix a
  * definition that throws — so they stay apart rather than collapsing into one line of prose.
  */
enum CopyManifestUnreadable:
  case NoCopyObject
  case NoManifestField
  case NotACopyCatalog(actualType: String)
  case InitializerThrew(cause: String, detail: String)

  def render: String = this match
    case NoCopyObject =>
      "this app has no `app.Copy`. Add shared/Copy.scala with " +
        "`val definitions = CopyCatalog.complete[Schema]()` as its last field."
    case NoManifestField =>
      "`app.Copy` has no public `definitions` — the manifest must be its last field."
    case NotACopyCatalog(actualType) =>
      s"`app.Copy.definitions` is a $actualType, not a CopyCatalog — it must be the value " +
        "CopyCatalog.complete[Schema](...) returns."
    case InitializerThrew(cause, detail) =>
      s"`app.Copy` failed to initialize: $cause: $detail"
