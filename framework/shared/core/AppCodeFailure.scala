package marcel.core

/** An error of app code that the runtime takes for a broken process, such as endless recursion, as
  * an exception that fails only the run it came from.
  */
private[marcel] final class AppCodeFailure private (cause: Throwable)
    extends RuntimeException(AppCodeFailure.describe(cause), cause):
  setStackTrace(cause.getStackTrace)
  override def toString: String = getMessage

private[marcel] object AppCodeFailure:

  /** Runs `body`, which is app code or calls it, so that no error of the app stops the process:
    * Cats Effect stops it on a `StackOverflowError` or `LinkageError`, even one inside `attempt`.
    */
  inline def contained[A](inline body: A): A =
    try body
    catch case error: (StackOverflowError | LinkageError) => throw wrapping(error)

  private[marcel] def wrapping(error: Throwable): AppCodeFailure = new AppCodeFailure(error)

  // An initializer's error says nothing itself; its cause names the failure.
  private def describe(error: Throwable): String =
    Option(error.getCause).fold(error.toString)(cause => s"$error, caused by $cause")
