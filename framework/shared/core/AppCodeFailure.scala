package marcel.core

import scala.util.control.NonFatal

/** Endless recursion or a broken class of the app, as a failure of one run. */
private[marcel] final class AppCodeFailure private (cause: Throwable)
    extends RuntimeException(AppCodeFailure.describe(cause), cause):
  setStackTrace(cause.getStackTrace)
  override def toString: String = getMessage

private[marcel] object AppCodeFailure:

  /** Throws a `StackOverflowError` or `LinkageError` as an `AppCodeFailure`. */
  inline def contained[A](inline body: A): A =
    try body
    catch case error: (StackOverflowError | LinkageError) => throw wrapping(error)

  /** [[contained]], with a nonfatal throw of `body` as a `Left`. */
  def caught[A](body: => A): Either[Throwable, A] =
    try Right(contained(body))
    catch case NonFatal(error) => Left(error)

  private[marcel] def wrapping(error: Throwable): AppCodeFailure = new AppCodeFailure(error)

  // An initializer's error says nothing itself; its cause names the failure.
  private def describe(error: Throwable): String =
    Option(error.getCause).fold(error.toString)(cause => s"$error, caused by $cause")
