package marcel.boot

import cats.effect.IO

import scala.util.control.NonFatal

object AppStartup:

  // By name: cats-effect treats an initialiser's LinkageError as fatal.
  def options[S, AuthContext, CPorts, EPorts](
      app: => MarcelApp[S, AuthContext, CPorts, EPorts, ?]
  ): Either[AppStartupFailure, RuntimeOptions[AuthContext, CPorts, EPorts]] =
    try Right(app.opts)
    catch
      case initialiserFailure: LinkageError => Left(AppStartupFailure(initialiserFailure))
      case NonFatal(optionsFailure) => Left(AppStartupFailure(optionsFailure))

  def optionsIO[S, AuthContext, CPorts, EPorts](
      app: => MarcelApp[S, AuthContext, CPorts, EPorts, ?]
  ): IO[RuntimeOptions[AuthContext, CPorts, EPorts]] =
    IO(options(app)).flatMap(IO.fromEither)

final class AppStartupFailure(val initialisationFailure: Throwable)
    extends RuntimeException(
      AppStartupFailure.testOutputMessage(initialisationFailure),
      initialisationFailure
    )

object AppStartupFailure:

  private val MaxCauseDepth: Int = 32

  private def causeChain(failure: Throwable): List[Throwable] =
    Iterator
      .iterate(failure)(_.getCause)
      .takeWhile(cause => cause != null)
      .take(MaxCauseDepth)
      .toList

  def rootCause(failure: Throwable): Throwable = causeChain(failure).last

  def testOutputMessage(failure: Throwable): String =
    val causeMessage =
      s"The app failed to initialise, so nothing can run against it: ${rootCause(failure)}"
    if causeChain(failure).exists(_.isInstanceOf[ExceptionInInitializerError]) then
      s"$causeMessage\nFix the throw in AppMain's initialiser or in an object it references."
    else causeMessage
