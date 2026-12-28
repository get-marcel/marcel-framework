package marcel.server

import cats.effect.{IO, IOApp}

/** Prints `true` when the app describes a public page, and `false` otherwise:
  *
  * {{{
  * java -cp <app.jar> marcel.server.DescribedPagesPrinter
  * }}}
  */
object DescribedPagesPrinter extends IOApp.Simple:
  def run: IO[Unit] = GeneratedApp.load.flatMap(app => IO.println(!app.opts.publicPages.isEmpty))
