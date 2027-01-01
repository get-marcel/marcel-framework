package marcel.test

import cats.effect.IO
import marcel.runtime.MarcelLog

import java.io.{ByteArrayOutputStream, PrintStream}

/** What the process prints while `action` runs, which still reaches the terminal. */
def printedDuring[A](action: IO[A]): IO[String] =
  IO(System.out).flatMap { terminal =>
    val printed = ByteArrayOutputStream()
    IO(System.setOut(PrintStream(printed, true)))
      .bracket(_ => action.guarantee(MarcelLog.flush))(_ =>
        IO {
          System.setOut(terminal)
          terminal.print(printed)
        }
      ) *> IO(printed.toString)
  }
