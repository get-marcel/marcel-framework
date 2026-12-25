package marcel.test

import marcel.values.IntervalError
import munit.{Assertions, Location}

object IntervalTestSupport:
  def built[A](result: Either[IntervalError, A])(using Location): A =
    result.fold(error => Assertions.fail(s"rejected with $error"), identity)
